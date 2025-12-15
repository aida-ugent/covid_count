"""Create comprehensive dataset for formula experimentation.

This module saves ALL intermediate data (coverage by time-since-last-dose,
vaccine effectiveness, mortality, variants, seroprevalence) WITHOUT computing
lives saved, so alternative formulas can be tested.
"""
from __future__ import annotations

from pathlib import Path

import pandas as pd

from ..config import AnalysisConfig
from .calculations import CalculationContext
from .countries import create_data_summary_table
from .data_io import load_raw_data
from .mortality import calculate_mortality_by_age_update
from .population import clean_population_data
from .seroprevalence import fill_missing_seroprevalence
from .time_since import categorise_time_since_vaccination
from .utils import WeekTemplates, build_week_templates
from .vaccination import clean_vaccination_data
from .variants import calculate_variant_waves
from .ve import calc_ve_by_variant_sensitivity, run_meta_analysis


def _expand_variant_waves(
    variant_waves: pd.DataFrame, reporting_weeks: list[str]
) -> pd.DataFrame:
    """Expand variant waves to have one row per week."""
    from .utils import iso_week_sequence

    records = []
    reporting_set = set(reporting_weeks)
    for row in variant_waves.itertuples():
        start = getattr(row, "start", None)
        end = getattr(row, "end", reporting_weeks[-1])
        if not isinstance(start, str):
            continue
        if not isinstance(end, str):
            end = reporting_weeks[-1]
        for week in iso_week_sequence(start, end):
            if week in reporting_set:
                records.append((row.ReportCountry, week, row.Variant))
    return pd.DataFrame(records, columns=["ReportCountry", "year_week", "Variant"])


def create_experimentation_dataset(
    config: AnalysisConfig | None = None,
    prior_immunity_discount: float = 1.0,
) -> pd.DataFrame:
    """Create comprehensive dataset for experimenting with alternative formulas.

    This function produces a dataset with:
    - Vaccination coverage by dose and time-since-last-dose (fd_1, fd_2, ..., sd_1, ...)
    - Vaccine effectiveness by dose and time-since-last-dose (ve_fd_1, ve_fd_2, ...)
    - Mortality (observed and rolling average)
    - Variants (dominant variant per week)
    - Seroprevalence
    - Population denominators
    - Cumulative vaccination counts

    It does NOT calculate lives saved - that's left for the user to experiment with.
    """
    cfg = config or AnalysisConfig()

    # Load all raw data
    raw_data = load_raw_data(cfg.base_dir, cfg.data_reporting_week)
    week_templates = build_week_templates(
        cfg.start_week_period,
        cfg.end_week_period,
        start_week_omicron="2021-51",
        reporting_cutoff=cfg.reporting_week.replace("W", ""),
    )

    # Prepare population
    pop = clean_population_data(raw_data.eu_population, raw_data.un_population)

    # Prepare mortality
    from .mortality import clean_iceland_mortality

    deaths_age = calculate_mortality_by_age_update(
        raw_data.deaths,
        raw_data.croatia_mortality,
        raw_data.iceland_mortality,
        raw_data.israel_mortality,
        raw_data.kosovo_mortality,
        raw_data.lithuania_mortality,
        raw_data.scotland_mortality,
        raw_data.romania_mortality,
        week_templates.year_months,
        week_templates.omicron_weeks,
    )

    # Prepare vaccination
    vax_clean = clean_vaccination_data(
        raw_data.vaccine,
        raw_data.country_codes,
        pop,
        week_templates.reporting_weeks,
    )

    # Prepare VE and seroprevalence
    sero = fill_missing_seroprevalence(raw_data.seroprevalence)
    ve_values = run_meta_analysis(cfg.base_dir / "Data" / "VE_values.csv")
    ve_by_variant = calc_ve_by_variant_sensitivity(cfg.sensitivity, ve_values)

    # Get countries included
    countries_included = create_data_summary_table(
        raw_data.deaths,
        raw_data.vaccine,
        raw_data.variants,
        raw_data.country_codes,
        cfg.countries_partial_reporting,
        cfg.countries_no_reporting,
        week_templates.omicron_weeks,
        raw_data.england_vaccinations,
        raw_data.variants_gisaid,
    )

    # Prepare variant waves
    variant_waves = calculate_variant_waves(
        raw_data.variants,
        raw_data.variant_lookup,
        week_templates.year_months,
        countries_included,
    )

    # Now build the comprehensive dataset
    context = CalculationContext(
        reporting_weeks=week_templates.reporting_weeks,
        omicron_weeks=week_templates.omicron_weeks,
        year_months=week_templates.year_months,
        age_group=cfg.age_group,
        period=cfg.period,
        sensitivity=cfg.sensitivity,
    )

    # Merge vaccination and mortality
    observed = vax_clean.copy()
    observed = observed[observed["year_week"].isin(context.reporting_weeks)]
    deaths_age = deaths_age[deaths_age["year_week"].isin(context.reporting_weeks)]

    merged = observed.merge(deaths_age, on=["ReportCountry", "year_week", "TargetGroup"], how="left")
    merged = merged[merged["ReportCountry"].isin(countries_included["CountryName"].unique())]
    merged = merged.sort_values(["ReportCountry", "TargetGroup", "year_week"])
    merged["Denominator"] = merged.groupby(["ReportCountry", "TargetGroup"])["Denominator"].ffill().bfill()
    merged["Denominator"] = merged[["Denominator", "nFirstDose"]].max(axis=1)
    merged["DeathsObserved"] = merged["DeathsObserved"].fillna(0)
    merged["DeathsObserved.roll"] = (
        merged.groupby(["ReportCountry", "TargetGroup"])["DeathsObserved"]
        .transform(lambda s: s.rolling(window=3, min_periods=1, center=True).mean())
    )

    # Add variants
    variants_expanded = _expand_variant_waves(variant_waves, context.reporting_weeks)
    merged = merged.merge(variants_expanded, on=["ReportCountry", "year_week"], how="left")
    merged = merged.sort_values(["ReportCountry", "TargetGroup", "year_week"])
    merged["Variant"] = merged.groupby(["ReportCountry", "TargetGroup"])["Variant"].ffill().bfill().fillna("Index")

    # Add VE by variant
    merged = merged.merge(ve_by_variant, on="Variant", how="left")

    # Categorize time since vaccination - THIS CREATES ALL THE fd_1, fd_2, ..., sd_1, sd_2, ... columns
    merged = categorise_time_since_vaccination(merged)

    # Add seroprevalence
    yearmonth_map = dict(zip(context.year_months["year_week"], context.year_months["yearmonth"]))
    merged["yearmonth"] = merged["year_week"].map(yearmonth_map)
    sero_lookup = dict(zip(sero["yearmonth"], sero["seroprevalence"]))
    merged["seroprevalence"] = merged["yearmonth"].map(sero_lookup)
    merged["seroprevalence"] = merged.groupby(["ReportCountry"])["seroprevalence"].transform(
        lambda s: s.ffill().bfill()
    )

    # Convert counts to proportions (coverage)
    dose_prefixes = ["fd_", "sd_", "ad1_", "ad2_", "ad3_"]
    for prefix in dose_prefixes:
        cols = [col for col in merged.columns if col.startswith(prefix)]
        if cols:
            merged[cols] = merged[cols].div(merged["Denominator"], axis=0)

    # Adjust VE for prior immunity (seroprevalence)
    ve_cols = [col for col in merged.columns if col.startswith("ve_")]
    if ve_cols:
        factor = merged["seroprevalence"] * prior_immunity_discount + (1 - merged["seroprevalence"])
        merged[ve_cols] = merged[ve_cols].multiply(factor, axis=0)

    # Filter by age group
    if context.age_group == "ALL":
        keep = {"Age 25-49", "Age 50-59", "Age 60+"}
    elif context.age_group == "Include finer older only":
        keep = {"Age 25-49", "Age 50-59", "Age 60-69", "Age 70-79", "Age 80+"}
    else:
        keep = set(merged["TargetGroup"].unique())

    merged = merged[merged["TargetGroup"].isin(keep)]

    # Fill NaNs
    merged = merged.fillna(0)

    # Drop columns not needed for experimentation
    cols_to_drop = ["Period", "yearmonth"]  # These are intermediate/metadata columns
    merged = merged.drop(columns=[c for c in cols_to_drop if c in merged.columns])

    # Ensure all object columns are strings for Parquet compatibility
    for col in merged.select_dtypes(include=['object']).columns:
        merged[col] = merged[col].astype(str)

    # De-fragment the dataframe for better performance
    merged = merged.copy()

    return merged.reset_index(drop=True)


def main() -> None:
    """CLI entry point for creating experimentation dataset."""
    import argparse

    parser = argparse.ArgumentParser(
        description="Create comprehensive dataset for formula experimentation"
    )
    parser.add_argument("--reporting-week", default="2023-W12")
    parser.add_argument("--data-reporting-week", default="2023-W19")
    parser.add_argument("--age-group", default="Include finer older")
    parser.add_argument("--period", default="Vaccination")
    parser.add_argument("--sensitivity", default="no")
    parser.add_argument("--output-format", choices=["parquet", "csv"], default="parquet")
    args = parser.parse_args()

    config = AnalysisConfig(
        reporting_week=args.reporting_week,
        data_reporting_week=args.data_reporting_week,
        age_group=args.age_group,
        period=args.period,
        sensitivity=args.sensitivity,
    )

    print("Creating experimentation dataset...")
    df = create_experimentation_dataset(config)

    output_path = config.outputs_dir / f"experimentation_dataset_{config.reporting_week}.{args.output_format}"

    if args.output_format == "parquet":
        df.to_parquet(output_path, index=False)
    else:
        df.to_csv(output_path, index=False)

    print(f"Dataset saved to: {output_path}")
    print(f"Shape: {df.shape}")
    print(f"\nColumns included:")

    # Summarize columns by category
    dose_cols = [c for c in df.columns if any(c.startswith(p) for p in ["fd_", "sd_", "ad1_", "ad2_", "ad3_"])]
    ve_cols = [c for c in df.columns if c.startswith("ve_")]

    print(f"  - Metadata: ReportCountry, TargetGroup, year_week, yearmonth, Variant")
    print(f"  - Vaccination: FirstDose, SecondDose, DoseAdditional1/2/3, nFirstDose, nSecondDose, nDoseAdditional1/2/3")
    print(f"  - Coverage by TSLD: {len(dose_cols)} columns ({dose_cols[0]}, {dose_cols[1]}, ..., {dose_cols[-1]})")
    print(f"  - VE by TSLD: {len(ve_cols)} columns ({ve_cols[0]}, {ve_cols[1]}, ..., {ve_cols[-1]})")
    print(f"  - Mortality: DeathsObserved, DeathsObserved.roll")
    print(f"  - Other: Denominator, seroprevalence")
    print(f"\nYou can now experiment with alternative formulas in Python!")


if __name__ == "__main__":
    main()
