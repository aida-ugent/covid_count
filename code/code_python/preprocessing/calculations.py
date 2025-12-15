"""Core calculations translated from ``Deaths_averted_calculations.R``."""
from __future__ import annotations

from dataclasses import dataclass
from typing import List

import numpy as np
import pandas as pd

from .time_since import categorise_time_since_vaccination
from .utils import iso_week_sequence


@dataclass
class CalculationContext:
    reporting_weeks: List[str]
    omicron_weeks: List[str]
    year_months: pd.DataFrame
    age_group: str
    period: str
    sensitivity: str


def _expand_variant_waves(
    variant_waves: pd.DataFrame, reporting_weeks: List[str]
) -> pd.DataFrame:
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


def calculate_expected_deaths(
    deaths_age: pd.DataFrame,
    vax_clean: pd.DataFrame,
    variant_waves: pd.DataFrame,
    ve_by_variant: pd.DataFrame,
    seroprevalence: pd.DataFrame,
    countries_included: pd.DataFrame,
    context: CalculationContext,
    save_data: bool = True,
    prior_immunity_discount: float = 1.0,
    time_since_vacc_cats: bool = True,
) -> pd.DataFrame:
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

    variants_expanded = _expand_variant_waves(variant_waves, context.reporting_weeks)
    merged = merged.merge(variants_expanded, on=["ReportCountry", "year_week"], how="left")
    merged = merged.sort_values(["ReportCountry", "TargetGroup", "year_week"])
    merged["Variant"] = merged.groupby(["ReportCountry", "TargetGroup"])["Variant"].ffill().bfill().fillna("Index")

    merged = merged.merge(ve_by_variant, on="Variant", how="left")

    if time_since_vacc_cats:
        merged = categorise_time_since_vaccination(merged)

    # Add seroprevalence by year-month
    yearmonth_map = dict(zip(context.year_months["year_week"], context.year_months["yearmonth"]))
    merged["yearmonth"] = merged["year_week"].map(yearmonth_map)
    sero_lookup = dict(zip(seroprevalence["yearmonth"], seroprevalence["seroprevalence"]))
    merged["seroprevalence"] = merged["yearmonth"].map(sero_lookup)
    merged["seroprevalence"] = merged.groupby(["ReportCountry"])["seroprevalence"].transform(
        lambda s: s.ffill().bfill()
    )

    dose_prefixes = ["fd_", "sd_", "ad1_", "ad2_", "ad3_"]
    for prefix in dose_prefixes:
        cols = [col for col in merged.columns if col.startswith(prefix)]
        if cols:
            merged[cols] = merged[cols].div(merged["Denominator"], axis=0)

    ve_cols = [col for col in merged.columns if col.startswith("ve_")]
    if ve_cols:
        factor = merged["seroprevalence"] * prior_immunity_discount + (1 - merged["seroprevalence"])
        merged[ve_cols] = merged[ve_cols].multiply(factor, axis=0)

    vu_cols = [col for col in merged.columns if any(col.startswith(prefix) for prefix in dose_prefixes)]
    for col in vu_cols:
        ve_col = f"ve_{col}"
        if ve_col in merged.columns:
            merged[f"vevu_{col}"] = merged[col] * merged[ve_col]

    def _sum_intermediate(label: str) -> pd.Series:
        cols = [col for col in merged.columns if col.startswith(f"vevu_{label}")]
        if cols:
            return merged[cols].sum(axis=1)
        return pd.Series(0, index=merged.index)

    fd_intermediate = _sum_intermediate("fd_")
    sd_intermediate = _sum_intermediate("sd_")
    ad1_intermediate = _sum_intermediate("ad1_")
    ad2_intermediate = _sum_intermediate("ad2_")
    ad3_intermediate = _sum_intermediate("ad3_")

    denom = 1 - (fd_intermediate + sd_intermediate + ad1_intermediate + ad2_intermediate + ad3_intermediate)
    denom = denom.replace(0, np.nan)

    # Store intermediate aggregates for formula experimentation
    merged["fd_intermediate"] = fd_intermediate
    merged["sd_intermediate"] = sd_intermediate
    merged["ad1_intermediate"] = ad1_intermediate
    merged["ad2_intermediate"] = ad2_intermediate
    merged["ad3_intermediate"] = ad3_intermediate

    # Calculate lives saved using Meslé et al. formula
    merged["DeathsAvertedDose1"] = np.round(merged["DeathsObserved.roll"] * (fd_intermediate / denom))
    merged["DeathsAvertedDose2"] = np.round(merged["DeathsObserved.roll"] * (sd_intermediate / denom))
    merged["DeathsAvertedDose3"] = np.round(merged["DeathsObserved.roll"] * (ad1_intermediate / denom))
    merged["DeathsAvertedDose4"] = np.round(merged["DeathsObserved.roll"] * (ad2_intermediate / denom))
    merged["DeathsAvertedDose5"] = np.round(merged["DeathsObserved.roll"] * (ad3_intermediate / denom))
    merged = merged.fillna(0)
    merged["TotalAverted"] = merged[
        [
            "DeathsAvertedDose1",
            "DeathsAvertedDose2",
            "DeathsAvertedDose3",
            "DeathsAvertedDose4",
            "DeathsAvertedDose5",
        ]
    ].sum(axis=1)
    merged["DeathsExpected"] = merged["TotalAverted"] + merged["DeathsObserved"]

    # Keep ALL columns for formula experimentation - don't filter yet
    # User wants: coverage by dose & tsld, mortality, VE, variants, seroprevalence, denominator

    merged = merged[merged["year_week"].isin(context.reporting_weeks)]

    if context.age_group == "ALL":
        keep = {"Age 25-49", "Age 50-59", "Age 60+"}
    elif context.age_group == "Include finer older only":
        keep = {"Age 25-49", "Age 50-59", "Age 60-69", "Age 70-79", "Age 80+"}
    else:
        keep = set(merged["TargetGroup"].unique())

    merged = merged[merged["TargetGroup"].isin(keep)]
    return merged.reset_index(drop=True)
