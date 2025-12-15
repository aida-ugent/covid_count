"""Country inclusion logic (translation of ``A01_Create_data_summary_table.R``)."""
from __future__ import annotations

from itertools import product
from typing import List

import numpy as np
import pandas as pd

from .utils import normalize_tessy_country


def _assign_period(year_weeks: pd.Series, omicron_weeks: List[str]) -> pd.Series:
    return np.where(year_weeks.isin(omicron_weeks), "Full analysis", "Pre-Omicron")


def _summarise_mortality(deaths: pd.DataFrame, omicron_weeks: List[str]) -> pd.DataFrame:
    df = deaths.copy()
    df["CountryName"] = normalize_tessy_country(df["CountryName"], df["DataSource"])
    df["DateUsedForStatisticsISO"] = df["DateUsedForStatisticsISO"].str.replace("W", "", regex=False)
    df["Period"] = _assign_period(df["DateUsedForStatisticsISO"], omicron_weeks)

    
    def map_cols(cols: List[str]) -> List[str]:
        # 'Deaths05-09F' should map to 'Deaths05.9F'"
        return [col.replace("-", ".") for col in cols]
    def invmap_cols(cols: List[str]) -> List[str]:
        # 'Deaths05.9F' should map to 'Deaths05-09F'; 'Deaths80.F' should map to 'Deaths80+F'
        mapped = []
        for col in cols:
            if col.startswith("Deaths80.") and col.endswith("F"):
                mapped.append("Deaths80+F")
            elif col.startswith("Deaths80.") and col.endswith("M"):
                mapped.append("Deaths80+M")
            else:
                mapped.append(col.replace(".", "-"))
        return mapped
    def _agg(group: pd.DataFrame) -> pd.Series:
        def sum_cols(cols: List[str]) -> float:
            cols = invmap_cols(cols)
            assert set(cols).issubset(group.columns), f"Columns {cols} not in group"
            return group[cols].sum().sum()

        return pd.Series(
            {
                "Deaths_25-49": sum_cols(
                    [
                        "Deaths25.29F",
                        "Deaths25.29M",
                        "Deaths30.39F",
                        "Deaths30.39M",
                        "Deaths40.49F",
                        "Deaths40.49M",
                    ]
                ),
                "Deaths_50-59": sum_cols(["Deaths50.59F", "Deaths50.59M"]),
                "Deaths_60+": sum_cols(
                    [
                        "Deaths60.64F",
                        "Deaths60.64M",
                        "Deaths65.69F",
                        "Deaths65.69M",
                        "Deaths70.74F",
                        "Deaths70.74M",
                        "Deaths75.79F",
                        "Deaths75.79M",
                        "Deaths80.F",
                        "Deaths80.M",
                    ]
                ),
            }
        )

    mortality = df.groupby(["CountryName", "Period"]).apply(_agg).reset_index()
    mortality.loc[mortality["Deaths_60+"] == 1, "Deaths_60+"] = 0
    mortality = mortality.melt(id_vars=["CountryName", "Period"], var_name="Age_group", value_name="Counts")
    mortality["Age_group"] = mortality["Age_group"].str.replace("Deaths_", "", regex=False)
    mortality["Mortality_data"] = np.where(mortality["Counts"] > 0, "Yes", "No")
    mortality = mortality.drop(columns=["Counts"])
    return mortality


def _prepare_vaccination(
    vaccine: pd.DataFrame,
    england_vaccinations: pd.DataFrame,
    country_codes: pd.DataFrame,
    omicron_weeks: List[str],
) -> pd.DataFrame:
    vaccine = vaccine.copy()
    england = england_vaccinations.copy()
    vaccine = pd.concat([vaccine, england], ignore_index=True, sort=False)
    vaccine["TargetGroup"] = vaccine["TargetGroup"].str.replace("1_Age60+", "Age60", regex=False)
    vaccine = vaccine[
        [
            "ReportingCountry",
            "DateUsedForStatisticsISO",
            "Region",
            "TargetGroup",
            "Vaccine",
            "DoseFirst",
            "DoseSecond",
            "DoseAdditional1",
        ]
    ].copy()
    vaccine["ReportingCountry"] = np.where(
        (vaccine["ReportingCountry"] == "UK") & (vaccine["Region"] == "UKM"),
        "UKScotland",
        vaccine["ReportingCountry"],
    )
    vaccine["ReportingCountry"] = np.where(
        (vaccine["ReportingCountry"] == "UK") & (vaccine["Region"] == "UKL"),
        "UKWales",
        vaccine["ReportingCountry"],
    )
    vaccine["ReportingCountry"] = np.where(
        (vaccine["ReportingCountry"] == "UK") & (vaccine["Region"] == "UK_ENG"),
        "UKEngland",
        vaccine["ReportingCountry"],
    )
    vaccine = vaccine[vaccine["TargetGroup"].isin(["Age25_49", "Age50_59", "Age60+"])]
    vaccine["TargetGroup"] = vaccine["TargetGroup"].str.replace("_", "-", regex=False)
    vaccine["DateUsedForStatisticsISO"] = vaccine["DateUsedForStatisticsISO"].str.replace("W", "", regex=False)
    vaccine["Period"] = _assign_period(vaccine["DateUsedForStatisticsISO"], omicron_weeks)

    # Note: country_codes has 'region' column, not 'report_country' (R code renames it)
    country_lookup = country_codes.set_index("ReportingCountry")["region"]
    vaccine["report_country"] = vaccine["ReportingCountry"].map(country_lookup)
    return vaccine


def create_data_summary_table(
    deaths: pd.DataFrame,
    vaccine: pd.DataFrame,
    variants: pd.DataFrame,
    country_codes: pd.DataFrame,
    countries_partial_reporting: List[str],
    countries_no_reporting: List[str],
    omicron_weeks: List[str],
    england_vaccinations: pd.DataFrame,
    variants_gisaid: pd.DataFrame,
) -> pd.DataFrame:
    mortality = _summarise_mortality(deaths, omicron_weeks)
    mask_partial_mort = mortality["CountryName"].isin(countries_partial_reporting) & (
        mortality["Period"] == "Full analysis"
    )
    mortality.loc[mask_partial_mort, "Mortality_data"] = "No"

    vaccine_data = _prepare_vaccination(vaccine, england_vaccinations, country_codes, omicron_weeks)
    vaccine_data = vaccine_data[~((vaccine_data["report_country"] == "Republic of Moldova") & (vaccine_data["TargetGroup"].isin(["Age25-49", "Age50-59"])))]
    vaccine_summary = (
        vaccine_data.groupby(["report_country", "Period", "TargetGroup"])[["DoseFirst", "DoseSecond", "DoseAdditional1"]]
        .sum()
        .reset_index()
    )
    vaccine_summary = vaccine_summary.assign(
        Age_group=lambda d: d["TargetGroup"].str.replace("Age", "", regex=False),
        Vaccination_data=lambda d: np.where((d["DoseFirst"] > 0) & (d["DoseSecond"] > 0), "Yes", "No"),
    )
    vaccine_summary = vaccine_summary.drop(columns=["DoseFirst", "DoseSecond", "DoseAdditional1", "TargetGroup"])
    vaccine_summary["CountryName"] = (
        vaccine_summary["report_country"].replace(
            {
                "United Kingdom, England": "United Kingdom (England)",
                "United Kingdom, Scotland": "United Kingdom (Scotland)",
                "United Kingdom, Wales": "United Kingdom (Wales)",
                "Kosovo (in accordance with Security Council resolution 1244 (1999))": "Kosovo",
            }
        )
    )
    vaccine_summary = vaccine_summary.drop(columns=["report_country"])
    mask_partial = vaccine_summary["CountryName"].isin(countries_partial_reporting) & (
        vaccine_summary["Period"] == "Full analysis"
    )
    vaccine_summary.loc[mask_partial, "Vaccination_data"] = "No"

    gisaid_countries_full = pd.DataFrame(
        product(variants_gisaid["CountryName"].unique(), ["Pre-Omicron", "Full analysis"]),
        columns=["CountryName", "Period"],
    )

    variant_countries = variants.copy()
    variant_countries["CountryName"] = normalize_tessy_country(
        variant_countries["CountryName"], variant_countries["DataSource"]
    )
    variant_countries["DateUsedForStatisticsWeek"] = variant_countries["DateUsedForStatisticsWeek"].str.replace("'", "", regex=False)
    variant_countries["Period"] = _assign_period(variant_countries["DateUsedForStatisticsWeek"], omicron_weeks)
    variant_countries = variant_countries[
        (variant_countries["NumberSequencedViruses"] > 0)
        & (variant_countries["variant_out"] != "UNK")
        & (~variant_countries["duplicate_to_drop"])
        & (variant_countries["sample"] == "Any")
        & (variant_countries["complete_denom"])
    ][["CountryName", "Period"]]
    variant_countries = (
        pd.concat([variant_countries, gisaid_countries_full], ignore_index=True)
        .drop_duplicates()
        .assign(Variant_data="Yes")
    )

    summary = (
        mortality.merge(vaccine_summary, on=["CountryName", "Period", "Age_group"], how="outer")
        .merge(variant_countries, on=["CountryName", "Period"], how="left")
        .fillna({"Mortality_data": "No", "Vaccination_data": "No", "Variant_data": "No"})
    )
    summary["Country_included"] = np.where(
        (summary["Mortality_data"] == "Yes") & (summary["Vaccination_data"] == "Yes"), "Yes", "No"
    )
    mask_partial = summary["CountryName"].isin(countries_partial_reporting) & (
        summary["Period"] == "Full analysis"
    )
    summary.loc[mask_partial, "Country_included"] = "No"
    summary.loc[summary["CountryName"].isin(countries_no_reporting), "Country_included"] = "No"
    summary.loc[summary["CountryName"] == "Iceland", ["Mortality_data", "Country_included"]] = "Yes"

    summary.loc[summary["CountryName"].isin(countries_no_reporting), "Country_included"] = "No"

    deaths_fine = deaths.copy()
    deaths_fine["CountryName"] = normalize_tessy_country(deaths_fine["CountryName"], deaths_fine["DataSource"])
    deaths_fine["DateUsedForStatisticsISO"] = deaths_fine["DateUsedForStatisticsISO"].str.replace("W", "", regex=False)
    deaths_fine["Period"] = _assign_period(deaths_fine["DateUsedForStatisticsISO"], omicron_weeks)

    def _agg_fine(group: pd.DataFrame) -> pd.Series:
        def invmap_cols(cols: List[str]) -> List[str]:
            # Map dotted ranges to dashed, and handle 80+ specifically
            mapped = []
            for col in cols:
                if col.startswith("Deaths80.") and col.endswith("F"):
                    mapped.append("Deaths80+F")
                elif col.startswith("Deaths80.") and col.endswith("M"):
                    mapped.append("Deaths80+M")
                else:
                    mapped.append(col.replace(".", "-"))
            return mapped

        def sum_cols(cols: List[str]) -> float:
            cols = invmap_cols(cols)
            return group[cols].sum().sum()

        return pd.Series(
            {
                "Deaths_60-69": sum_cols(["Deaths60.64F", "Deaths60.64M", "Deaths65.69F", "Deaths65.69M"]),
                "Deaths_70-79": sum_cols([
                    "Deaths70.74F",
                    "Deaths70.74M",
                    "Deaths75.79F",
                    "Deaths75.79M",
                ]),
                "Deaths_80+": sum_cols(["Deaths80.F", "Deaths80.M"]),
            }
        )
    mortality_fine = (
        deaths_fine.groupby(["CountryName", "Period"])
        .apply(_agg_fine)
        .reset_index()
        .melt(id_vars=["CountryName", "Period"], var_name="Age_group", value_name="Counts")
    )
    mortality_fine["Age_group"] = mortality_fine["Age_group"].str.replace("Deaths_", "", regex=False)
    mortality_fine["Mortality_data"] = np.where(mortality_fine["Counts"] > 0, "Yes", "No")
    mortality_fine = mortality_fine.drop(columns=["Counts"])
    mask_partial_fine = mortality_fine["CountryName"].isin(countries_partial_reporting) & (
        mortality_fine["Period"] == "Full analysis"
    )
    mortality_fine.loc[mask_partial_fine, "Mortality_data"] = "No"

    vaccine_fine = vaccine.copy()
    vaccine_fine = pd.concat([vaccine_fine, england_vaccinations], ignore_index=True, sort=False)
    vaccine_fine["TargetGroup"] = vaccine_fine["TargetGroup"].str.replace("1_Age60+", "Age60", regex=False)
    vaccine_fine = vaccine_fine[
        ["ReportingCountry", "DateUsedForStatisticsISO", "Region", "TargetGroup", "DoseFirst", "DoseSecond", "DoseAdditional1"]
    ]
    vaccine_fine["ReportingCountry"] = np.where((vaccine_fine["ReportingCountry"] == "UK") & (vaccine_fine["Region"] == "UKM"), "UKScotland", vaccine_fine["ReportingCountry"])
    vaccine_fine["ReportingCountry"] = np.where((vaccine_fine["ReportingCountry"] == "UK") & (vaccine_fine["Region"] == "UKL"), "UKWales", vaccine_fine["ReportingCountry"])
    vaccine_fine["ReportingCountry"] = np.where((vaccine_fine["ReportingCountry"] == "UK") & (vaccine_fine["Region"] == "UK_ENG"), "UKEngland", vaccine_fine["ReportingCountry"])
    vaccine_fine = vaccine_fine[vaccine_fine["TargetGroup"].isin(["Age60_69", "Age70_79", "Age80+"])]
    vaccine_fine["TargetGroup"] = vaccine_fine["TargetGroup"].str.replace("_", "-", regex=False)
    vaccine_fine["DateUsedForStatisticsISO"] = vaccine_fine["DateUsedForStatisticsISO"].str.replace("W", "", regex=False)
    vaccine_fine["Period"] = _assign_period(vaccine_fine["DateUsedForStatisticsISO"], omicron_weeks)
    vaccine_fine["report_country"] = vaccine_fine["ReportingCountry"].map(
        country_codes.set_index("ReportingCountry")["region"]
    )
    vaccine_fine = (
        vaccine_fine.groupby(["report_country", "Period", "TargetGroup"])[["DoseFirst", "DoseSecond"]]
        .sum()
        .reset_index()
    )
    vaccine_fine = vaccine_fine.assign(
        Age_group=lambda d: d["TargetGroup"].str.replace("Age", "", regex=False),
        Vaccination_data=lambda d: np.where((d["DoseFirst"] > 0) & (d["DoseSecond"] > 0), "Yes", "No"),
        CountryName=lambda d: d["report_country"].replace(
            {
                "United Kingdom, England": "United Kingdom (England)",
                "United Kingdom, Scotland": "United Kingdom (Scotland)",
                "United Kingdom, Wales": "United Kingdom (Wales)",
                "Kosovo (in accordance with Security Council resolution 1244 (1999))": "Kosovo",
            }
        ),
    )
    vaccine_fine = vaccine_fine.drop(columns=["DoseFirst", "DoseSecond", "report_country", "TargetGroup"])
    mask_partial = vaccine_fine["CountryName"].isin(countries_partial_reporting) & (
        vaccine_fine["Period"] == "Full analysis"
    )
    vaccine_fine.loc[mask_partial, "Vaccination_data"] = "No"

    summary_fine = (
        mortality_fine.merge(vaccine_fine, on=["CountryName", "Period", "Age_group"], how="outer")
        .fillna({"Mortality_data": "No", "Vaccination_data": "No"})
    )
    for col in ["Mortality_data", "Vaccination_data"]:
        summary_fine[col] = np.where(summary_fine[col] == "Yes", 1, 0)
    summary_fine = summary_fine.groupby(["CountryName", "Period"], as_index=False)[["Mortality_data", "Vaccination_data"]].sum()
    summary_fine = summary_fine.assign(
        Mortality_data=lambda d: np.where(d["Mortality_data"] == 3, "Yes", "No"),
        Vaccination_data=lambda d: np.where(d["Vaccination_data"] == 3, "Yes", "No"),
        Age_group="Finer older",
    )
    summary_fine["Country_included"] = np.where(
        (summary_fine["Mortality_data"] == "Yes") & (summary_fine["Vaccination_data"] == "Yes"), "Yes", "No"
    )
    summary_fine.loc[summary_fine["CountryName"].isin(countries_no_reporting), "Country_included"] = "No"
    summary_fine.loc[summary_fine["CountryName"] == "Iceland", "Country_included"] = "Yes"
    summary_fine.loc[summary_fine["CountryName"] == "Israel", ["Mortality_data", "Vaccination_data", "Country_included"]] = "No"

    summary_final = pd.concat([summary, summary_fine], ignore_index=True, sort=False).fillna({"Variant_data": "No"})
    summary_final = summary_final.sort_values(["CountryName", "Period", "Age_group"]).reset_index(drop=True)
    return summary_final
