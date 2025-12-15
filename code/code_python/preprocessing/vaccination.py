"""Vaccination data cleaning utilities."""
from __future__ import annotations

import re

import numpy as np
import pandas as pd


TARGET_GROUP_MAP = {
    "Age25_49": "Age 25-49",
    "Age50_59": "Age 50-59",
    "1_Age60+": "Age 60+",
    "Age60+": "Age 60+",
    "Age60_69": "Age 60-69",
    "Age70_79": "Age 70-79",
    "Age80+": "Age 80+",
}


ALLOWED_TARGET_GROUPS = {"Age 25-49", "Age 50-59", "Age 60+"}
AGE_PATTERN = re.compile(r"Age(?=\d)")
UK_REGION_MAP = {
    "UKEngland": "United Kingdom (England)",
    "UKScotland": "United Kingdom (Scotland)",
    "UKWales": "United Kingdom (Wales)",
    "UKNorthernIreland": "United Kingdom (Northern Ireland)",
    "UK_ENG": "United Kingdom (England)",
    "UKM": "United Kingdom (Scotland)",
    "UKL": "United Kingdom (Wales)",
}


MICRO_STATES = {"AD", "LI", "SM"}


def _standardise_columns(df: pd.DataFrame) -> pd.DataFrame:
    renamed = df.rename(columns=str.lower)
    return renamed


def clean_vaccination_data(
    vaccine: pd.DataFrame,
    country_codes: pd.DataFrame,
    population: pd.DataFrame,
    reporting_weeks: list[str],
) -> pd.DataFrame:
    def _normalize_target_group(value: str) -> str:
        if not isinstance(value, str):
            return value
        value = value.replace("_", "-",)
        value = AGE_PATTERN.sub("Age ", value)
        value = value.replace("1-Age", "Age ")
        return value.replace("  ", " ").strip()

    df = _standardise_columns(vaccine)
    df = df[~df["reportingcountry"].isin(MICRO_STATES)].copy()
    df["reportingcountry"] = np.where(df["reportingcountry"] == "UK", df["region"], df["reportingcountry"])
    df = df[df["reportingcountry"] == df["region"]]
    df["reportingcountry"] = df["reportingcountry"].replace({
        "UK_ENG": "UKEngland",
        "UKM": "UKScotland",
        "UKL": "UKWales",
    })
    df = df[df["targetgroup"].str.contains("Age", na=False)].copy()
    df["targetgroup"] = df["targetgroup"].map(TARGET_GROUP_MAP).fillna(df["targetgroup"].str.replace("_", "-", regex=False))
    df["targetgroup"] = df["targetgroup"].apply(_normalize_target_group)
    df = df[df["targetgroup"].isin(ALLOWED_TARGET_GROUPS)]
    df["year_week"] = df["dateusedforstatisticsiso"].str.replace("-W", "-", regex=False)
    df["year"] = df["year_week"].str[:4].astype(int)

    codes = country_codes.rename(columns=str.lower)
    if "report_country" not in codes.columns and "region" in codes.columns:
        codes = codes.rename(columns={"region": "report_country"})
    codes = codes[["reportingcountry", "report_country"]]
    df = df.merge(codes, on="reportingcountry", how="left")
    df["ReportCountry"] = df["report_country"].fillna(df["reportingcountry"])

    population = population.copy()
    population["TargetGroup"] = population["TargetGroup"].apply(_normalize_target_group)
    population = population[population["TargetGroup"].isin(ALLOWED_TARGET_GROUPS)]
    population["CountryName"] = population["CountryName"].replace(
        {
            "United Kingdom, England": "United Kingdom (England)",
            "United Kingdom, Scotland": "United Kingdom (Scotland)",
            "United Kingdom, Wales": "United Kingdom (Wales)",
            "United Kingdom, Northern Ireland": "United Kingdom (Northern Ireland)",
        }
    )

    df = df.merge(
        population[["CountryName", "Year", "TargetGroup", "Denominator"]],
        left_on=["ReportCountry", "year", "targetgroup"],
        right_on=["CountryName", "Year", "TargetGroup"],
        how="left",
    )
    df = df.drop(columns=["CountryName", "TargetGroup", "Year"])
    df = df.rename(columns={
        "dosefirst": "FirstDose",
        "dosesecond": "SecondDose",
        "doseadditional1": "DoseAdditional1",
        "doseadditional2": "DoseAdditional2",
        "doseadditional3": "DoseAdditional3",
        "targetgroup": "TargetGroup",
    })

    df["denominator"] = pd.to_numeric(df.get("denominator"), errors="coerce")
    if "denominator" in df.columns:
        df["Denominator"] = df["Denominator"].fillna(df["denominator"])
        df = df.drop(columns=["denominator"])

    df[["FirstDose", "SecondDose", "DoseAdditional1", "DoseAdditional2", "DoseAdditional3"]] = df[
        ["FirstDose", "SecondDose", "DoseAdditional1", "DoseAdditional2", "DoseAdditional3"]
    ].fillna(0)

    df["ReportCountry"] = df["ReportCountry"].replace(UK_REGION_MAP)

    summarised = (
        df.groupby(["ReportCountry", "TargetGroup", "year_week", "Denominator"], as_index=False)
        .agg(
            {
                "FirstDose": "sum",
                "SecondDose": "sum",
                "DoseAdditional1": "sum",
                "DoseAdditional2": "sum",
                "DoseAdditional3": "sum",
            }
        )
    )

    summarised = summarised.sort_values(["ReportCountry", "TargetGroup", "year_week"])
    summarised["Denominator"] = summarised.groupby(["ReportCountry", "TargetGroup"])["Denominator"].transform(
        lambda s: s.ffill().bfill()
    )

    for col in ["FirstDose", "SecondDose", "DoseAdditional1", "DoseAdditional2", "DoseAdditional3"]:
        cumul_name = "n" + col
        summarised[cumul_name] = summarised.groupby(["ReportCountry", "TargetGroup"])[col].cumsum()

    summarised = summarised[summarised["year_week"].isin(reporting_weeks)]
    return summarised
