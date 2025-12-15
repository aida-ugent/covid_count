"""Mortality data cleaning (translation of ``02A/02B`` scripts)."""
from __future__ import annotations

from typing import List

import numpy as np
import pandas as pd

from .utils import normalize_tessy_country


def _extract_iceland_block(df_t: pd.DataFrame, start: int, end: int, year: int) -> pd.DataFrame:
    block = df_t.iloc[:, start:end].copy()
    header = block.iloc[0].tolist()
    block = block.iloc[1:].copy()
    block.columns = header
    block = block.loc[block.index != "Grand Total"].copy()
    block.insert(0, "year_week", block.index)
    drop_cols = [col for col in block.columns if str(year) in str(col)]
    if drop_cols:
        block = block.drop(columns=drop_cols)
    block["year_week"] = (
        block["year_week"].astype(str).str.replace("Week ", "", regex=False).astype(int).map(lambda w: f"{year}-{w:02d}")
    )
    numeric_cols = [col for col in block.columns if col != "year_week"]
    block[numeric_cols] = block[numeric_cols].apply(pd.to_numeric, errors="coerce")
    return block


def clean_iceland_mortality(iceland_mortality: pd.DataFrame, omicron_weeks: List[str], resolution: str) -> pd.DataFrame:
    df_t = iceland_mortality.transpose()
    block_2020 = _extract_iceland_block(df_t, 0, 10, 2020)
    block_2021 = _extract_iceland_block(df_t, 10, 20, 2021)
    block_2022 = _extract_iceland_block(df_t, 20, 30, 2022)
    block_2023 = _extract_iceland_block(df_t, 30, 40, 2023)

    combined = pd.concat([block_2020, block_2021, block_2022, block_2023], ignore_index=True)

    if resolution == "finer ages":
        grouped = combined.groupby("year_week").agg(
            {
                "25-29": "sum",
                "30-39": "sum",
                "40-49": "sum",
                "50-59": "sum",
                "60-64": "sum",
                "65-69": "sum",
                "70-74": "sum",
                "75-79": "sum",
                "80+": "sum",
            }
        )
        melted = grouped.reset_index().assign(
            **{
                "Age 25-49": grouped[["25-29", "30-39", "40-49"]].sum(axis=1),
                "Age 50-59": grouped[["50-59"]].sum(axis=1),
                "Age 60-69": grouped[["60-64", "65-69"]].sum(axis=1),
                "Age 70-79": grouped[["70-74", "75-79"]].sum(axis=1),
                "Age 80+": grouped[["80+"]].sum(axis=1),
            }
        )
        melted = (
            melted[["year_week", "Age 25-49", "Age 50-59", "Age 60-69", "Age 70-79", "Age 80+"]]
            .melt(id_vars="year_week", var_name="TargetGroup", value_name="DeathsObserved")
        )
    else:
        grouped = combined.groupby("year_week").agg(
            {
                "25-29": "sum",
                "30-39": "sum",
                "40-49": "sum",
                "50-59": "sum",
                "60-64": "sum",
                "65-69": "sum",
                "70-74": "sum",
                "75-79": "sum",
                "80+": "sum",
            }
        )
        melted = grouped.reset_index().assign(
            **{
                "Age 25-49": grouped[["25-29", "30-39", "40-49"]].sum(axis=1),
                "Age 50-59": grouped[["50-59"]].sum(axis=1),
                "Age 60+": grouped[["60-64", "65-69", "70-74", "75-79", "80+"]].sum(axis=1),
            }
        )
        melted = (
            melted[["year_week", "Age 25-49", "Age 50-59", "Age 60+"]]
            .melt(id_vars="year_week", var_name="TargetGroup", value_name="DeathsObserved")
        )

    melted = melted.assign(
        ReportCountry="Iceland",
        Period=np.where(melted["year_week"].isin(omicron_weeks), "Omicron", "Pre-Omicron"),
    )
    return melted


def calculate_mortality_by_age_update(
    deaths: pd.DataFrame,
    croatia_mortality: pd.DataFrame,
    iceland_mortality: pd.DataFrame,
    israel_mortality: pd.DataFrame,
    kosovo_mortality: pd.DataFrame,
    lithuania_mortality: pd.DataFrame,
    scotland_mortality: pd.DataFrame,
    romania_mortality: pd.DataFrame,
    year_months_template: pd.DataFrame,
    omicron_weeks: List[str],
) -> pd.DataFrame:
    base = deaths.copy()
    base.columns = base.columns.str.replace('.', '_', regex=False)
    base["CountryName"] = normalize_tessy_country(base["CountryName"], base["DataSource"])
    base["DateUsedForStatisticsISO"] = base["DateUsedForStatisticsISO"].str.replace("W", "", regex=False)
    base["Period"] = np.where(base["DateUsedForStatisticsISO"].isin(omicron_weeks), "Omicron", "Pre-Omicron")
    age_cols = [
        "Deaths25-29F",
        "Deaths25-29M",
        "Deaths30-39F",
        "Deaths30-39M",
        "Deaths40-49F",
        "Deaths40-49M",
        "Deaths50-59F",
        "Deaths50-59M",
        "Deaths60-64F",
        "Deaths60-64M",
        "Deaths65-69F",
        "Deaths65-69M",
        "Deaths70-74F",
        "Deaths70-74M",
        "Deaths75-79F",
        "Deaths75-79M",
        "Deaths80+F",
        "Deaths80+M",
    ]
    selected = base[["CountryName", "Period", "DateUsedForStatisticsISO"] + age_cols]
    melted = selected.melt(
        id_vars=["CountryName", "Period", "DateUsedForStatisticsISO"],
        var_name="age_group",
        value_name="DeathsObserved",
    )
    melted["year_week"] = melted["DateUsedForStatisticsISO"].str.replace("'", "", regex=False)
    melted["age_group"] = (
        melted["age_group"].str.replace("Deaths", "Age", regex=False).str.replace("\\D$", "", regex=True).str.replace("\\.", "-", regex=True).str.replace("80-", "80+", regex=False)
    )
    melted = melted.drop(columns=["DateUsedForStatisticsISO"])
    melted["age_group"] = np.where(melted["age_group"].isin(["Age25-29", "Age30-39", "Age40-49"]), "Age25-49", melted["age_group"])
    melted["age_group"] = np.where(melted["age_group"].isin(["Age60-64", "Age65-69", "Age70-74", "Age75-79", "Age80+"]), "Age60+", melted["age_group"])
    deaths_age = (
        melted.groupby(["CountryName", "Period", "year_week", "age_group"], as_index=False)["DeathsObserved"].sum()
    )

    deaths_age["ReportCountry"] = deaths_age["CountryName"].replace({
        "Republic of Moldova": "Republic of Moldova",
    })
    deaths_age["TargetGroup"] = deaths_age["age_group"].replace(
        {"Age25-49": "Age 25-49", "Age50-59": "Age 50-59", "Age60+": "Age 60+"}
    )
    deaths_age = deaths_age.drop(columns=["age_group", "CountryName"])
    return deaths_age
