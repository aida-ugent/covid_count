"""Variant-related utilities."""
from __future__ import annotations

import numpy as np
import pandas as pd

from .utils import normalize_tessy_country


def calculate_variant_waves(
    variants: pd.DataFrame,
    variant_lookup: pd.DataFrame,
    weeks_template: pd.DataFrame,
    countries_included: pd.DataFrame,
) -> pd.DataFrame:
    df = variants.copy()
    df["CountryName"] = normalize_tessy_country(df["CountryName"], df["DataSource"])
    df = df[df["CountryName"].isin(countries_included["CountryName"].unique())]
    df["year_week"] = df["DateUsedForStatisticsWeek"].astype(str).str.replace("'", "", regex=False)
    lookup = (
        variant_lookup.dropna(subset=["variant_out"])
        .drop_duplicates(subset="variant_out")
        .set_index("variant_out")["WHOLabel"]
    )
    df["Variant"] = df["variant_out"].map(lookup)
    df = df.dropna(subset=["Variant"])
    df = df[df["proportion_denominator"] >= 10]
    df = df.assign(Variant_pc=lambda d: np.round((d["value"] / d["proportion_denominator"]) * 100))
    df = df[df["Variant_pc"] >= 50]

    df = df.sort_values(["CountryName", "Variant", "year_week"])
    start = df.groupby(["CountryName", "Variant"], as_index=False)["year_week"].first().rename(columns={"year_week": "start"})
    end = df.groupby(["CountryName", "Variant"], as_index=False)["year_week"].last().rename(columns={"year_week": "end"})
    waves = start.merge(end, on=["CountryName", "Variant"], how="outer")

    return waves.rename(columns={"CountryName": "ReportCountry"})
