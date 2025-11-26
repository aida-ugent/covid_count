"""Utilities for working with population denominators."""
from __future__ import annotations

import pandas as pd


def clean_population_data(eu_population: pd.DataFrame, un_population: pd.DataFrame) -> pd.DataFrame:
    """Merge the EU and UN population sheets using the same logic as R."""

    eu_clean = (
        eu_population.copy()
        .assign(TargetGroup=lambda df: df["TargetGroup"].str.replace("-", "_", regex=False))
        .assign(TargetGroup=lambda df: "Age" + df["TargetGroup"].str.replace("yr", "", regex=False))
    )

    merged = pd.merge(eu_clean, un_population, how="outer")
    drop_cols = [col for col in ("Original_updated",) if col in merged.columns]
    if drop_cols:
        merged = merged.drop(columns=drop_cols)
    population = merged.rename(columns={"Population": "Denominator"})
    return population
