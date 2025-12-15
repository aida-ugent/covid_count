"""Seroprevalence helpers."""
from __future__ import annotations

import pandas as pd


def fill_missing_seroprevalence(df: pd.DataFrame) -> pd.DataFrame:
    """Fill gaps in the seroprevalence time series."""

    order = pd.period_range("2020-01", "2023-12", freq="M").astype(str)
    df = df.copy()
    df["yearmonth"] = pd.Categorical(df["yearmonth"], categories=list(order), ordered=True)
    filled = (
        df.set_index("yearmonth")
        .reindex(order)
        .assign(imputed=lambda d: d["seroprevalence"].isna())
        .ffill()
        .bfill()
        .reset_index()
        .rename(columns={"index": "yearmonth"})
    )
    return filled.dropna(subset=["yearmonth"])
