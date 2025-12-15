"""Vaccine effectiveness utilities converted from the R scripts."""
from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path
from typing import Dict, Tuple

import numpy as np
import pandas as pd


@dataclass
class VEInputs:
    original: pd.DataFrame
    high: pd.DataFrame
    low: pd.DataFrame


def run_meta_analysis(ve_csv: Path) -> pd.DataFrame:
    """Replicates ``run.meta.analysis`` from ``0_VE_meta_analysis.R``."""

    df = pd.read_csv(ve_csv, encoding="ISO-8859-1")
    df = df[df.get("Comments") != "Time stamp: 7+ days"].copy()
    df = df.rename(
        columns={
            "VE Variant": "VE.Variant",
            "VE score": "VE.score",
            "VE score (lower)": "VE.score..lower.",
            "VE score (higher)": "VE.score..higher.",
            "Risk ratio": "Risk.ratio",
            "Risk ratio (lower)": "Risk.ratio..lower.",
            "Risk ratio (higher)": "Risk.ratio..higher.",
        }
    )
    df = df[
        [
            "Authors",
            "VE.Variant",
            "VE.score",
            "VE.score..lower.",
            "VE.score..higher.",
            "Risk.ratio",
            "Risk.ratio..lower.",
            "Risk.ratio..higher.",
        ]
    ]
    df["Dose"] = df["VE.Variant"].str.extract(r"(\d+)").astype(int)
    df["Variant"] = df["VE.Variant"].str.extract(r"\((.*?)\)")

    for col, source in [
        ("Risk.ratio", "VE.score"),
        ("Risk.ratio..lower.", "VE.score..higher."),
        ("Risk.ratio..higher.", "VE.score..lower."),
    ]:
        mask = df[col].isna()
        if mask.any():
            df.loc[mask, col] = 1 - (df.loc[mask, source] / 100.0)

    df = df[df["Risk.ratio"] < 1].copy()

    weight = df.assign(
        RR_log=lambda d: np.log(d["Risk.ratio"]),
        RR_lower_log=lambda d: np.log(d["Risk.ratio..lower."]),
        RR_upper_log=lambda d: np.log(d["Risk.ratio..higher."]),
    )
    weight = weight.assign(
        se_estimate=lambda d: (d["RR_upper_log"] - d["RR_lower_log"]) / 3.92,
    )
    weight = weight.assign(
        var_estimate=lambda d: d["se_estimate"] ** 2,
        Weight=lambda d: 1 / d["var_estimate"],
    )

    def summarise(group: pd.DataFrame) -> pd.Series:
        sum_weights = group["Weight"].sum()
        pooled = (group["Weight"] * group["RR_log"]).sum() / sum_weights
        se_pooled = np.sqrt(1 / sum_weights)
        lower = pooled + 1.96 * se_pooled
        upper = pooled - 1.96 * se_pooled
        return pd.Series({"VE": pooled, "Lower_CI": lower, "Upper_CI": upper})

    weighted = weight.groupby(["Variant", "Dose"], as_index=False).apply(summarise).reset_index(drop=True)
    weighted[["VE", "Lower_CI", "Upper_CI"]] = 100 * (1 - np.exp(weighted[["VE", "Lower_CI", "Upper_CI"]]))
    return weighted.round({"VE": 0, "Lower_CI": 0, "Upper_CI": 0})


def _dose_variant_pivot(df: pd.DataFrame, column: str) -> pd.DataFrame:
    pivot = (
        df.pivot(index="Dose", columns="Variant", values=column)
        .rename_axis(index="dose", columns=None)
        .sort_index()
    )
    pivot = pivot / 100.0
    pivot = pivot.fillna(0.0)
    return pivot


def _build_variant_table(pivot: pd.DataFrame) -> pd.DataFrame:
    def value(dose: int, variant: str) -> float:
        if variant == "Index":
            return 0.0
        if dose in pivot.index and variant in pivot.columns:
            return float(pivot.loc[dose, variant])
        return 0.0

    rows = []
    for variant in ["Index", "Alpha", "Delta", "Omicron"]:
        rows.append(
            {
                "Variant": variant,
                "ve_fd": value(1, variant),
                "ve_sd": value(2, variant),
                "ve_ad1": value(3, variant),
                "ve_ad2": value(4, variant),
                "ve_ad3": value(4 if variant == "Omicron" else 3, variant),
            }
        )
    return pd.DataFrame(rows)


def prepare_ve_inputs(ve_values: pd.DataFrame) -> VEInputs:
    pivot_original = _dose_variant_pivot(ve_values, "VE")
    pivot_high = _dose_variant_pivot(ve_values, "Upper_CI")
    pivot_low = _dose_variant_pivot(ve_values, "Lower_CI")
    return VEInputs(
        original=_build_variant_table(pivot_original),
        high=_build_variant_table(pivot_high),
        low=_build_variant_table(pivot_low),
    )


def calc_ve_by_variant(
    lagdose1: int,
    lagdose2: int,
    lagdose3: int,
    lagdose4: int,
    lagdose5: int,
    ve_variant_data: pd.DataFrame,
    weekly_waning: float,
) -> pd.DataFrame:
    df = ve_variant_data.copy().reset_index(drop=True)

    def _init(prefix: str, lag: int, source_col: str, zero_fill: bool = False) -> None:
        if lag <= 0:
            return
        for i in range(1, lag + 1):
            df[f"{prefix}_{i}"] = 0.0 if zero_fill else df[source_col]

    _init("ve_fd", lagdose1, "ve_fd", zero_fill=True)
    _init("ve_sd", lagdose2, "ve_fd")
    _init("ve_ad1", lagdose3, "ve_sd")
    _init("ve_ad2", lagdose4, "ve_ad1")
    _init("ve_ad3", lagdose5, "ve_ad2")

    df[f"ve_fd_{lagdose1 + 1}"] = df["ve_fd"]
    df[f"ve_sd_{lagdose2 + 1}"] = df["ve_sd"]
    df[f"ve_ad1_{lagdose3 + 1}"] = df["ve_ad1"]
    df[f"ve_ad2_{lagdose4 + 1}"] = df["ve_ad2"]
    df[f"ve_ad3_{lagdose5 + 1}"] = df["ve_ad3"]

    def _waning(prefix: str, start: int) -> pd.DataFrame:
        # Build all waning columns at once to avoid fragmentation
        waning_cols = {}
        for i in range(start, 209):
            if i == start:
                waning_cols[f"{prefix}_{i}"] = df[f"{prefix}_{i-1}"] * weekly_waning
            else:
                waning_cols[f"{prefix}_{i}"] = waning_cols[f"{prefix}_{i-1}"] * weekly_waning
        return pd.DataFrame(waning_cols, index=df.index)

    # Concatenate all waning columns at once
    waning_dfs = [
        _waning("ve_fd", lagdose1 + 2),
        _waning("ve_sd", lagdose2 + 2),
        _waning("ve_ad1", lagdose3 + 2),
        _waning("ve_ad2", lagdose4 + 2),
        _waning("ve_ad3", lagdose5 + 2),
    ]
    df = pd.concat([df] + waning_dfs, axis=1)

    ve_cols = [col for col in df.columns if col.startswith("ve_")]
    return df[["Variant"] + sorted(ve_cols)]


def calc_ve_by_variant_sensitivity(sensitivity: str, ve_values: pd.DataFrame) -> pd.DataFrame:
    inputs = prepare_ve_inputs(ve_values)
    ve_variant = inputs.original
    lags: Tuple[int, int, int, int, int] = (2, 1, 1, 1, 1)
    weekly_waning = 0.9976

    if sensitivity == "yes_VE_high":
        ve_variant = inputs.high
    elif sensitivity == "yes_VE_low":
        ve_variant = inputs.low

    if sensitivity == "yes_lag_short":
        lags = (1, 1, 1, 1, 1)
    elif sensitivity == "yes_lag_long":
        lags = (3, 2, 2, 2, 2)
    elif sensitivity == "yes_waning_fast":
        lags = (2, 2, 2, 1, 1)
        weekly_waning = 0.993
    elif sensitivity == "yes_waning_slow":
        weekly_waning = 0.999
    elif sensitivity == "no_waning":
        weekly_waning = 1.0
    elif sensitivity == "no_waning_original_ve":
        weekly_waning = 1.0

    return calc_ve_by_variant(*lags, ve_variant_data=ve_variant, weekly_waning=weekly_waning)
