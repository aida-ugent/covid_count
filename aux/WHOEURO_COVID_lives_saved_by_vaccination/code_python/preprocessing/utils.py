"""Shared helper functions that mirror behaviour from the R utilities."""
from __future__ import annotations

from dataclasses import dataclass
from datetime import date, timedelta
from typing import Iterable, List, Sequence

import numpy as np
import pandas as pd


ISO_WEEK_FORMAT = "%G-W%V"


def cumsum_keep_na(series: pd.Series) -> pd.Series:
    """Cumulative sum that preserves all-NA slices."""

    if series.isna().all():
        return pd.Series([np.nan] * len(series), index=series.index)
    return series.fillna(0).cumsum()


def sum_keep_na(series: pd.Series) -> float:
    """Sum that propagates NA if all values are missing."""

    if series.isna().all():
        return np.nan
    return float(series.fillna(0).sum())


def iso_week_sequence(start_week: str, end_week: str) -> List[str]:
    """Return inclusive list of ``YYYY-Www`` as strings."""

    # ``start_week`` is stored as ``YYYY-ww`` in the R code (without the ``W``),
    # therefore we mimic the same behaviour here.
    start = pd.Period(start_week, freq="W").start_time.date()
    end = pd.Period(end_week, freq="W").start_time.date()
    cursor = start
    values: List[str] = []
    while cursor <= end:
        period = pd.Period(cursor, freq="W")
        values.append(str(period).replace("/", "-"))
        cursor += timedelta(days=7)
    return values


def ensure_iso_week_format(year_week: str) -> str:
    if "W" in year_week:
        return year_week.replace("W", "")
    return year_week


@dataclass
class WeekTemplates:
    reporting_weeks: List[str]
    omicron_weeks: List[str]
    year_months: pd.DataFrame


def build_week_templates(start_week: str, end_week: str, start_week_omicron: str, reporting_cutoff: str) -> WeekTemplates:
    """Reproduce the template data frames built in ``Running_deaths_averted_report.R``."""

    # Build long ranges of dates similar to the R implementation
    # (date arithmetic is faster/clearer than replicating seq() behaviour).
    all_dates = pd.date_range(date.today() - timedelta(days=1500), date.today() + timedelta(days=1050), freq="D")
    all_weeks = pd.Series(pd.PeriodIndex(all_dates, freq="W").astype(str).str.replace("W", "", regex=False)).drop_duplicates()
    start_idx = all_weeks[all_weeks == start_week].index[0]
    end_idx = all_weeks[all_weeks == end_week].index[0]
    reporting_weeks = all_weeks.loc[start_idx:end_idx]
    reporting_weeks = reporting_weeks[reporting_weeks <= reporting_cutoff]

    year_months = pd.DataFrame(
        {
            "year_week": pd.PeriodIndex(all_dates, freq="W").astype(str).str.replace("W", "", regex=False),
            "yearmonth": all_dates.strftime("%Y-%m"),
        }
    )
    manual_weeks = pd.DataFrame(
        {
            "year_week": ["2020-50", "2020-51", "2021-53", "2022-53"],
            "yearmonth": ["2020-12", "2020-12", "2021-12", "2022-12"],
        }
    )
    year_months = (
        pd.concat([year_months[year_months["year_week"].isin(reporting_weeks)], manual_weeks], ignore_index=True)
        .drop_duplicates()
        .sort_values("year_week")
    )

    # Omicron period definition
    all_weeks_omicron = pd.Series(pd.PeriodIndex(pd.date_range(date.today() - timedelta(days=2050), date.today() + timedelta(days=1050), freq="D"), freq="W").astype(str).str.replace("W", "", regex=False)).drop_duplicates()
    omicron_start_idx = all_weeks_omicron[all_weeks_omicron == start_week_omicron].index[0]
    omicron_end_idx = all_weeks_omicron[all_weeks_omicron == reporting_cutoff].index[0]
    omicron_weeks = all_weeks_omicron.loc[omicron_start_idx:omicron_end_idx]

    return WeekTemplates(
        reporting_weeks=reporting_weeks.tolist(),
        omicron_weeks=omicron_weeks.tolist(),
        year_months=year_months.reset_index(drop=True),
    )
