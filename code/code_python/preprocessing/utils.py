"""Shared helper functions that mirror behaviour from the R utilities."""
from __future__ import annotations

from dataclasses import dataclass
from datetime import date, datetime, timedelta
from typing import Iterable, List, Sequence

import numpy as np
import pandas as pd


ISO_WEEK_FORMAT = "%G-W%V"
UK_PATTERNS = {
    "UK-ENG": "United Kingdom (England)",
    "UK-NI": "United Kingdom (Northern Ireland)",
    "UK-SCOT": "United Kingdom (Scotland)",
    "UK-WALES": "United Kingdom (Wales)",
}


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

    cursor = year_week_to_date(start_week)
    end_date = year_week_to_date(end_week)
    values: List[str] = []
    while cursor <= end_date:
        iso = cursor.isocalendar()
        values.append(f"{iso[0]}-{iso[1]:02d}")
        cursor += timedelta(days=7)
    return values


def ensure_iso_week_format(year_week: str) -> str:
    if "W" in year_week:
        return year_week.replace("W", "")
    return year_week


def normalize_tessy_country(country_series: pd.Series, data_source_series: pd.Series) -> pd.Series:
    """Return harmonised country names consistent with the R helpers."""

    result = country_series.astype(str).copy()
    sources = data_source_series.astype(str)
    for pattern, replacement in UK_PATTERNS.items():
        mask = sources.str.contains(pattern)
        result = result.mask(mask, replacement)
    return result.replace(
        {
            "Moldova": "Republic of Moldova",
            "Russia": "Russian Federation",
            "Republic of Moldova": "Republic of Moldova",
        }
    )


@dataclass
class WeekTemplates:
    reporting_weeks: List[str]
    omicron_weeks: List[str]
    year_months: pd.DataFrame


def build_week_templates(start_week: str, end_week: str, start_week_omicron: str, reporting_cutoff: str) -> WeekTemplates:
    """Reproduce the template data frames built in ``Running_deaths_averted_report.R``."""

    def _clip_weeks(weeks: List[str]) -> List[str]:
        return [week for week in weeks if week <= reporting_cutoff]

    reporting_weeks = _clip_weeks(iso_week_sequence(start_week, end_week))

    year_months_rows = []
    for week in reporting_weeks:
        dt = year_week_to_date(week)
        year_months_rows.append((week, dt.strftime("%Y-%m")))

    manual_weeks = [("2020-50", "2020-12"), ("2020-51", "2020-12"), ("2021-53", "2021-12"), ("2022-53", "2022-12")]
    year_months_rows.extend(manual_weeks)
    year_months = (
        pd.DataFrame(year_months_rows, columns=["year_week", "yearmonth"])
        .drop_duplicates()
        .sort_values("year_week")
        .reset_index(drop=True)
    )

    omicron_weeks = _clip_weeks(iso_week_sequence(start_week_omicron, reporting_cutoff))

    return WeekTemplates(
        reporting_weeks=reporting_weeks,
        omicron_weeks=omicron_weeks,
        year_months=year_months,
    )
def year_week_to_date(year_week: str) -> date:
    year, week = year_week.split("-")
    return datetime.fromisocalendar(int(year), int(week), 1).date()
