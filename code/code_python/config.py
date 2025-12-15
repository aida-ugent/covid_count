"""Configuration objects for the Python translation of the lives saved workflow."""
from __future__ import annotations

from dataclasses import dataclass, field
from pathlib import Path
from typing import List


@dataclass
class AnalysisConfig:
    """Runtime configuration that mirrors the switches in ``main.R``.

    Parameters mostly mirror the constants that were previously defined at the
    top of ``Running_deaths_averted_report.R``. Keeping them in a dataclass makes
    it trivial to expose them via CLI arguments or notebooks later on.
    """

    data_reporting_week: str = "2023-W19"
    reporting_week: str = "2023-W12"
    current_month: str = "April"
    age_group: str = "Include finer older"
    period: str = "Vaccination"
    sensitivity: str = "no"
    base_dir: Path = field(default_factory=lambda: Path(__file__).resolve().parents[1])
    data_dir: Path | None = None
    outputs_dir: Path | None = None

    countries_partial_reporting: List[str] = field(
        default_factory=lambda: [
            "Albania",
            "Montenegro",
            "Norway",
            "Poland",
            "United Kingdom (Wales)",
        ]
    )
    countries_no_reporting: List[str] = field(
        default_factory=lambda: [
            "Belarus",
            "Bulgaria",
            "Bosnia and Herzegovina",
            "Georgia",
            "Kazakhstan",
            "Kyrgyzstan",
            "Russian Federation",
            "Serbia",
            "Uzbekistan",
        ]
    )
    countries_reporting_finer: List[str] = field(
        default_factory=lambda: [
            "Austria",
            "Belgium",
            "Croatia",
            "Cyprus",
            "Czechia",
            "Denmark",
            "Estonia",
            "Finland",
            "France",
            "Germany",
            "Greece",
            "Hungary",
            "Iceland",
            "Ireland",
            "Italy",
            "Kosovo",
            "Latvia",
            "Lithuania",
            "Luxembourg",
            "Malta",
            "Netherlands",
            "North Macedonia",
            "Portugal",
            "Romania",
            "Slovakia",
            "Slovenia",
            "Spain",
            "Sweden",
            "Switzerland",
            "United Kingdom (England)",
            "United Kingdom (Scotland)",
        ]
    )

    def __post_init__(self) -> None:
        if self.data_dir is None:
            self.data_dir = self.base_dir / "Data"
        if self.outputs_dir is None:
            self.outputs_dir = self.base_dir / "Outputs_python"
        self.outputs_dir.mkdir(parents=True, exist_ok=True)

    @property
    def start_week_period(self) -> str:
        return "2020-50"

    @property
    def end_week_period(self) -> str:
        if self.period == "Pre-Omicron":
            return "2021-50"
        return self.reporting_week.replace("W", "")


DEFAULT_CONFIG = AnalysisConfig()
