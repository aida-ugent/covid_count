"""CLI entry point for the preprocessing pipeline."""
from __future__ import annotations

import argparse

from ..config import AnalysisConfig
from .pipeline import run_pipeline


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description="Run the Python translation of the lives-saved preprocessing pipeline.")
    parser.add_argument("--reporting-week", default="2023-W12")
    parser.add_argument("--data-reporting-week", default="2023-W19")
    parser.add_argument("--age-group", default="Include finer older")
    parser.add_argument("--period", default="Vaccination")
    parser.add_argument("--sensitivity", default="no")
    return parser.parse_args()


def main() -> None:
    args = parse_args()
    config = AnalysisConfig(
        reporting_week=args.reporting_week,
        data_reporting_week=args.data_reporting_week,
        age_group=args.age_group,
        period=args.period,
        sensitivity=args.sensitivity,
    )
    run_pipeline(config)


if __name__ == "__main__":
    main()
