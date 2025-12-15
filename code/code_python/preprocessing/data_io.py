"""Data loading helpers."""
from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path
from typing import Dict

import pandas as pd


@dataclass
class RawData:
    country_codes: pd.DataFrame
    eu_population: pd.DataFrame
    un_population: pd.DataFrame
    eu_population_fine: pd.DataFrame
    un_population_fine: pd.DataFrame
    seroprevalence: pd.DataFrame
    variants_gisaid: pd.DataFrame
    deaths: pd.DataFrame
    cases: pd.DataFrame
    vaccine: pd.DataFrame
    variants: pd.DataFrame
    variant_lookup: pd.DataFrame
    iceland_mortality: pd.DataFrame
    ukraine_vaccinations: pd.DataFrame
    england_vaccinations: pd.DataFrame
    israel_mortality: pd.DataFrame
    israel_vaccination: pd.DataFrame
    kosovo_mortality: pd.DataFrame
    lithuania_mortality: pd.DataFrame
    scotland_mortality: pd.DataFrame
    scotland_vaccination: pd.DataFrame
    romania_mortality: pd.DataFrame
    netherlands_vaccination: pd.DataFrame
    croatia_mortality: pd.DataFrame


READERS: Dict[str, Dict] = {
    "country_codes": {"func": "read_excel"},
    "eu_population": {"func": "read_excel"},
    "un_population": {"func": "read_excel"},
    "eu_population_fine": {"func": "read_excel"},
    "un_population_fine": {"func": "read_excel"},
    "seroprevalence": {"func": "read_csv"},
    "variants_gisaid": {"func": "read_csv"},
    "deaths": {"func": "read_csv"},
    "cases": {"func": "read_csv"},
    "vaccine": {"func": "read_csv"},
    "variants": {"func": "read_csv"},
    "variant_lookup": {"func": "read_csv"},
    "iceland_mortality": {"func": "read_excel"},
    "ukraine_vaccinations": {"func": "read_excel", "kwargs": {"sheet_name": None}},
    "england_vaccinations": {"func": "read_excel", "kwargs": {"sheet_name": "Vaccine_data"}},
    "israel_mortality": {"func": "read_excel", "kwargs": {"sheet_name": "mortality"}},
    "israel_vaccination": {"func": "read_excel", "kwargs": {"sheet_name": "vaccine data"}},
    "kosovo_mortality": {"func": "read_csv"},
    "lithuania_mortality": {"func": "read_csv"},
    "scotland_mortality": {"func": "read_csv"},
    "scotland_vaccination": {"func": "read_csv"},
    "romania_mortality": {"func": "read_excel"},
    "netherlands_vaccination": {"func": "read_csv"},
    "croatia_mortality": {"func": "read_excel"},
}


def load_raw_data(base_dir: Path, data_reporting_week: str) -> RawData:
    data_dir = base_dir / "Data"
    weekly_dir = data_dir / "Weekly"
    file_map = {
        "country_codes": data_dir / "CountryCode.xlsx",
        "eu_population": data_dir / "EU_population_by_year.xlsx",
        "un_population": data_dir / "UN_population_by_year.xlsx",
        "eu_population_fine": data_dir / "EU_population_by_year_finer_ages.xlsx",
        "un_population_fine": data_dir / "UN_population_by_year_finer_ages.xlsx",
        "seroprevalence": data_dir / "seroprevalence.csv",
        "variants_gisaid": data_dir / "Variants_GISAID.csv",
        "deaths": weekly_dir / f"tessy_aggregated_all_weeks_incl_new_age_sex_{data_reporting_week}.csv",
        "cases": weekly_dir / f"tessy_aggregated_all_weeks_incl_new_age_sex_{data_reporting_week}.csv",
        "vaccine": weekly_dir / "2023_vaccine_rollout_dataset.csv",
        "variants": weekly_dir / f"variant_combined_long_tessy_sublineages_{data_reporting_week}.csv",
        "variant_lookup": weekly_dir / f"variant_lookup_{data_reporting_week}.csv",
        "iceland_mortality": data_dir / "Iceland_mortality_data.xlsx",
        "ukraine_vaccinations": data_dir / "Ukraine_vaccination.xlsx",
        "england_vaccinations": data_dir / "England_vaccination_data.xlsx",
        "israel_mortality": data_dir / "Israel_mortality_vaccination.xlsx",
        "israel_vaccination": data_dir / "Israel_mortality_vaccination.xlsx",
        "kosovo_mortality": data_dir / "Kosovo_mortality.csv",
        "lithuania_mortality": data_dir / "Lithuania_mortality.csv",
        "scotland_mortality": data_dir / "Scotland_mortality.csv",
        "scotland_vaccination": data_dir / "Scotland_vaccination_by_dose.csv",
        "romania_mortality": data_dir / "Romania_mortality.xlsx",
        "netherlands_vaccination": data_dir / "Netherlands_vaccination.csv",
        "croatia_mortality": data_dir / "Croatia_mortality.xlsx",
    }

    loaded = {}
    for key, path in file_map.items():
        reader = READERS[key]
        kwargs = reader.get("kwargs", {})
        func = reader["func"]
        if func == "read_excel":
            obj = pd.read_excel(path, **kwargs)
            if key == "ukraine_vaccinations" and isinstance(obj, dict):
                loaded[key] = pd.concat(obj.values(), ignore_index=True, sort=False)
            else:
                loaded[key] = obj
        else:
            loaded[key] = pd.read_csv(path, **kwargs)
    return RawData(**loaded)
