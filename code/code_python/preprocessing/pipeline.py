"""High-level preprocessing pipeline that mirrors ``Running_deaths_averted_report.R``."""
from __future__ import annotations

from pathlib import Path
from typing import Tuple

import pandas as pd

from ..config import AnalysisConfig
from .calculations import CalculationContext, calculate_expected_deaths
from .countries import create_data_summary_table
from .data_io import RawData, load_raw_data
from .mortality import calculate_mortality_by_age_update, clean_iceland_mortality
from .population import clean_population_data
from .seroprevalence import fill_missing_seroprevalence
from .utils import WeekTemplates, build_week_templates
from .variants import calculate_variant_waves
from .vaccination import clean_vaccination_data
from .ve import calc_ve_by_variant_sensitivity, run_meta_analysis


class PreprocessingPipeline:
    def __init__(self, config: AnalysisConfig) -> None:
        self.config = config
        self.week_templates: WeekTemplates | None = None
        self.raw_data: RawData | None = None

    def load_inputs(self) -> None:
        self.raw_data = load_raw_data(self.config.base_dir, self.config.data_reporting_week)
        self.week_templates = build_week_templates(
            self.config.start_week_period,
            self.config.end_week_period,
            start_week_omicron="2021-51",
            reporting_cutoff=self.config.reporting_week.replace("W", ""),
        )

    def _prepare_population(self) -> Tuple[pd.DataFrame, pd.DataFrame]:
        assert self.raw_data is not None
        pop = clean_population_data(self.raw_data.eu_population, self.raw_data.un_population)
        pop_fine = clean_population_data(self.raw_data.eu_population_fine, self.raw_data.un_population_fine)
        return pop, pop_fine

    def _prepare_mortality(self) -> pd.DataFrame:
        assert self.raw_data is not None and self.week_templates is not None
        iceland = clean_iceland_mortality(
            self.raw_data.iceland_mortality,
            self.week_templates.omicron_weeks,
            resolution="",
        )
        deaths_age = calculate_mortality_by_age_update(
            self.raw_data.deaths,
            self.raw_data.croatia_mortality,
            self.raw_data.iceland_mortality,
            self.raw_data.israel_mortality,
            self.raw_data.kosovo_mortality,
            self.raw_data.lithuania_mortality,
            self.raw_data.scotland_mortality,
            self.raw_data.romania_mortality,
            self.week_templates.year_months,
            self.week_templates.omicron_weeks,
        )
        return deaths_age

    def run(self) -> pd.DataFrame:
        self.load_inputs()
        assert self.raw_data is not None and self.week_templates is not None

        population, population_fine = self._prepare_population()
        deaths_age = self._prepare_mortality()
        vax_clean = clean_vaccination_data(
            self.raw_data.vaccine,
            self.raw_data.country_codes,
            population,
            self.week_templates.reporting_weeks,
        )

        sero = fill_missing_seroprevalence(self.raw_data.seroprevalence)
        ve_values = run_meta_analysis(self.config.base_dir / "Data" / "VE_values.csv")
        ve_by_variant = calc_ve_by_variant_sensitivity(self.config.sensitivity, ve_values)

        countries_included = create_data_summary_table(
            self.raw_data.deaths,
            self.raw_data.vaccine,
            self.raw_data.variants,
            self.raw_data.country_codes,
            self.config.countries_partial_reporting,
            self.config.countries_no_reporting,
            self.week_templates.omicron_weeks,
            self.raw_data.england_vaccinations,
            self.raw_data.variants_gisaid,
        )

        context = CalculationContext(
            reporting_weeks=self.week_templates.reporting_weeks,
            omicron_weeks=self.week_templates.omicron_weeks,
            year_months=self.week_templates.year_months,
            age_group=self.config.age_group,
            period=self.config.period,
            sensitivity=self.config.sensitivity,
        )

        variant_waves = calculate_variant_waves(
            self.raw_data.variants,
            self.raw_data.variant_lookup,
            self.week_templates.year_months,
            countries_included,
        )

        expected = calculate_expected_deaths(
            deaths_age,
            vax_clean=vax_clean,
            variant_waves=variant_waves,
            ve_by_variant=ve_by_variant,
            seroprevalence=sero,
            countries_included=countries_included,
            context=context,
        )

        output_path = self.config.outputs_dir / f"expected_cases_{self.config.reporting_week}.parquet"
        expected.to_parquet(output_path, index=False)
        return expected


def run_pipeline(config: AnalysisConfig | None = None) -> pd.DataFrame:
    cfg = config or AnalysisConfig()
    pipeline = PreprocessingPipeline(cfg)
    return pipeline.run()
