# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Overview

This repository calculates the number of lives saved by COVID-19 vaccination programs in the WHO European Region (December 2020 to March 2023). The analysis accompanies the manuscript "Estimated number of lives directly saved by COVID-19 vaccination programmes in the WHO European Region."

The project contains both an R implementation (original) and a Python translation that handles preprocessing/intermediate dataset generation.

## Running the Code

### R Analysis (Main Analysis)

To run the main R analysis with default settings:

```r
Rscript main.R
```

This runs the primary analysis through `Running_deaths_averted_report.R` with `sensitivity = "no"`. Uncomment other sensitivity scenarios in `main.R` to run different analyses.

**Important:** The R code sets `OMP_NUM_THREADS=1` and `MKL_NUM_THREADS=1` to avoid OpenMP shared memory issues in sandboxed environments.

### Python Preprocessing Pipeline

**Standard preprocessing (calculates lives saved using Meslé et al. formula):**

```bash
python -m code_python.preprocessing --reporting-week 2023-W12 --data-reporting-week 2023-W19
```

This generates the intermediate dataset at `Outputs_python/expected_cases_<reporting_week>.parquet`.

**Experimentation dataset (for testing alternative formulas):**

```bash
python -m code_python.preprocessing.experimentation_dataset --reporting-week 2023-W12 --data-reporting-week 2023-W19 --output-format csv
```

This creates `Outputs_python/experimentation_dataset_<reporting_week>.csv` containing:
- **Vaccination coverage by time-since-last-dose (TSLD)**: `fd_1`, `fd_2`, ..., `fd_208` (first dose), `sd_1`, ..., `sd_208` (second dose), `ad1_1`, ..., `ad1_208` (first booster), etc.
- **Vaccine effectiveness by TSLD**: `ve_fd_1`, `ve_fd_2`, ..., `ve_sd_1`, etc.
- **Mortality**: `DeathsObserved`, `DeathsObserved.roll` (3-week rolling average)
- **Variants**: `Variant` (Index, Alpha, Delta, Omicron)
- **Seroprevalence**: `seroprevalence` (prior immunity estimates)
- **Cumulative vaccination**: `nFirstDose`, `nSecondDose`, `nDoseAdditional1/2/3`
- **Population**: `Denominator`
- **Metadata**: `ReportCountry`, `TargetGroup`, `year_week`

This dataset allows you to **experiment with alternative formulas** for calculating lives saved without re-running the entire preprocessing pipeline.

**Optional arguments:**
- `--reporting-week`: Last week of analysis (default: `2023-W12`)
- `--data-reporting-week`: Week when data was reported (default: `2023-W19`)
- `--age-group`: Age grouping strategy (default: `"Include finer older"`)
- `--period`: Analysis period (default: `"Vaccination"`)
- `--sensitivity`: Sensitivity analysis scenario (default: `"no"`)
- `--output-format`: Output format - `parquet` or `csv` (default: `"parquet"`)

Notebooks in `code_python/notebooks/` provide quick summaries and visualizations of the results.

## Architecture

### High-Level Workflow: Two-Stage Process

The R analysis consists of **two distinct stages** as described in Meslé et al. (2024):

**Stage 1: Preprocessing**
Data loading, cleaning, and preparation to create clean, intermediate datasets that can be used for analysis.

**Stage 2: Analysis & Calculation**
Using the preprocessed data to calculate expected deaths, lives saved by vaccination, and generate results tables and visualizations.

### R Implementation

The R code is structured around these two stages:

#### Entry Points
- `main.R`: Primary entry point with sensitivity scenario configuration
- `Running_deaths_averted_report.R`: Orchestrates both preprocessing and analysis stages

#### Stage 1: Preprocessing (Data Cleaning & Preparation)

These scripts clean raw surveillance data and prepare intermediate datasets:

**Vaccination Data Cleaning:**
- `R/01A_Clean_vaccination_data.R`: Clean vaccination data from TESSy for broad age groups (25-49, 50-59, 60+)
- `R/01B_Clean_vaccination_data_fine_ages.R`: Clean vaccination data for finer age stratification (60-69, 70-79, 80+)
- `R/01_Clean_Ukraine_vaccination_data.R`: Handle Ukraine-specific vaccination data

**Mortality Data Cleaning:**
- `R/02A_Clean_mortality_data.R`: Clean mortality data from TESSy for broad age groups
- `R/02B_Clean_mortality_data_fine_ages.R`: Clean mortality data for finer age stratification
- `R/01_Clean_Iceland_mortality_data.R`: Handle Iceland-specific mortality data (separate data source)

**Vaccine Effectiveness (VE) Calculation:**
- `R/0_VE_meta_analysis.R`: Perform meta-analysis on published VE estimates
- `R/0_calc_ve_by_variant.R`: Calculate VE by variant (Index, Alpha, Delta, Omicron)
- `R/0_calc_ve_by_variant_sensitivity.R`: VE calculations for sensitivity analyses

**Time-Since-Vaccination Categorization:**
- `R/0_categorise_time_since_vaccination.R`: Categorize vaccination status by time since each dose (to model waning immunity)

**Utility Functions:**
- `R/0_functions.R`: Helper functions including population data cleaning, country name standardization, etc.

**Preprocessed Outputs:**
The preprocessing stage produces intermediate CSV files saved to `Outputs/Sensitivity_analyses/`:
- `Expected_cases_<reporting_week>.csv`: Main intermediate dataset with vaccination coverage, mortality, variant periods, VE, and seroprevalence
- `Expected_cases_finer_older_<reporting_week>.csv`: Same but with finer age stratification for older adults

#### Stage 2: Analysis & Calculation (Lives Saved Estimation)

**Core Calculation:**
- `Deaths_averted_calculations.R`: Contains `calculate.expected.deaths()` function - the core algorithm that:
  - Merges vaccination coverage with mortality data
  - Assigns variant-specific VE to each week
  - Categorizes time since vaccination for waning immunity
  - Incorporates seroprevalence (prior immunity)
  - Calculates expected deaths in the absence of vaccination
  - Calculates deaths averted for each dose

**Formula (from Meslé et al., 2024):**
```
DeathsAverted = DeathsObserved × (VE × VaccinationCoverage) / (1 - VE × VaccinationCoverage)
```

This is computed for each week, age group, dose, and variant, accounting for:
- Waning immunity (0.25% decline in VE per week)
- Prior immunity via seroprevalence
- Time lag from vaccination to protection (2 weeks for dose 1, 1 week for subsequent doses)

**Results Tables & Visualizations (R/ directory, A* prefix):**
- `R/A01_Create_data_summary_table.R`: Supplementary Table 1 (data availability by country)
- `R/A01_Create_data_summary_heatmap.R`: Heatmap visualization of data availability
- `R/A09_Create_table_3.R`: Table 4 in paper - overall summary by country (age 25+)
- `R/A10_Create_table_4.R`: Table 5 in paper - finer summary by country and age group
- `R/A11A_Create_summary_panel.R`: Figure 1 in paper - summary panel
- `R/A11B_Create_summary_panel_finer_older.R`: Supplementary Figure 1 - summary for older age groups
- `R/A04_Plot_country_mortality_curves.R`: Figures 2 and 3 - mortality rate plots
- `R/A05A_Plot_country_vaccination_curves.R`: Figures 4 and 5 - vaccination coverage plots
- `R/A05B_Plot_regional_vaccination_curves.R`: Regional proportion of lives saved
- `R/A06_Plot_country_expected_cases.R`: Figure 6 - expected vs observed mortality
- `R/A13_Create_summary_variant_table.R`: Summary table by variant
- `R/A14_Create_summary_expected_variant_table.R`: Expected deaths by variant
- `R/A03_Create_sensitivity_summary_table.R`: Sensitivity analysis summary tables
- `R/A03_Create_sensitivity_summary_plot.R`: Sensitivity analysis plots

### Python Implementation

The Python translation focuses on preprocessing and generating the intermediate `expected_cases` dataset.

**Entry Point:**
- `code_python/preprocessing/__main__.py`: CLI entry that parses arguments and runs the pipeline

**Pipeline Orchestration:**
- `code_python/preprocessing/pipeline.py`: Class `PreprocessingPipeline` coordinates all preprocessing steps, mirroring `Running_deaths_averted_report.R`

**Configuration:**
- `code_python/config.py`: `AnalysisConfig` dataclass holds all runtime parameters (weeks, age groups, sensitivity scenarios, countries)

**Core Modules (code_python/preprocessing/):**
- `calculations.py`: `calculate_expected_deaths()` - Python translation of the core deaths-averted calculation
- `vaccination.py`: Clean vaccination data
- `mortality.py`: Clean and aggregate mortality data across countries
- `population.py`: Clean population denominators
- `variants.py`: Calculate variant wave periods by country
- `ve.py`: Calculate vaccine effectiveness by variant via meta-analysis
- `seroprevalence.py`: Fill missing seroprevalence data
- `time_since.py`: Categorize time since vaccination for waning immunity modeling
- `countries.py`: Create data summary table of which countries/weeks have data
- `data_io.py`: Load raw data files (Excel, CSV) from `Data/` directory
- `utils.py`: Week/date templates and helper functions

**Key Calculation Logic:**

Both R and Python implementations compute deaths averted using the formula:

```
DeathsAverted = DeathsObserved × (VE × VaccinationCoverage) / (1 - VE × VaccinationCoverage)
```

This is done for each dose, variant, age group, and week, accounting for:
- Time since vaccination (waning immunity)
- Prior immunity via seroprevalence
- Variant-specific vaccine effectiveness

### Data Structure

**Inputs (Data/ directory):**
- Weekly mortality data by country/age from TESSy (European Surveillance System)
- Weekly vaccination doses by country/age from TESSy
- Population denominators from Eurostat and UN World Population Prospects
- Variant dominance periods by country
- Seroprevalence estimates
- Country-specific supplementary data (Iceland, Israel, Kosovo, Lithuania, etc.)

**Outputs:**
- R: `Outputs/` - Contains CSV files with expected cases, summary tables, and figures
- Python: `Outputs_python/` - Contains Parquet files with intermediate expected cases dataset

### Key Configuration Parameters

Parameters set at the top of `Running_deaths_averted_report.R` (or via Python CLI):

- `reporting.week`: Last week of analysis (e.g., `"2023-W12"`)
- `data.reporting.week`: Week data was extracted from surveillance system (e.g., `"2023-W19"`)
- `age.group`: Age stratification - options include `"25+"`, `"50+"`, `"60+"`, `"Include finer older"`, `"Include finer older only"`, `"All"`
- `Period`: Analysis period - `"Vaccination"` (full period) or `"Pre-Omicron"` (up to 2021-W50)
- `sensitivity`: Sensitivity analysis scenario - `"no"` (main analysis) or specific scenarios like `"yes_VE_low"`, `"yes_waning_short"`, etc.
- Lists of countries with partial reporting, no reporting, or finer age group reporting

### Sensitivity Analyses

Multiple sensitivity scenarios are supported (configured via the `sensitivity` variable):

- `"no"`: Main analysis
- `"no_waning"`: No waning immunity
- `"no_waning_original_ve"`: No waning + original VE estimates
- `"yes_prior_immunity"`: Alternative prior immunity discount
- `"yes_VE_low"` / `"yes_VE_high"`: Low/high VE bounds
- `"yes_lag_short"` / `"yes_lag_long"`: Varying lag between vaccination and protection
- `"yes_waning_short"` / `"yes_waning_long"`: Varying waning immunity timescales

## Important Notes

### Country-Specific Handling

Several countries require custom data processing:
- **Iceland**: Custom mortality data cleaning (`R/01_Clean_Iceland_mortality_data.R`)
- **Croatia, Israel, Kosovo, Lithuania, Scotland, Romania**: Country-specific mortality files in `Data/`
- **UK nations**: Split into England, Scotland, Wales, Northern Ireland
- **Countries excluded**: Belarus, Bulgaria, Bosnia and Herzegovina, Georgia, Kazakhstan, Kyrgyzstan, Russian Federation, Serbia, Uzbekistan (no reporting)

### Age Group Handling

The code supports multiple age stratifications:
- Standard: 25-49, 50-59, 60+
- Finer older: 25-49, 50-59, 60-69, 70-79, 80+

When `age.group = "Include finer older only"`, the code filters out the aggregated "Age 60+" group to avoid double-counting with the finer age bins.

### Week Format

ISO weeks are used throughout (e.g., `"2023-W12"`). The R code uses `ISOweek` package and Python uses custom utilities in `utils.py` for week arithmetic and conversions.

### Data Assumptions

- Weekly country-level, age-group-specific mortality and vaccination data must be provided
- Vaccine effectiveness estimates come from meta-analysis of published literature
- Seroprevalence data is interpolated where missing
- Prior immunity from infection is assumed to provide some protection, factored into VE calculations

## Experimenting with Alternative Formulas

### The Meslé et al. (2024) Formula

The paper uses the following formula to calculate lives saved:

```
DeathsAverted_dose_d = DeathsObserved × (VE_d × Coverage_d) / (1 - Σ(VE_i × Coverage_i))
```

Where:
- `d` = dose number (1-5)
- `VE_d` = vaccine effectiveness for dose `d`, accounting for time since vaccination and variant
- `Coverage_d` = proportion of population with dose `d` at specific time-since-last-dose
- The denominator sums over all doses

**Key features:**
- VE wanes at 0.25% per week
- VE is adjusted for prior immunity: `VE_adjusted = seroprevalence × VE + (1 - seroprevalence) × VE`
- Time lag from vaccination to protection: 2 weeks (dose 1), 1 week (subsequent doses)
- Coverage is broken down by time-since-last-dose (208 weeks maximum)

### How to Experiment

1. **Generate the experimentation dataset** (contains all inputs WITHOUT computing lives saved):
   ```bash
   python -m code_python.preprocessing.experimentation_dataset --output-format parquet
   ```

2. **Load in Python and explore**:
   ```python
   import pandas as pd
   df = pd.read_parquet("Outputs_python/experimentation_dataset_2023-W12.parquet")

   # Key columns:
   # - fd_1, fd_2, ..., fd_208: Coverage for first dose by weeks since vaccination
   # - ve_fd_1, ve_fd_2, ...: VE for first dose by weeks since vaccination
   # - sd_*, ad1_*, ad2_*, ad3_*: Same for other doses
   # - DeathsObserved.roll: 3-week rolling average of observed deaths
   # - Variant: Dominant variant (Index, Alpha, Delta, Omicron)
   # - seroprevalence: Prior immunity estimate
   ```

3. **Apply alternative formulas**:
   ```python
   # Example: Calculate VE × Coverage for first dose
   fd_cols = [c for c in df.columns if c.startswith('fd_')]
   ve_fd_cols = [f've_{c}' for c in fd_cols]

   # Effective protection from first dose (sum across all TSLD)
   df['fd_protection'] = sum(df[fd] * df[ve] for fd, ve in zip(fd_cols, ve_fd_cols))

   # Now experiment with different formulas for lives saved!
   # E.g., different denominators, different VE adjustments, etc.
   ```

4. **Compare results** with the Meslé et al. estimates (included in the dataset as `DeathsAvertedDose1-5` and `TotalAverted`)

### Debugging/Validation

To ensure the Python preprocessing matches the R results:

1. Compare intermediate outputs:
   - R: `Outputs/Sensitivity_analyses/Expected_cases_finer_older_2023-W12.csv`
   - Python: `Outputs_python/experimentation_dataset_2023-W12.csv`

2. Key columns to check:
   - `DeathsObserved`, `DeathsObserved.roll`: Should match exactly
   - `Denominator`: Population should match
   - `nFirstDose`, `nSecondDose`, etc.: Cumulative vaccination should match
   - `Variant`: Variant assignments should match
   - `seroprevalence`: Should be identical

3. If there are discrepancies, check:
   - Week format consistency (ISO weeks)
   - Country name standardization
   - Age group definitions
   - VE calculation logic in `code_python/preprocessing/ve.py`
