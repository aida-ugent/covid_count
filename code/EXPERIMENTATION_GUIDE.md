# Guide to Experimenting with Alternative Lives-Saved Formulas

This guide explains how to use the experimentation dataset to test alternative formulas for calculating COVID-19 lives saved by vaccination.

## Quick Start

### 1. Generate the Experimentation Dataset

```bash
# Activate the pylab conda environment
conda activate pylab

# Generate the dataset (takes ~2-3 minutes)
python -m code_python.preprocessing.experimentation_dataset \
    --reporting-week 2023-W12 \
    --data-reporting-week 2023-W19 \
    --output-format csv
```

**Output:** `Outputs_python/experimentation_dataset_2023-W12.csv` (284 MB, 13,487 rows, 2,103 columns)

### 2. Run the Example Script

```bash
python code_python/notebooks/experiment_formulas.py
```

This demonstrates:
- ✅ Reproducing the Meslé et al. (2024) formula
- ✅ Implementing an alternative simple proportional formula
- ✅ Comparing the results

**Expected output:**
- Meslé formula: ~1,037,760 lives saved
- Simple formula: ~424,902 lives saved (41% of Meslé)
- The simple formula is more conservative

### 3. Validate Against R (Optional)

```bash
# First, run the R analysis to generate comparison data
Rscript main.R

# Then validate
python code_python/notebooks/validate_preprocessing.py
```

## Understanding the Dataset

### Key Columns

**Metadata:**
- `ReportCountry`: Country name
- `TargetGroup`: Age group (Age 25-49, Age 50-59, Age 60+)
- `year_week`: ISO week (e.g., "2023-W12")
- `Variant`: Dominant variant (Index, Alpha, Delta, Omicron, Gamma)
- `Denominator`: Population size for the age group

**Vaccination (Weekly & Cumulative):**
- `FirstDose`, `SecondDose`, `DoseAdditional1/2/3`: Weekly vaccine doses administered
- `nFirstDose`, `nSecondDose`, `nDoseAdditional1/2/3`: Cumulative doses

**Mortality:**
- `DeathsObserved`: Weekly observed deaths
- `DeathsObserved.roll`: 3-week rolling average

**Coverage by Time-Since-Last-Dose (TSLD):**
- `fd_1` through `fd_208`: Proportion with first dose, by weeks since vaccination
- `sd_1` through `sd_208`: Proportion with second dose, by weeks since vaccination
- `ad1_1` through `ad1_208`: Proportion with first booster, by weeks since vaccination
- `ad2_1` through `ad2_208`: Proportion with second booster, by weeks since vaccination
- `ad3_1` through `ad3_208`: Proportion with third booster, by weeks since vaccination

**Vaccine Effectiveness by TSLD:**
- `ve_fd_1` through `ve_fd_208`: VE for first dose, by weeks since vaccination
- `ve_sd_1` through `ve_sd_208`: VE for second dose, by weeks since vaccination
- `ve_ad1_1` through `ve_ad1_208`: VE for first booster, by weeks since vaccination
- Similar for `ve_ad2_*` and `ve_ad3_*`

**VE Features:**
- Wanes at 0.25% per week
- Adjusted for prior immunity: `VE_adj = seroprevalence × VE + (1 - seroprevalence) × VE`
- Variant-specific (different VE for Alpha, Delta, Omicron)

**Other:**
- `seroprevalence`: Estimated proportion with prior infection immunity

## The Meslé et al. (2024) Formula

### Mathematical Formula

For each dose `d`:

```
DeathsAverted_d = DeathsObserved × (VE_d × Coverage_d) / (1 - Σ(VE_i × Coverage_i))
```

Where:
- `VE_d × Coverage_d` = Effective protection from dose `d` (summed across all TSLD)
- `1 - Σ(VE_i × Coverage_i)` = Proportion of population unprotected by any dose

### Implementation in Python

```python
import pandas as pd
import numpy as np

df = pd.read_csv("Outputs_python/experimentation_dataset_2023-W12.csv")

# Calculate VE × Coverage for each dose (summed across all TSLD)
dose_prefixes = ["fd_", "sd_", "ad1_", "ad2_", "ad3_"]
intermediates = {}

for prefix in dose_prefixes:
    cov_cols = [c for c in df.columns if c.startswith(prefix)]
    ve_cols = [f"ve_{c}" for c in cov_cols]

    if cov_cols:
        intermediates[prefix] = sum(df[cov] * df[ve] for cov, ve in zip(cov_cols, ve_cols))

# Denominator: 1 - total protection
total_protection = sum(intermediates.values())
denominator = 1 - total_protection

# Lives saved for each dose
df["DeathsAvertedDose1"] = np.round(df["DeathsObserved.roll"] * (intermediates["fd_"] / denominator))
df["DeathsAvertedDose2"] = np.round(df["DeathsObserved.roll"] * (intermediates["sd_"] / denominator))
# ... similarly for other doses
```

## Example Alternative Formulas

### 1. Simple Proportional Formula

**Concept:** Deaths averted are directly proportional to protection, without accounting for reduced susceptible pool.

```python
DeathsAverted_d = DeathsObserved × (VE_d × Coverage_d)
```

**Result:** More conservative (~41% of Meslé estimate)

### 2. Alternative Denominator

**Concept:** Only account for protection from earlier doses, not the current dose.

```python
# For dose d, denominator excludes doses d and later
denominator_d = 1 - Σ(VE_i × Coverage_i for i < d)
DeathsAverted_d = DeathsObserved × (VE_d × Coverage_d) / denominator_d
```

### 3. Age-Stratified VE

**Concept:** Use different VE for different age groups (currently the same VE is used for all ages).

```python
# Define age-specific VE adjustments
ve_adjustment = {
    "Age 25-49": 0.9,  # 10% lower VE
    "Age 50-59": 1.0,  # Same
    "Age 60+": 1.1,    # 10% higher VE
}

# Apply adjustments
for age_group, factor in ve_adjustment.items():
    mask = df["TargetGroup"] == age_group
    for ve_col in ve_cols:
        df.loc[mask, ve_col] *= factor
```

### 4. Non-Linear Waning

**Concept:** VE doesn't wane linearly; it drops faster initially then plateaus.

```python
# Current: VE_t = VE_0 × 0.9975^t (0.25% per week)
# Alternative: Exponential decay
# VE_t = VE_0 × exp(-λt) where λ controls decay rate

lambda_param = 0.005  # Adjust to control waning speed
weeks_since = np.arange(1, 209)
waning_factor = np.exp(-lambda_param * weeks_since)

# Apply to VE columns
for i, week in enumerate(weeks_since, 1):
    for prefix in ["fd_", "sd_", "ad1_", "ad2_", "ad3_"]:
        ve_col = f"ve_{prefix}{week}"
        if ve_col in df.columns:
            df[ve_col] *= waning_factor[i-1]
```

## Workflow for Your Own Experiments

### Step 1: Load Data

```python
import pandas as pd
import numpy as np

df = pd.read_csv("Outputs_python/experimentation_dataset_2023-W12.csv")
print(f"Loaded {len(df)} rows, {len(df.columns)} columns")
```

### Step 2: Implement Your Formula

```python
def my_custom_formula(df):
    """Your custom formula here."""
    df = df.copy()

    # Example: Different VE adjustment
    # ... your logic ...

    # Calculate lives saved
    df["DeathsAverted_custom"] = # ... your calculation ...

    return df

df = my_custom_formula(df)
```

### Step 3: Aggregate & Compare

```python
# Aggregate by country and age group
results = df.groupby(["ReportCountry", "TargetGroup"]).agg({
    "DeathsAverted_custom": "sum",
    "DeathsObserved": "sum",
}).reset_index()

# Total lives saved
total_saved = results["DeathsAverted_custom"].sum()
print(f"Total lives saved (custom formula): {total_saved:,.0f}")

# Save results
results.to_csv("Outputs_python/my_custom_results.csv", index=False)
```

## Tips for Experimentation

1. **Start simple**: Test one modification at a time
2. **Validate assumptions**: Check if your changes make biological/epidemiological sense
3. **Compare with Meslé**: Understand why your estimates differ
4. **Check edge cases**: Ensure your formula handles zero coverage, zero VE, etc.
5. **Document changes**: Keep notes on what you modified and why

## Troubleshooting

### Issue: "Column not found"
- Check that you're using the correct column names
- Remember: TSLD columns are `fd_1`, not `fd1`
- VE columns are `ve_fd_1`, not `ve_fd1`

### Issue: "Division by zero"
- Replace zeros in denominator with NaN: `denominator.replace(0, np.nan)`
- Fill NaN results with 0: `df.fillna(0)`

### Issue: Results don't match R
- Check that you're using `DeathsObserved.roll` (3-week rolling average), not `DeathsObserved`
- Ensure you sum VE × Coverage across ALL TSLD columns
- Verify variant assignments match

## References

- **Paper**: Meslé et al. (2024). "Estimated number of lives directly saved by COVID-19 vaccination programmes in the WHO European Region". *The Lancet Respiratory Medicine*, 12(9), 714-727.
- **Repository**: See `CLAUDE.md` for full codebase documentation
- **Example script**: `code_python/notebooks/experiment_formulas.py`
- **Validation**: `code_python/notebooks/validate_preprocessing.py`
