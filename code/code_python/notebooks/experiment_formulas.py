"""Example script for experimenting with alternative lives-saved formulas.

This script demonstrates how to:
1. Load the experimentation dataset
2. Reproduce the Meslé et al. (2024) formula
3. Implement alternative formulas
4. Compare results
"""

import pandas as pd
import numpy as np
from pathlib import Path


def load_experimentation_data(reporting_week="2023-W12"):
    """Load the experimentation dataset."""
    base_dir = Path(__file__).resolve().parents[2]
    data_path = base_dir / "Outputs_python" / f"experimentation_dataset_{reporting_week}.parquet"

    if not data_path.exists():
        # Try CSV
        data_path = base_dir / "Outputs_python" / f"experimentation_dataset_{reporting_week}.csv"

    print(f"Loading data from: {data_path}")
    if data_path.suffix == ".parquet":
        df = pd.read_parquet(data_path)
    else:
        df = pd.read_csv(data_path)

    print(f"Loaded {len(df)} rows, {len(df.columns)} columns")
    return df


def mesle_formula(df):
    """Reproduce the Meslé et al. (2024) formula for lives saved.

    Formula: DeathsAverted_d = DeathsObserved × (VE_d × Cov_d) / (1 - Σ(VE_i × Cov_i))
    """
    df = df.copy()

    # Get all time-since-last-dose columns for each dose
    dose_prefixes = ["fd_", "sd_", "ad1_", "ad2_", "ad3_"]

    # Calculate VE × Coverage for each dose (summed across all TSLD)
    intermediates = {}
    for prefix in dose_prefixes:
        # Get columns: fd_1, fd_2, ..., fd_208 and ve_fd_1, ve_fd_2, ..., ve_fd_208
        cov_cols = [c for c in df.columns if c.startswith(prefix)]
        ve_cols = [f"ve_{c}" for c in cov_cols]

        if cov_cols and all(vc in df.columns for vc in ve_cols):
            # Sum VE × Coverage across all TSLD
            intermediates[prefix] = sum(df[cov] * df[ve] for cov, ve in zip(cov_cols, ve_cols))
        else:
            intermediates[prefix] = 0

    # Calculate denominator: 1 - Σ(VE_i × Cov_i)
    total_protection = sum(intermediates.values())
    denominator = 1 - total_protection
    denominator = denominator.replace(0, np.nan)  # Avoid division by zero

    # Calculate deaths averted for each dose
    df["DeathsAvertedDose1_mesle"] = np.round(df["DeathsObserved.roll"] * (intermediates["fd_"] / denominator))
    df["DeathsAvertedDose2_mesle"] = np.round(df["DeathsObserved.roll"] * (intermediates["sd_"] / denominator))
    df["DeathsAvertedDose3_mesle"] = np.round(df["DeathsObserved.roll"] * (intermediates["ad1_"] / denominator))
    df["DeathsAvertedDose4_mesle"] = np.round(df["DeathsObserved.roll"] * (intermediates["ad2_"] / denominator))
    df["DeathsAvertedDose5_mesle"] = np.round(df["DeathsObserved.roll"] * (intermediates["ad3_"] / denominator))

    df = df.fillna(0)
    df["TotalAverted_mesle"] = (
        df["DeathsAvertedDose1_mesle"]
        + df["DeathsAvertedDose2_mesle"]
        + df["DeathsAvertedDose3_mesle"]
        + df["DeathsAvertedDose4_mesle"]
        + df["DeathsAvertedDose5_mesle"]
    )

    return df


def alternative_formula_simple(df):
    """Alternative formula: Simple proportional attribution.

    Instead of the complex denominator, just use: DeathsAverted_d = DeathsObserved × (VE_d × Cov_d)

    This assumes deaths are directly proportional to protection without accounting for
    the fact that protected people reduce the pool of susceptible individuals.
    """
    df = df.copy()

    dose_prefixes = ["fd_", "sd_", "ad1_", "ad2_", "ad3_"]

    # Calculate VE × Coverage for each dose (summed across all TSLD)
    for i, prefix in enumerate(dose_prefixes, 1):
        cov_cols = [c for c in df.columns if c.startswith(prefix)]
        ve_cols = [f"ve_{c}" for c in cov_cols]

        if cov_cols and all(vc in df.columns for vc in ve_cols):
            protection = sum(df[cov] * df[ve] for cov, ve in zip(cov_cols, ve_cols))
            df[f"DeathsAvertedDose{i}_simple"] = np.round(df["DeathsObserved.roll"] * protection)
        else:
            df[f"DeathsAvertedDose{i}_simple"] = 0

    df = df.fillna(0)
    df["TotalAverted_simple"] = (
        df["DeathsAvertedDose1_simple"]
        + df["DeathsAvertedDose2_simple"]
        + df["DeathsAvertedDose3_simple"]
        + df["DeathsAvertedDose4_simple"]
        + df["DeathsAvertedDose5_simple"]
    )

    return df


def compare_results(df):
    """Compare different formula results."""
    # Compare total lives saved
    agg_dict = {
        "TotalAverted_mesle": "sum",  # Reproduced Meslé formula
        "TotalAverted_simple": "sum",  # Alternative simple formula
        "DeathsObserved": "sum",
    }

    # Only include TotalAverted if it exists (from preprocessing with calculations)
    if "TotalAverted" in df.columns:
        agg_dict["TotalAverted"] = "sum"

    comparison = df.groupby(["ReportCountry", "TargetGroup"]).agg(agg_dict).reset_index()

    # Calculate differences
    if "TotalAverted" in comparison.columns:
        comparison["Diff_mesle"] = comparison["TotalAverted_mesle"] - comparison["TotalAverted"]
        comparison["Diff_simple"] = comparison["TotalAverted_simple"] - comparison["TotalAverted"]
    else:
        # If no original calculation, compare formulas to each other
        comparison["Diff_simple_vs_mesle"] = comparison["TotalAverted_simple"] - comparison["TotalAverted_mesle"]

    return comparison


def main():
    """Main analysis workflow."""
    print("=== COVID-19 Vaccination Lives Saved: Formula Experimentation ===\n")

    # Load data
    df = load_experimentation_data()

    # Show data structure
    print("\n--- Data Structure ---")
    print(f"Countries: {df['ReportCountry'].nunique()}")
    print(f"Age groups: {df['TargetGroup'].unique()}")
    print(f"Weeks: {df['year_week'].min()} to {df['year_week'].max()}")
    print(f"Variants: {df['Variant'].unique()}")

    # Count TSLD columns
    tsld_cols = [c for c in df.columns if any(c.startswith(p) for p in ["fd_", "sd_", "ad1_", "ad2_", "ad3_"])]
    ve_cols = [c for c in df.columns if c.startswith("ve_")]
    print(f"\nTime-since-last-dose columns: {len(tsld_cols)}")
    print(f"VE columns: {len(ve_cols)}")

    # Apply formulas
    print("\n--- Applying Formulas ---")
    print("1. Reproducing Meslé et al. (2024) formula...")
    df = mesle_formula(df)

    print("2. Applying alternative simple formula...")
    df = alternative_formula_simple(df)

    # Compare results
    print("\n--- Comparison Results ---")
    comparison = compare_results(df)

    print("\nTop 10 countries by lives saved (Meslé formula):")
    cols_to_show = ["ReportCountry", "TargetGroup", "TotalAverted_mesle", "TotalAverted_simple"]
    if "TotalAverted" in comparison.columns:
        cols_to_show.insert(2, "TotalAverted")
    print(comparison.nlargest(10, "TotalAverted_mesle")[cols_to_show])

    if "Diff_mesle" in comparison.columns:
        print("\n\nValidation: Meslé formula reproduction")
        print(f"Mean absolute difference: {comparison['Diff_mesle'].abs().mean():.2f} lives")
        print(f"Max absolute difference: {comparison['Diff_mesle'].abs().max():.0f} lives")
        print(f"Total difference: {comparison['Diff_mesle'].sum():.0f} lives")

        if comparison['Diff_mesle'].abs().mean() < 1:
            print("✓ Meslé formula successfully reproduced!")
        else:
            print("✗ Some discrepancy in Meslé formula reproduction - check logic")

    print("\n\nComparison: Simple vs Meslé formula")
    print(f"Simple formula estimates {comparison['TotalAverted_simple'].sum():.0f} lives saved")
    print(f"Meslé formula estimates {comparison['TotalAverted_mesle'].sum():.0f} lives saved")
    print(f"Difference: {(comparison['TotalAverted_simple'].sum() - comparison['TotalAverted_mesle'].sum()):.0f} lives")

    ratio = comparison['TotalAverted_simple'].sum() / comparison['TotalAverted_mesle'].sum()
    print(f"Ratio (Simple/Meslé): {ratio:.3f}")

    if ratio < 1:
        print("→ Simple formula is more conservative (estimates fewer lives saved)")
    else:
        print("→ Simple formula is more liberal (estimates more lives saved)")

    # Save comparison
    output_path = Path(__file__).resolve().parents[2] / "Outputs_python" / "formula_comparison.csv"
    comparison.to_csv(output_path, index=False)
    print(f"\n\nFull comparison saved to: {output_path}")

    print("\n=== Done! ===")


if __name__ == "__main__":
    main()
