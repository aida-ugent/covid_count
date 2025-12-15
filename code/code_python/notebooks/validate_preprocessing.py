"""Validate that Python preprocessing matches R output.

This script compares key columns between:
- R output: Outputs/Sensitivity_analyses/Expected_cases_finer_older_2023-W12.csv
- Python output: Outputs_python/experimentation_dataset_2023-W12.csv
"""

import pandas as pd
from pathlib import Path


def load_r_output(base_dir, reporting_week="2023-W12"):
    """Load R preprocessing output."""
    r_path = base_dir / "Outputs" / "Sensitivity_analyses" / f"Expected_cases_finer_older_{reporting_week}.csv"
    if not r_path.exists():
        print(f"R output not found at: {r_path}")
        print("Run the R analysis first with: Rscript main.R")
        return None

    df = pd.read_csv(r_path)
    print(f"Loaded R output: {len(df)} rows, {len(df.columns)} columns")
    return df


def load_python_output(base_dir, reporting_week="2023-W12"):
    """Load Python preprocessing output."""
    py_path = base_dir / "Outputs_python" / f"experimentation_dataset_{reporting_week}.csv"
    if not py_path.exists():
        print(f"Python output not found at: {py_path}")
        print("Run: python -m code_python.preprocessing.experimentation_dataset")
        return None

    df = pd.read_csv(py_path)
    print(f"Loaded Python output: {len(df)} rows, {len(df.columns)} columns")
    return df


def compare_key_columns(r_df, py_df):
    """Compare key columns between R and Python outputs."""
    print("\n=== Validation: Key Column Comparison ===\n")

    # Merge on key columns
    merged = r_df.merge(
        py_df,
        left_on=["ReportCountry", "TargetGroup", "year_week"],
        right_on=["ReportCountry", "TargetGroup", "year_week"],
        suffixes=("_R", "_Python"),
        how="inner",
    )

    print(f"Matched {len(merged)} rows between R and Python outputs\n")

    # Columns to compare
    compare_cols = [
        ("Denominator", "Population denominator"),
        ("DeathsObserved", "Observed deaths"),
        ("nFirstDose", "Cumulative first dose"),
        ("nSecondDose", "Cumulative second dose"),
        ("nDoseAdditional1", "Cumulative first booster"),
    ]

    all_match = True
    for col, description in compare_cols:
        r_col = f"{col}_R"
        py_col = f"{col}_Python"

        if r_col not in merged.columns or py_col not in merged.columns:
            print(f"⚠ {description} ({col}): Column not found in one of the outputs")
            all_match = False
            continue

        # Calculate differences
        diff = (merged[r_col] - merged[py_col]).abs()
        max_diff = diff.max()
        mean_diff = diff.mean()
        pct_exact = (diff < 0.01).mean() * 100

        print(f"{description} ({col}):")
        print(f"  Max difference: {max_diff:.2f}")
        print(f"  Mean difference: {mean_diff:.6f}")
        print(f"  % exact matches: {pct_exact:.1f}%")

        if pct_exact > 99:
            print(f"  ✓ PASS\n")
        else:
            print(f"  ✗ FAIL - Check preprocessing logic\n")
            all_match = False

    # Compare variants
    if "Variant_R" in merged.columns and "Variant_Python" in merged.columns:
        variant_match = (merged["Variant_R"] == merged["Variant_Python"]).mean() * 100
        print(f"Variant assignments:")
        print(f"  % matching: {variant_match:.1f}%")
        if variant_match > 99:
            print(f"  ✓ PASS\n")
        else:
            print(f"  ✗ FAIL - Check variant wave logic\n")
            all_match = False

    if all_match:
        print("\n✅ All validation checks PASSED!")
        print("Python preprocessing matches R output.")
    else:
        print("\n⚠ Some validation checks FAILED!")
        print("Review the preprocessing logic for discrepancies.")

    return merged


def main():
    """Main validation workflow."""
    base_dir = Path(__file__).resolve().parents[2]

    print("=== Python vs R Preprocessing Validation ===\n")

    # Load outputs
    r_df = load_r_output(base_dir)
    py_df = load_python_output(base_dir)

    if r_df is None or py_df is None:
        print("\n❌ Cannot proceed - missing output files")
        return

    # Compare
    comparison = compare_key_columns(r_df, py_df)

    # Save comparison
    output_path = base_dir / "Outputs_python" / "validation_comparison.csv"
    comparison.to_csv(output_path, index=False)
    print(f"\nFull comparison saved to: {output_path}")


if __name__ == "__main__":
    main()
