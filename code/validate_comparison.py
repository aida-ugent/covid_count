#!/usr/bin/env python3
"""
Validation script: Compare Paper vs R vs Python implementations
"""

import pandas as pd
import numpy as np

# Load data
print("Loading data...")
r_summary = pd.read_csv('Outputs/Summary_results_by_country_age_2023-W12.csv')
py_summary = pd.read_csv('Outputs_python/expected_cases_summary_python_dedup.csv')

# ============================================================================
# 1. OVERALL TOTALS COMPARISON
# ============================================================================

# Calculate overall totals from R
r_total_observed = r_summary['TotalDeathsObserved'].sum()
r_total_lives_saved = r_summary['TotalLivesSaved'].sum()
r_total_expected = r_summary['TotalDeathsExpected'].sum()
r_percent_reduction = (r_total_lives_saved / r_total_expected * 100) if r_total_expected > 0 else 0

# Calculate overall totals from Python
py_total_observed = py_summary['TotalDeathsObserved'].sum()
py_total_lives_saved = py_summary['TotalLivesSaved'].sum()
py_total_expected = py_summary['TotalDeathsExpected'].sum()
py_percent_reduction = (py_total_lives_saved / py_total_expected * 100) if py_total_expected > 0 else 0

# Paper values
paper_total_observed = 1_064_165
paper_total_lives_saved = 1_560_661
paper_percent_reduction = 59.0

print('\n' + '='*90)
print('OVERALL TOTALS COMPARISON')
print('='*90)
print(f"\n{'Metric':<25} {'Paper':>15} {'R Implementation':>20} {'Python Implementation':>25}")
print('-'*90)
print(f"{'Observed Deaths':<25} {paper_total_observed:>15,} {r_total_observed:>20,.0f} {py_total_observed:>25,.0f}")
print(f"{'Lives Saved':<25} {paper_total_lives_saved:>15,} {r_total_lives_saved:>20,.0f} {py_total_lives_saved:>25,.0f}")
print(f"{'% Reduction':<25} {paper_percent_reduction:>14.1f}% {r_percent_reduction:>19.1f}% {py_percent_reduction:>24.1f}%")
print()
print(f"{'Difference from Paper:':}")
print(f"  R vs Paper:          {(r_total_lives_saved - paper_total_lives_saved):>15,.0f}  ({(r_total_lives_saved - paper_total_lives_saved)/paper_total_lives_saved*100:>6.1f}%)")
print(f"  Python vs Paper:     {(py_total_lives_saved - paper_total_lives_saved):>15,.0f}  ({(py_total_lives_saved - paper_total_lives_saved)/paper_total_lives_saved*100:>6.1f}%)")
print()

# ============================================================================
# 2. LIVES SAVED BY DOSE
# ============================================================================

# R lives saved by dose
r_dose1 = r_summary['LivesSavedDose1'].sum()
r_dose2 = r_summary['LivesSavedDose2'].sum()
r_dose3 = r_summary['LivesSavedDose3'].sum()
r_dose4 = r_summary['LivesSavedDose4'].sum()
r_dose5 = r_summary['LivesSavedDose5'].sum()

# Python lives saved by dose
py_dose1 = py_summary['LivesSavedDose1'].sum()
py_dose2 = py_summary['LivesSavedDose2'].sum()
py_dose3 = py_summary['LivesSavedDose3'].sum()
py_dose4 = py_summary['LivesSavedDose4'].sum()
py_dose5 = py_summary['LivesSavedDose5'].sum()

# Paper values
paper_dose1 = 469_842
paper_dose2 = 623_040
paper_dose3 = 453_614
paper_dose4 = 14_165

print('='*90)
print('LIVES SAVED BY DOSE')
print('='*90)
print(f"\n{'Dose':<15} {'Paper':>15} {'R Implementation':>20} {'Python Implementation':>25} {'R vs Paper':>15}")
print('-'*90)
print(f"{'Dose 1':<15} {paper_dose1:>15,} {r_dose1:>20,.0f} {py_dose1:>25,.0f} {(r_dose1-paper_dose1)/paper_dose1*100:>14.1f}%")
print(f"{'Dose 2':<15} {paper_dose2:>15,} {r_dose2:>20,.0f} {py_dose2:>25,.0f} {(r_dose2-paper_dose2)/paper_dose2*100:>14.1f}%")
print(f"{'Dose 3':<15} {paper_dose3:>15,} {r_dose3:>20,.0f} {py_dose3:>25,.0f} {(r_dose3-paper_dose3)/paper_dose3*100:>14.1f}%")
print(f"{'Dose 4':<15} {paper_dose4:>15,} {r_dose4:>20,.0f} {py_dose4:>25,.0f} {(r_dose4-paper_dose4)/paper_dose4*100:>14.1f}%")
print(f"{'Dose 5':<15} {'N/A':>15} {r_dose5:>20,.0f} {py_dose5:>25,.0f}")
print('-'*90)
print(f"{'TOTAL':<15} {paper_total_lives_saved:>15,} {r_total_lives_saved:>20,.0f} {py_total_lives_saved:>25,.0f} {(r_total_lives_saved-paper_total_lives_saved)/paper_total_lives_saved*100:>14.1f}%")
print()

# ============================================================================
# 3. PREVIOUSLY MISSING COUNTRIES: Germany, Israel, Moldova, Ukraine
# ============================================================================

problem_countries = ['Germany', 'Israel', 'Republic of Moldova', 'Ukraine']

print('='*90)
print('DETAILED CHECK: Previously Missing Countries')
print('='*90)

for country in problem_countries:
    print(f"\n{'-'*60}")
    print(f"{country}")
    print(f"{'-'*60}")

    # R data
    r_data = r_summary[r_summary['ReportCountry'] == country]
    if len(r_data) > 0:
        print(f"\nR Implementation:")
        print(f"  Age groups: {r_data['TargetGroup'].unique().tolist()}")
        print(f"  Total Observed Deaths: {r_data['TotalDeathsObserved'].sum():>10,.0f}")
        print(f"  Total Lives Saved:     {r_data['TotalLivesSaved'].sum():>10,.0f}")
        if len(r_data) <= 5:  # Show details if not too many rows
            print(f"\n  By age group:")
            for _, row in r_data.iterrows():
                print(f"    {row['TargetGroup']:<15}: {row['TotalDeathsObserved']:>8,.0f} observed, {row['TotalLivesSaved']:>10,.0f} saved")
    else:
        print(f"\n⚠️  R Implementation: NO DATA FOUND")

    # Python data
    py_data = py_summary[py_summary['ReportCountry'] == country]
    if len(py_data) > 0:
        print(f"\nPython Implementation:")
        print(f"  Age groups: {py_data['TargetGroup'].unique().tolist()}")
        print(f"  Total Observed Deaths: {py_data['TotalDeathsObserved'].sum():>10,.0f}")
        print(f"  Total Lives Saved:     {py_data['TotalLivesSaved'].sum():>10,.0f}")
        if len(py_data) <= 5:
            print(f"\n  By age group:")
            for _, row in py_data.iterrows():
                print(f"    {row['TargetGroup']:<15}: {row['TotalDeathsObserved']:>8,.0f} observed, {row['TotalLivesSaved']:>10,.0f} saved")
    else:
        print(f"\n⚠️  Python Implementation: NO DATA FOUND")

print()

# ============================================================================
# 4. TOP 10 COUNTRIES
# ============================================================================

# Aggregate R results by country
r_by_country = r_summary.groupby('ReportCountry').agg({
    'TotalDeathsObserved': 'sum',
    'TotalLivesSaved': 'sum',
    'TotalDeathsExpected': 'sum'
}).reset_index()

# Aggregate Python results by country
py_by_country = py_summary.groupby('ReportCountry').agg({
    'TotalDeathsObserved': 'sum',
    'TotalLivesSaved': 'sum',
    'TotalDeathsExpected': 'sum'
}).reset_index()

# Merge
country_comparison = r_by_country.merge(
    py_by_country,
    left_on='ReportCountry',
    right_on='ReportCountry',
    how='outer'
)

# Sort and show top 10
top10 = country_comparison.sort_values('TotalLivesSaved', ascending=False).head(10)

print('='*100)
print('TOP 10 COUNTRIES BY LIVES SAVED (R Implementation)')
print('='*100)
print(f"\n{'Country':<30} {'R Observed':>15} {'R Lives Saved':>18} {'Py Observed':>15} {'Py Lives Saved':>18}")
print('-'*100)
for _, row in top10.iterrows():
    py_obs = row['TotalDeathsObserved_y'] if 'TotalDeathsObserved_y' in row else row.get('TotalDeathsObserved', 0)
    py_saved = row['TotalLivesSaved_y'] if 'TotalLivesSaved_y' in row else row.get('TotalLivesSaved', 0)
    r_obs = row['TotalDeathsObserved_x'] if 'TotalDeathsObserved_x' in row else row['TotalDeathsObserved']
    r_saved = row['TotalLivesSaved_x'] if 'TotalLivesSaved_x' in row else row['TotalLivesSaved']
    print(f"{row['ReportCountry']:<30} {r_obs:>15,.0f} {r_saved:>18,.0f} {py_obs:>15,.0f} {py_saved:>18,.0f}")
print()

# ============================================================================
# 5. CHECK FOR NEGATIVE VALUES
# ============================================================================

negative_py = py_summary[py_summary['TotalLivesSaved'] < 0]

if len(negative_py) > 0:
    print('='*90)
    print('⚠️  WARNING: Python Implementation has NEGATIVE Lives Saved values')
    print('='*90)
    print(f"\nNumber of entries with negative lives saved: {len(negative_py)}")
    print(f"Countries affected: {negative_py['ReportCountry'].unique().tolist()}")
    print("\nTop 5 most negative:")
    print(negative_py.nsmallest(5, 'TotalLivesSaved')[['ReportCountry', 'TargetGroup', 'TotalDeathsObserved', 'TotalLivesSaved', 'TotalDeathsExpected']])
else:
    print('\n✅ No negative lives saved values in Python implementation')

print()

# ============================================================================
# 6. SUMMARY
# ============================================================================

print('='*90)
print('SUMMARY')
print('='*90)
print()

# Check if R matches paper
r_match = abs(r_total_lives_saved - paper_total_lives_saved) / paper_total_lives_saved < 0.01  # Within 1%
py_match = abs(py_total_lives_saved - paper_total_lives_saved) / paper_total_lives_saved < 0.01

if r_match:
    print("✅ R implementation matches paper (within 1%)")
else:
    diff_pct = (r_total_lives_saved - paper_total_lives_saved) / paper_total_lives_saved * 100
    print(f"⚠️  R implementation differs from paper by {diff_pct:.1f}%")

if py_match:
    print("✅ Python implementation matches paper (within 1%)")
else:
    diff_pct = (py_total_lives_saved - paper_total_lives_saved) / paper_total_lives_saved * 100
    print(f"⚠️  Python implementation differs from paper by {diff_pct:.1f}%")

print()

# Check Germany specifically (key test case)
germany_r = r_summary[r_summary['ReportCountry'] == 'Germany']['TotalDeathsObserved'].sum()
germany_py = py_summary[py_summary['ReportCountry'] == 'Germany']['TotalDeathsObserved'].sum()
paper_germany = 123_551

if germany_r > 0:
    print(f"✅ Germany has data in R: {germany_r:,.0f} observed deaths (paper: {paper_germany:,})")
else:
    print("❌ Germany has NO data in R")

if germany_py > 0:
    print(f"✅ Germany has data in Python: {germany_py:,.0f} observed deaths")
else:
    print("❌ Germany has NO data in Python")

print()
print('='*90)
