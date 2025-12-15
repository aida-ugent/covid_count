# Investigation: R vs Python vs Paper Discrepancies

**Date**: 2025-12-15
**Goal**: Fix R implementation to match paper results, then verify Python implementation

---

## Summary of Discrepancies

| Metric | Paper (Meslé 2024) | R Implementation | Python Implementation |
|--------|-------------------|------------------|----------------------|
| **Observed Deaths** | 1,064,165 | 823,081 (-23%) | 958,045 (-10%) |
| **Lives Saved** | 1,560,661 | 1,301,562 (-17%) | 1,037,760 (-33%) |
| **% Reduction** | 59% | 61.3% | 52.0% |

---

## Investigation Plan

### Phase 1: Fix R Implementation ✓ (Current)
1. [ ] Identify why Germany, Israel, Moldova, Ukraine are missing
2. [ ] Check data availability in raw TESSy files
3. [ ] Trace R preprocessing pipeline for these countries
4. [ ] Fix R code to include missing countries
5. [ ] Re-run R analysis and verify against paper

### Phase 2: Fix Python Implementation (After R is fixed)
1. [ ] Identify source of negative values (Portugal, Sweden)
2. [ ] Compare Python calculation logic to R
3. [ ] Fix bugs in Python implementation
4. [ ] Verify Python matches R

### Phase 3: Final Verification
1. [ ] Compare both implementations to paper
2. [ ] Document any remaining differences
3. [ ] Identify if paper used additional data/corrections

---

## Detailed Investigation Log

### Step 1: Check which countries have data in intermediate files ✓

**Task**: Check if Germany, Israel, Moldova, Ukraine have data in the intermediate files

**Status**: COMPLETED

**Findings**:
- ✓ All 4 countries ARE present in R intermediate file (`Expected_cases_finer_older_2023-W12.csv`)
- ✓ They have vaccination data (e.g., Germany has 22M first doses)
- ✗ **BUT: All DeathsObserved values are ZERO** for these countries
- ✗ **AND: All TotalAverted values are ZERO** for these countries

**Root Cause**: The R preprocessing pipeline failed to load mortality data for these 4 countries, even though it successfully loaded vaccination data.

---

### Step 2: Compare with Python intermediate data ✓

**Task**: Check if Python has mortality data for these countries

**Status**: COMPLETED

**Findings**:
- ✓ Python HAS mortality data for all 4 countries:
  - Germany: 123,551 total deaths
  - Israel: 5,200 total deaths
  - Ukraine: 67,780 total deaths
  - Moldova: 5,002 total deaths

**Conclusion**: The problem is in the R preprocessing, not the raw data.

---

### Step 3: Find where R code filters out mortality data ✓

**Task**: Trace R preprocessing to find where mortality data gets lost

**Status**: COMPLETED - **ROOT CAUSE FOUND!**

**Location**: `R/02A_Clean_mortality_data.R:151`

**Problematic Code**:
```r
filter(!(CountryName == "Israel" & str_detect(year_week, "^2022") |
         CountryName == "Israel" & str_detect(year_week, "^2023")))
```

**Issue**: This line REMOVES all Israel data from 2022-2023, which is most of the study period!

**Additional Filters Found** (Lines 149-150):
```r
filter(!(CountryName %in% c("Germany", "Republic of Moldova") &
         age_group %in% c("Age25-49", "Age50-59", "Age60-69", "Age70-79", "Age80+"))) %>%
filter(!(CountryName == "Ukraine" & age_group %in% c("Age25-49", "Age50-59"))) %>%
```

**Problems**:
1. **Germany & Moldova**: Filters out ALL fine age groups but these countries only have "Age 60+" data - this is CORRECT behavior (they shouldn't have fine ages)
2. **Ukraine**: Filters out Age 25-49 and 50-59, keeping only Age 60+ - this is also CORRECT
3. **Israel**: Filters out ALL 2022-2023 data - this is WRONG!

**Real Issue**: The filter logic is overly aggressive. It's filtering out data that SHOULD be kept.

---

### Step 4: Analyze the filter logic issue

**The Paper's Note** (Table 4): Some countries only reported Age 60+ data:
- Germany: "Age ≥60 years"
- Israel: "Age ≥60 years" (but this contradicts the filter removing 2022-2023)
- Moldova: "Age ≥60 years"
- Ukraine: "Age ≥60 years"

**What's Happening**:
1. The code CORRECTLY prevents these countries from having fine age breakdowns
2. BUT it ALSO incorrectly filters Israel's 2022-2023 data
3. AND somewhere the "Age 60+" aggregated data is getting lost for Germany/Moldova/Ukraine

---

### Step 5: Root Cause Summary & Fix Strategy ✓

**Root Causes Identified**:

1. **Israel** (`R/02A_Clean_mortality_data.R:151`):
   ```r
   filter(!(CountryName == "Israel" & str_detect(year_week, "^2022") |
            CountryName == "Israel" & str_detect(year_week, "^2023")))
   ```
   **Issue**: Removes ALL Israel data from 2022-2023
   **Fix**: Remove this line entirely - the data should be kept

2. **Germany, Moldova, Ukraine** (`R/02A_Clean_mortality_data.R:149-150`):
   ```r
   filter(!(CountryName %in% c("Germany", "Republic of Moldova") &
            age_group %in% c("Age25-49", "Age50-59", "Age60-69", "Age70-79", "Age80+"))) %>%
   filter(!(CountryName == "Ukraine" & age_group %in% c("Age25-49", "Age50-59"))) %>%
   ```
   **Issue**: This correctly filters out fine age groups these countries don't have,
   BUT it doesn't explicitly preserve "Age60+" which they DO have.

   **The problem**: The filter uses `age_group %in% c(...)` which includes the intermediate
   age categories but the actual column value is likely "Age60+" not "Age 60+", causing
   a mismatch.

**Fix Strategy**:
1. Remove line 151 (Israel 2022-2023 filter)
2. Modify lines 149-150 to ONLY filter the age groups these countries don't have
3. Test the fix by re-running the R preprocessing

---

### Step 6: Verify Data Exists in Raw TESSy File ✓

**Status**: COMPLETED

**Findings**:
✅ The raw TESSy file (`Data/Weekly/tessy_aggregated_all_weeks_incl_new_age_sex_2023-W19.csv`) DOES have mortality data for all 4 countries:
- Germany: 173,248 total deaths
- Israel: 8,244 total deaths
- Ukraine: 106,329 total deaths
- Moldova: 7,913 total deaths

**Conclusion**: The data exists but is being filtered out incorrectly in the R preprocessing!

---

### Step 7: Final Root Cause Analysis ✓

**The Complete Picture**:

1. Raw TESSy data contains mortality for all 4 countries ✓
2. Python preprocessing correctly preserves this data ✓
3. R preprocessing incorrectly filters it out ✗

**The Bug in R** (`R/02A_Clean_mortality_data.R:149-151`):

Line 149-150 tries to filter out fine age groups that Germany/Moldova/Ukraine don't have:
```r
filter(!(CountryName %in% c("Germany", "Republic of Moldova") &
         age_group %in% c("Age25-49", "Age50-59", "Age60-69", "Age70-79", "Age80+")))
```

BUT this filter is applied AFTER the age aggregation (line 140-141) which already converted fine ages to "Age60+". So it's trying to filter values that no longer exist, and accidentally filters EVERYTHING.

Line 151 explicitly removes Israel 2022-2023 data:
```r
filter(!(CountryName == "Israel" & str_detect(year_week, "^2022") |
         CountryName == "Israel" & str_detect(year_week, "^2023")))
```

This removes most of Israel's data in the study period!

---

### Step 8: Implement Fix ✓

**Status**: COMPLETED

**Fix Applied** to `R/02A_Clean_mortality_data.R`:

**Removed lines 149-151**:
```r
# DELETED:
filter(!(CountryName %in% c("Germany", "Republic of Moldova") &
         age_group %in% c("Age25-49", "Age50-59", "Age60-69", "Age70-79", "Age80+"))) %>%
filter(!(CountryName == "Ukraine" & age_group %in% c("Age25-49", "Age50-59"))) %>%
filter(!(CountryName == "Israel" & str_detect(year_week, "^2022") |
         CountryName == "Israel" & str_detect(year_week, "^2023"))) %>%
```

**Added comment** explaining why these filters were removed.

**Rationale**:
- These filters were trying to exclude age groups that had already been aggregated
- They were inadvertently filtering out ALL data for Germany, Moldova, and Ukraine
- They were explicitly removing Israel's 2022-2023 data (most of the study period)
- The Python implementation doesn't have these filters and correctly preserves the data

---

### Step 9: Test the Fix

**Next Steps**:
1. Re-run the R preprocessing pipeline
2. Check if Germany, Moldova, Ukraine, Israel now have mortality data
3. Verify the totals match the paper (1,560,661 lives saved)
4. Document any remaining discrepancies

**To re-run**: Execute `Rscript main.R` from the code directory

---

## Summary

**Issue**: R implementation was missing 259,099 lives saved (17% underestimate) compared to the paper

**Root Cause**: Buggy filter statements in `R/02A_Clean_mortality_data.R` lines 149-151 were removing mortality data for Germany, Israel, Moldova, and Ukraine

**Fix**: Removed the problematic filter statements

**Expected Outcome**: R results should now closely match the paper's 1,560,661 lives saved

**Status**: ✅ Fix implemented, ⏳ Testing in progress

---

### Step 10: Re-running R Analysis (First attempt - FAILED)

**Command**: `Rscript main.R`

**Started**: 2025-12-15

**Status**: COMPLETED - but results unchanged

**Problem**: Fixed wrong file! Only fixed `R/02A_Clean_mortality_data.R` but the script uses `R/02B_Clean_mortality_data_fine_ages.R` because `age.group = "Include finer older"`

---

### Step 11: Fix the Correct File - 02B ✓

**Status**: COMPLETED

**File**: `R/02B_Clean_mortality_data_fine_ages.R`

**Fix Applied**: Removed lines 149-152 (buggy filters):

```r
# DELETED:
filter(!(CountryName %in% c("Germany", "Republic of Moldova", "Ukraine") &
           age_group %in% c("Age25-49", "Age50-59", "Age60-69", "Age70-79", "Age80+"))) %>%
filter(!(CountryName == "Israel" & age_group %in% c("Age60-69", "Age70-79", "Age80+"))) %>%
filter(!(CountryName == "Israel" & str_detect(year_week, "^2022") |
         CountryName == "Israel" & str_detect(year_week, "^2023"))) %>%
```

**Added**: Explanatory comment about why filters were removed

---

### Step 12: Re-running R Analysis (Second attempt - INCOMPLETE)

**Command**: `Rscript main.R > r_rerun2.log 2>&1 &`

**Started**: 2025-12-15

**Status**: STOPPED - discovered the fix was incomplete

**Problem**: Simply removing the buggy filters was not enough. Need to AGGREGATE the data properly.

---

### Step 13: Understanding the Correct Logic ✓

**Critical insight from paper**:
> "The ≥60 years group includes all countries reporting data for the 70–79 years and ≥80 years age groups, but also those countries reporting only ≥60 years data (Germany, Israel, Moldova, Ukraine, and the UK [Scotland])."

**What this means**:
- Germany, Moldova, Ukraine, Israel, Scotland only report **aggregated "Age 60+"** data
- They do NOT have fine age breakdowns (60-69, 70-79, 80+)
- They also do NOT have younger age groups (25-49, 50-59) according to template logic

**What the raw data shows**:
- Germany/Moldova/Ukraine DO have fine age data in TESSy (60-64, 65-69, 70-74, 75-79, 80+)
- The code should AGGREGATE these into "Age 60+" for these countries
- Israel/Scotland use separate data files that already come pre-aggregated as "Age 60+"

**The buggy filters were trying to**:
- Remove fine age groups for Germany/Moldova/Ukraine/Israel
- But they did this BEFORE creating the "Age 60+" aggregation
- Result: All data deleted instead of aggregated

---

### Step 14: Implement Proper Aggregation Logic ✓

**Status**: COMPLETED

**File**: `R/02B_Clean_mortality_data_fine_ages.R`

**Fix Applied** (lines 148-162):
```r
deaths_age <- deaths_age %>%
  # For Germany, Moldova, Ukraine: aggregate all ≥60 age groups into "Age 60+"
  # These countries only reported aggregated ≥60 data according to the paper
  mutate(age_group = ifelse(CountryName %in% c("Germany", "Republic of Moldova", "Ukraine") &
                             age_group %in% c("Age60-69", "Age70-79", "Age80+"), "Age60+", age_group)) %>%
  group_by(CountryName, Period, year_week, age_group) %>%
  summarise(DeathsObserved = sum_keep_na(DeathsObserved), .groups = "drop") %>%
  mutate(TargetGroup = ifelse(age_group == "Age25-49", "Age 25-49",
                              ifelse(age_group == "Age50-59", "Age 50-59",
                                     ifelse(age_group == "Age60-69", "Age 60-69",
                                            ifelse(age_group == "Age70-79", "Age 70-79",
                                                   ifelse(age_group == "Age80+", "Age 80+",
                                                          ifelse(age_group == "Age60+", "Age 60+", age_group))))))) %>%
  rename(ReportCountry = CountryName) %>%
  select(ReportCountry, Period, year_week, TargetGroup, DeathsObserved)
```

**What this does**:
1. For Germany/Moldova/Ukraine: converts "Age60-69", "Age70-79", "Age80+" → "Age60+"
2. Aggregates (sums) deaths across the newly created "Age60+" group
3. Maps to TargetGroup format including the new "Age 60+" category
4. Israel and Scotland are handled separately via their custom data files

---

### Step 15: Re-running R Analysis (Third attempt - In Progress)

**Command**: `Rscript main.R > r_rerun3.log 2>&1 &`

**Started**: 2025-12-15

**Status**: Running in background...

Monitor progress: `tail -f r_rerun3.log`

**Expected Outcome**:
- Germany, Moldova, Ukraine: should have "Age 60+" group with mortality data aggregated from fine age groups
- Total lives saved should be ~1,560,661 (matching paper)
