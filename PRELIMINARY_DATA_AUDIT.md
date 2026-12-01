# Panama One Health — preliminary data audit

## What is currently available in the inspected project files

- INEC 2023 district socioeconomic controls: 82 rows, 21 columns. Includes median monthly household income in Balboas, age structure, education, unemployment, Indigenous/Afrodescendant population shares, and social-security coverage. District-level income is available as a candidate variable, subject to district-key and coverage validation; it is not evidence of a separate, analysis-ready regional-income dataset.
- Protected-area repair package: source records, name-review table, unassigned records, provisional summed percentages, and a maximum-single-designation proxy table. The max-single measure is explicitly not a spatial union.
- MINSA 2023 dengue/malaria: 15 health-region rows, epidemiological weeks 1–51. Counts only; incidence fields blank due to unverified denominators.
- MINSA 2024 dengue/malaria: 15 health-region rows. Includes preliminary case counts and rates with different source/reporting-period status; inspect metadata before combining.
- Existing `Panama_One_Health_Regression_Expanded.R` script.

## Regional income and disease regression status

Regional income and disease regressions remain intentionally excluded until their values and geographic units are analysis-ready. The available INEC median monthly household income measure is district-level; it may be used in district-level analyses after its district/province-comarca keys, uniqueness, units, and missingness are validated. Do not relabel or aggregate it as regional income without a documented, defensible aggregation method and matching regional geography. The available MINSA disease outcomes are health-region-level, and the provisional crosswalk/population allocations are not sufficient to create validated district outcomes or final regional incidence rates.

## Important blockers before district-level health regression

1. Disease data currently available are health-region-level, not district-level.
2. The 2023 crosswalk audit says it is NOT FINAL and regional population denominators must not yet be calculated from partial allocations.
3. The available protected-area district variable is a maximum-single-designation proxy, not union coverage. Summed designation coverage can double-count overlapping protected areas.
4. In the inspected file set, I did not locate a single validated district-level merged dataset containing the full environmental, infrastructure, population, water/sanitation, and health outcomes needed for the complete model. GitHub AI should inventory the repository and identify missing inputs before fitting.
5. Year alignment must be explicit: 2023 census controls, 2023 epidemiological weeks 1–51, and 2024 preliminary/official measures are not interchangeable.

## Analyses that can be run now

- Census socioeconomic descriptive statistics and missingness audit.
- Protected-area source and proxy validation/sensitivity summaries.
- Health-region descriptive summaries for 2023 and 2024, keeping reporting periods distinct.
- District-level predictor correlations only after a verified district merge exists.

## Analyses that should not be claimed yet

- Regional-income regression until a regional income measure, geography, and aggregation method are validated. District-level income may still be used as a district-level predictor or outcome where the model design supports it.
- District-level dengue or malaria regression from health-region case counts.
- Health-region disease regression or final incidence-rate modeling until health-region case values, reporting periods, and matching population denominators are validated; partial population allocations are not sufficient.
- True total protected-area coverage from summed designation rows or the max-single proxy.
- A complete district-level One Health multiple regression without verified outcome and predictor inputs.
