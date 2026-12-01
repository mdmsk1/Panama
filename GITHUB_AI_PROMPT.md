# GitHub Copilot / GitHub AI task: complete Panama One Health analysis

Paste this entire task into GitHub Copilot Chat/Agent while the Panama research repository is open. Ask it to work in the repository, inspect all files first, and implement the workflow below. Do not treat this document as evidence of results.

## Project objective

Build a reproducible, beginner-readable, district-level Panama One Health analysis examining associations among environmental conditions, protected-area coverage, infrastructure, socioeconomic conditions, and health outcomes. The intended unit is one administrative district per row for district models. MINSA health-region disease data must remain a separate descriptive analysis unless values, reporting periods, denominators, and geographic keys are validated for a health-region regression. Regional-income and disease regressions remain intentionally excluded until their values/geographies are analysis-ready. The available INEC median monthly household income is district-level and may be used in district-level models after validating its district/province-comarca keys; do not treat it as regional income or aggregate it without a documented method.

## Start by auditing the repository

1. List the repository files and inspect every relevant CSV, XLSX, R script, Python notebook, GeoJSON, shapefile, and GEE export.
2. Identify the canonical data sources and report for each: filename, geography, year/period, unit, key columns, row count, missingness, duplicate keys, and whether values are counts, rates, percentages, distances, or areas.
3. Do not assume that a file is district-level merely because its name contains “district”. Check the actual geography field and row keys.
4. Identify whether the following are present; if not, report them as missing rather than fabricating or silently omitting them:
   - district protected-area coverage based on spatial union/intersection;
   - district forest cover and selected land-cover class percentages;
   - road density or road distance;
   - population density and 2023 population denominator;
   - healthcare-facility access/distance;
   - water and sanitation access;
   - district mortality outcome;
   - disease outcomes with matching geographic level and denominator;
   - socioeconomic controls from INEC Census 2023, including district-level median household income.
   - a separate, validated regional-income measure if a regional-income regression is proposed.
5. Inspect existing scripts before changing them. Preserve provenance, source columns, and existing workflows. Do not overwrite raw data.

## Known source files and important caveats

The project may contain these files (names may differ slightly; search the repository):

- `Panama_One_Health_Regression_Expanded.R`: existing multi-source join and OLS workflow. Review its assumptions before reuse. In particular, it currently averages repeated district rows for continuous variables, which is not appropriate for every data type; it may also collapse duplicate districts and merge same-named districts across provinces/comarcas. Improve these behaviors rather than blindly running it.
- `Panama_Census2023_District_Socioeconomic_Controls.csv`: district socioeconomic/demographic indicators, including median household income in Balboas, schooling, age, Indigenous/Afrodescendant shares, illiteracy, unemployment, and social-security coverage. Confirm district uniqueness and province/comarca context.
- `protected_area_district_regression_max_single_proxy.csv`: a provisional protected-area predictor using the maximum single designation percentage. This is NOT a spatial union and must be labelled a proxy/sensitivity measure, never true total protected-area coverage.
- `protected_area_district_regression_provisional.csv`: provisional summed designation measure. Overlap has not been removed; values can exceed 100%, so do not use as final coverage.
- `protected_areas_source_deduplicated.csv`: source records after exact duplicate removal. Do not sum protected-area records to calculate unique protected land.
- `protected_area_district_name_review.csv` and `protected_area_unassigned_records_for_review.csv`: unresolved district-name and unassigned-record review tables. Do not silently assign unresolved records.
- `panama_infection_cases_2023_SE51_by_health_region.csv`: 2023 dengue and malaria confirmed case counts by MINSA health region, epidemiological weeks 1–51, NOT district data and NOT a final full-year total. Incidence fields are blank because denominators were not verified.
- `panama_malaria_dengue_health_region_2024.csv`: 2024 health-region surveillance data. Inspect each rate's source and reporting period; distinguish official dengue incidence from estimated malaria incidence and preliminary counts.
- `Panama_Minsa_HealthRegion_Crosswalk_Repaired_Working.csv` and accompanying audit/status files: provisional crosswalk work. Status has been explicitly marked NOT FINAL where population allocations or geographic assignments are unverified. Do not calculate final health-region rates from partial denominators.

## Geographic and data-integrity requirements

1. Use a composite district key where needed, such as normalized province/comarca + district. Do not join on district name alone if names repeat or boundaries differ.
2. Preserve original names and create a separate normalized join key. Keep a crosswalk showing every original label, standardized label, province/comarca, matching rule, and confidence/status.
3. Do not convert missing values to zero. Keep `NA` and add an explicit coverage/status field.
4. Detect exact duplicate rows separately from legitimate multiple protected-area designations or multiple facility/road segments.
5. For protected areas, calculate actual unique area only by dissolving/unioning intersecting protected-area polygons and intersecting that union with each district polygon in a consistent CRS. Compute `100 * union_area_within_district / district_land_area`. Check geometry validity, CRS, slivers, and boundary alignment. If source geometries are unavailable, stop short of claiming true coverage and use the max-single-designation variable only as a clearly labelled sensitivity proxy.
6. Validate all percentages to [0,100]. Flag out-of-range values; do not silently clamp or rescale.
7. Validate that population totals reconcile to the relevant INEC totals. Do not use provisional regional denominators as final.
8. Keep 2023 census predictors, 2023 disease counts, and other years clearly labelled. Do not imply temporal alignment where it does not exist.
9. Create a data dictionary and a data-coverage report showing the number and percentage of districts with nonmissing values for every variable.

## Statistical analysis to implement

### A. Descriptive and exploratory analysis

- District count, unique key count, duplicate count, and missingness by variable.
- Mean, SD, median, IQR, min, max for continuous variables.
- Histograms/density plots and district maps where geometries are available.
- Pearson and Spearman correlation matrices with pairwise sample sizes and p-values. Avoid interpreting correlations as causal.
- Scatterplots for each predictor-outcome pair with fitted trend lines and labels for influential districts.

### B. Individual predictor models

For every valid district-level outcome, fit one-predictor-at-a-time models for each available, pre-specified predictor. Report n, estimate, standard error, 95% CI, p-value, R-squared, adjusted R-squared, and model diagnostics. Correct for multiple testing across the family of exploratory predictor tests (Benjamini–Hochberg FDR); show raw and adjusted p-values.

### C. Multiple / hierarchical regression

Do not include every candidate predictor if the number of complete districts is too small. Use a theory-driven small set and document why variables were selected. Avoid simultaneously including road density and road distance; choose agriculture OR built-up share in a first model; do not include every compositional land-cover percentage with an intercept. Check correlations and VIF before interpretation.

Fit staged models when sample size supports them:
- Model 1: demographic baseline (e.g., population density and age structure, as appropriate).
- Model 2: add socioeconomic controls (income, schooling/illiteracy, unemployment, water/sanitation where available).
- Model 3: add environmental predictors (protected-area coverage proxy/union, forest, selected land-use variable).
- Model 4: add infrastructure/access predictors (healthcare distance and one road measure).

Compare nested models using partial F-tests where models are nested and fitted to the same observations. Report AIC, adjusted R², residual standard error, n, and change in adjusted R². Use identical complete-case samples for nested comparisons; also report how much data complete-case filtering removes.

### D. OLS assumptions and sensitivity

- Residual-vs-fitted and scale-location plots.
- Normal Q-Q plot (interpret cautiously with small n).
- Breusch–Pagan test for heteroscedasticity.
- VIF (investigate >5; serious concern >10).
- Cook's distance, leverage, studentized residuals; do not delete observations automatically.
- Heteroscedasticity-robust HC3 standard errors as a sensitivity analysis.
- Consider log1p transformations for strongly right-skewed predictors only when substantively defensible; document interpretation.
- Report influential-district sensitivity models with and without flagged observations, without concealing the primary model.

### E. Disease models — keep separate from district OLS unless geography is reconciled

**Current exclusion rule:** Do not fit regional-income or disease regressions merely because related columns exist. Regional-income regression remains excluded until a regional income variable with a verified geographic unit, source, period, and aggregation method is available. The INEC median monthly household income currently identified is district-level; it can be considered in district-level models after key validation, but must not be represented as regional income. Disease regression remains excluded until disease values, reporting periods, geographic units, and matching population denominators are validated. Until then, provide descriptive summaries only and state the reason for exclusion.


- Current 2023 and 2024 surveillance files are MINSA health-region level. First create a separate health-region descriptive table and plots.
- Do not join 15 health-region rows to approximately 80 district rows by fuzzy matching.
- Only calculate incidence after the population denominator for each health region and same period is verified and crosswalk allocations reconcile to INEC totals.
- If valid count outcomes and denominators become available, use Poisson regression with `offset(log(population))`; assess overdispersion and use negative-binomial regression when appropriate. Report incidence rate ratios and 95% CIs.
- Analyze dengue and malaria separately; do not combine them into a generic zoonotic outcome. Neither should automatically be labelled zoonotic.

### F. Spatial analysis

If district polygons and a valid district model exist:
- Create contiguity-based spatial weights (Queen or rook; document choice and islands).
- Test Moran's I on OLS residuals.
- If spatial autocorrelation is detected and sample size/data support it, fit a spatial error or spatial lag model as a sensitivity analysis. Explain model choice and do not overclaim with a small number of districts.
- If spatial packages/geometries are unavailable, document this as a limitation rather than fabricating spatial results.

## Outputs to create

Create a clean, reproducible folder such as `analysis_outputs/` containing:

1. `DATA_INVENTORY.csv`
2. `DATA_COVERAGE_BY_VARIABLE.csv`
3. `DISTRICT_KEY_CROSSWALK.csv`
4. `DISTRICT_ANALYSIS_DATA.csv` (one row per verified district key; never include health-region outcomes as if district-level)
5. `DESCRIPTIVE_STATISTICS.csv`
6. `CORRELATIONS_PEARSON.csv` and `CORRELATIONS_SPEARMAN.csv`
7. `INDIVIDUAL_MODEL_COEFFICIENTS.csv`
8. `INDIVIDUAL_MODEL_FIT.csv`
9. `MULTIPLE_MODEL_COEFFICIENTS.csv`
10. `MULTIPLE_MODEL_FIT.csv`
11. `NESTED_MODEL_COMPARISONS.csv`
12. `VIF_DIAGNOSTICS.csv`
13. `OLS_DIAGNOSTICS/` plots and test outputs
14. `HEALTH_REGION_DISEASE_DESCRIPTIVES.csv` and figures for 2023/2024, with period/geography labels
15. `SPATIAL_DIAGNOSTICS.csv` and Moran's I output only if spatial inputs are valid
16. `RESULTS_DRAFT.md` containing a cautious, publication-style preliminary Results section based only on generated outputs
17. `METHODS_AND_LIMITATIONS.md` documenting sources, years, geographic levels, exclusions, missingness, transformations, and model assumptions
18. A single `run_all.R` or `run_all.py` entry point and clear README instructions.

## Coding standards

- Make the workflow reproducible from a clean clone.
- Use relative paths; never hard-code the developer's local machine paths.
- Do not require interactive folder selection in GitHub Actions.
- Set and document random seeds for any resampling.
- Check package dependencies and print clear install instructions.
- Include assertions for unique keys, row counts, allowed ranges, and denominator reconciliation.
- Never overwrite raw files. Write derived outputs to `analysis_outputs/`.
- Add a GitHub Actions workflow that runs data validation and tests on push/PR if feasible. Do not commit sensitive data.
- Add unit tests for district key normalization, join cardinality, percent calculations, and population reconciliation.
- Make scripts beginner-friendly with comments explaining what each step does.

## Final response expected from GitHub AI

When finished, summarize:
1. Which analyses actually ran and which were blocked by missing/invalid inputs.
2. The exact number of districts/regions used in each model and why.
3. The strongest results with coefficients, 95% CIs, p-values/FDR-adjusted p-values, adjusted R², AIC, and diagnostics.
4. Any unresolved crosswalk, overlap, missingness, or temporal-alignment issues.
5. Exact files changed/created and commands to reproduce the analysis.

Never invent observations, infer missing rates, silently assign districts, or describe exploratory associations as causal effects.
