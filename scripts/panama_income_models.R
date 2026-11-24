# Panama income models using 2023 Encuesta de Hogares and a district proxy
# Run from repository root: Rscript scripts/panama_income_models.R
#
# Required inputs in exports/:
# 1) Panama_District_Model_Predictors.csv: one row per district, columns:
#    DISTRICT, REGION, POPULATION_DENSITY_PER_KM2,
#    AGRICULTURAL_COVERAGE_PCT, PROTECTED_AREA_COVERAGE_PCT,
#    AETI_AVG_ANNUAL_CHANGE_2024_2025_MM, ROAD_KM_PER_10000_PEOPLE,
#    INFRASTRUCTURE_DENSITY, HEALTH_FACILITIES_PER_10000,
#    DOMINANT_LANDUSE (optional)
#    Protected coverage must be district union coverage, not a sum of overlapping
#    protected-area pieces.
# 2) Panama_Encuesta_Hogares_Income_2023_by_Region.csv: REGION, INCOME_2023
#    using the published 2023 household income estimates, one row per region.
# 3) Panama_District_Income_Proxy_2023.csv: DISTRICT, REGION,
#    INCOME_PROXY_2023. Build this from a documented 2023 census indicator
#    (e.g., a district-level household/living-conditions measure); do not label it
#    measured income. The proxy column is the dependent variable in Model 2.
#
# Model 1: regional 2023 household income explained by regional means of the
# district predictors. Model 2: district-level census proxy explained by
# district predictors, with region fixed effects.

packages <- c("readr", "dplyr", "stringr", "ggplot2", "car", "broom")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) {
  stop("Install required packages: ", paste(missing, collapse = ", "), call. = FALSE)
}
library(readr)
library(dplyr)
library(stringr)
library(ggplot2)

exports <- file.path(getwd(), "exports")
if (!dir.exists(exports)) stop("Run from the repository root; exports/ not found.", call. = FALSE)

required_files <- c(
  "Panama_District_Model_Predictors.csv",
  "Panama_Encuesta_Hogares_Income_2023_by_Region.csv",
  "Panama_District_Income_Proxy_2023.csv"
)
missing_files <- required_files[!file.exists(file.path(exports, required_files))]
if (length(missing_files) > 0) {
  stop(
    "Cannot estimate the two models yet. Add these input file(s) to exports/: ",
    paste(missing_files, collapse = ", "),
    call. = FALSE
  )
}

normalize_name <- function(x) {
  x <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  str_squish(str_to_upper(str_replace_all(x, "[^A-Za-z0-9 ]", " ")))
}

as_numeric_clean <- function(x) {
  readr::parse_number(as.character(x),
    locale = readr::locale(decimal_mark = ".", grouping_mark = ","),
    na = c("", "-", ".."))
}

predictor_file <- read_csv(file.path(exports, required_files[1]), show_col_types = FALSE)
income_region_file <- read_csv(file.path(exports, required_files[2]), show_col_types = FALSE)
proxy_file <- read_csv(file.path(exports, required_files[3]), show_col_types = FALSE)

predictor_names <- c(
  "POPULATION_DENSITY_PER_KM2",
  "AGRICULTURAL_COVERAGE_PCT",
  "PROTECTED_AREA_COVERAGE_PCT",
  "AETI_AVG_ANNUAL_CHANGE_2024_2025_MM",
  "ROAD_KM_PER_10000_PEOPLE",
  "INFRASTRUCTURE_DENSITY",
  "HEALTH_FACILITIES_PER_10000"
)

required_predictors <- c("DISTRICT", "REGION", predictor_names)
missing_predictors <- setdiff(required_predictors, names(predictor_file))
if (length(missing_predictors) > 0) {
  stop("Predictor CSV is missing columns: ", paste(missing_predictors, collapse = ", "), call. = FALSE)
}
if (!"DOMINANT_LANDUSE" %in% names(predictor_file)) {
  message("DOMINANT_LANDUSE not found; it will be omitted from both models.")
}
if (!all(c("REGION", "INCOME_2023") %in% names(income_region_file))) {
  stop("Regional income CSV must contain REGION and INCOME_2023.", call. = FALSE)
}
if (!all(c("DISTRICT", "REGION", "INCOME_PROXY_2023") %in% names(proxy_file))) {
  stop("District proxy CSV must contain DISTRICT, REGION, and INCOME_PROXY_2023.", call. = FALSE)
}

predictor_vars <- predictor_names
if ("DOMINANT_LANDUSE" %in% names(predictor_file)) {
  predictor_vars <- c(predictor_vars, "DOMINANT_LANDUSE")
}

predictors <- predictor_file %>%
  mutate(
    DISTRICT_KEY = normalize_name(DISTRICT),
    REGION_KEY = normalize_name(REGION)
  ) %>%
  mutate(across(all_of(predictor_names), as_numeric_clean)) %>%
  mutate(across(all_of(intersect("DOMINANT_LANDUSE", names(.))), as.character)) %>%
  distinct(DISTRICT_KEY, .keep_all = TRUE)

# Model 1: collapse district-level predictors to regions to match the spatial
# resolution of the official household income estimates. Numeric predictors
# are averaged; dominant land use is the most common district category.
region_predictors <- predictors %>%
  group_by(REGION_KEY) %>%
  summarise(
    across(all_of(predictor_names), ~ mean(.x, na.rm = TRUE)),
    across(any_of("DOMINANT_LANDUSE"), ~ names(sort(table(.x), decreasing = TRUE))[1]),
    DISTRICTS_IN_REGION = n_distinct(DISTRICT_KEY),
    .groups = "drop"
  ) %>%
  mutate(across(all_of(predictor_names), ~ ifelse(is.nan(.x), NA_real_, .x)))

regional_income <- income_region_file %>%
  transmute(
    REGION_KEY = normalize_name(REGION),
    INCOME_2023 = as_numeric_clean(INCOME_2023)
  ) %>%
  distinct(REGION_KEY, .keep_all = TRUE)

model1_data <- inner_join(region_predictors, regional_income, by = "REGION_KEY") %>%
  filter(is.finite(INCOME_2023))

model1_vars <- predictor_names
if ("DOMINANT_LANDUSE" %in% predictor_vars) model1_vars <- c(model1_vars, "DOMINANT_LANDUSE")
model1_data <- model1_data %>%
  filter(if_all(all_of(predictor_names), ~ is.finite(.x))) %>%
  filter(if_all(any_of("DOMINANT_LANDUSE"), ~ !is.na(.x))) %>%
  mutate(across(any_of("DOMINANT_LANDUSE"), factor))

# With few regions, a large predictor set is not statistically estimable.
model1_numeric_terms <- predictor_names
if (nrow(model1_data) <= length(model1_numeric_terms) + 2) {
  stop(
    "Too few regional observations for Model 1: ", nrow(model1_data),
    " complete regions for ", length(model1_numeric_terms),
    " numeric predictors. Reduce predictors or obtain finer compatible income data.",
    call. = FALSE
  )
}
model1_terms <- model1_numeric_terms
if ("DOMINANT_LANDUSE" %in% names(model1_data)) model1_terms <- c(model1_terms, "DOMINANT_LANDUSE")
model1_formula <- reformulate(model1_terms, response = "INCOME_2023")
model1 <- lm(model1_formula, data = model1_data)

cat("\nMODEL 1: 2023 household income by region\n")
cat("Complete regions:", nrow(model1_data), "\n")
print(summary(model1))
cat("Type II ANOVA:\n")
print(car::Anova(model1, type = 2))

# Model 2: district-level census proxy, with region fixed effects. The proxy is
# explicitly not measured income; its exact definition/source should be recorded
# in the input CSV or accompanying analysis notes.
district_proxy <- proxy_file %>%
  transmute(
    DISTRICT_KEY = normalize_name(DISTRICT),
    REGION_KEY = normalize_name(REGION),
    INCOME_PROXY_2023 = as_numeric_clean(INCOME_PROXY_2023)
  ) %>%
  distinct(DISTRICT_KEY, .keep_all = TRUE)

model2_data <- inner_join(predictors, district_proxy,
                          by = c("DISTRICT_KEY", "REGION_KEY")) %>%
  filter(is.finite(INCOME_PROXY_2023)) %>%
  filter(if_all(all_of(predictor_names), ~ is.finite(.x))) %>%
  mutate(REGION = factor(REGION_KEY)) %>%
  mutate(across(any_of("DOMINANT_LANDUSE"), factor))

model2_terms <- c(predictor_names, "REGION")
if ("DOMINANT_LANDUSE" %in% names(model2_data)) model2_terms <- c(model2_terms, "DOMINANT_LANDUSE")
model2_formula <- reformulate(model2_terms, response = "INCOME_PROXY_2023")
if (nrow(model2_data) <= length(model2_terms) + 2) {
  stop("Too few complete districts for Model 2 after joining the proxy and predictors.", call. = FALSE)
}
model2 <- lm(model2_formula, data = model2_data)

cat("\nMODEL 2: district-level census income proxy, adjusted for region\n")
cat("Complete districts:", nrow(model2_data), "\n")
print(summary(model2))
cat("Type II ANOVA:\n")
print(car::Anova(model2, type = 2))

# Export model data, coefficients, ANOVA tables, and diagnostics.
model1_data <- model1_data %>% mutate(FITTED_INCOME_2023 = fitted(model1))
model2_data <- model2_data %>% mutate(FITTED_INCOME_PROXY_2023 = fitted(model2))
write_csv(model1_data, file.path(exports, "Panama_Income_Regional_Model_Data.csv"))
write_csv(model2_data, file.path(exports, "Panama_Income_Proxy_District_Model_Data.csv"))
write_csv(broom::tidy(model1, conf.int = TRUE), file.path(exports, "Panama_Income_Regional_Coefficients.csv"))
write_csv(broom::tidy(car::Anova(model1, type = 2)), file.path(exports, "Panama_Income_Regional_Type_II_ANOVA.csv"))
write_csv(broom::tidy(model2, conf.int = TRUE), file.path(exports, "Panama_Income_Proxy_District_Coefficients.csv"))
write_csv(broom::tidy(car::Anova(model2, type = 2)), file.path(exports, "Panama_Income_Proxy_District_Type_II_ANOVA.csv"))

cat("\nBoth models completed. Outputs saved in exports/.\n")
