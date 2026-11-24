# Panama regional household-income regression (2023)
# Run from the repository root:
#   Rscript scripts/panama_regional_income_regression.R
#
# Required inputs in exports/:
#   Panama_District_Model_Predictors.csv: one row per DISTRICT + REGION, with
#     PROTECTED_AREA_COVERAGE_PCT calculated from the district-level UNION of
#     protected areas (do not sum overlapping park pieces).
#   panama_regional_household_income_2023.csv (or
#     Panama_Encuesta_Hogares_Income_2023_by_Region.csv): regional monthly
#     household income. The supplied raw CSV columns are `region` and
#     `mean_monthly_household_income_Balboas_2023`.
#
# This deliberately fits a one-predictor exploratory model: the income table
# has only 13 regions, so a large predictor set would be overfit.

packages <- c("readr", "dplyr", "stringr", "broom")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install R packages: ", paste(missing, collapse = ", "), call. = FALSE)
library(readr)
library(dplyr)
library(stringr)
library(broom)

exports <- file.path(getwd(), "exports")
if (!dir.exists(exports)) stop("Run from the repository root; exports/ not found.", call. = FALSE)

normalize_name <- function(x) {
  x <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- str_squish(str_to_upper(str_replace_all(x, "[^A-Za-z0-9 ]", " ")))
  case_when(
    x %in% c("COMARCA KUNA YALA", "KUNA YALA", "GUNA YALA") ~ "GUNA YALA",
    x %in% c("COMARCA EMBERA", "EMBERA") ~ "EMBERA",
    x %in% c("COMARCA NGABE BUGLE", "NGABE BUGLE") ~ "NGABE BUGLE",
    TRUE ~ x
  )
}

parse_num <- function(x) readr::parse_number(as.character(x),
  locale = readr::locale(decimal_mark = ".", grouping_mark = ","),
  na = c("", "-", ".."))

predictor_path <- file.path(exports, "Panama_District_Model_Predictors.csv")
if (!file.exists(predictor_path)) {
  stop("Missing exports/Panama_District_Model_Predictors.csv. Create a one-row-per-district table with DISTRICT, REGION, and PROTECTED_AREA_COVERAGE_PCT.", call. = FALSE)
}
predictors <- read_csv(predictor_path, show_col_types = FALSE)
required_predictor_cols <- c("DISTRICT", "REGION", "PROTECTED_AREA_COVERAGE_PCT")
missing_cols <- setdiff(required_predictor_cols, names(predictors))
if (length(missing_cols)) stop("Predictor CSV is missing: ", paste(missing_cols, collapse = ", "), call. = FALSE)

income_candidates <- c(
  "panama_regional_household_income_2023.csv",
  "Panama_Encuesta_Hogares_Income_2023_by_Region.csv"
)
income_path <- file.path(exports, income_candidates[file.exists(file.path(exports, income_candidates))][1])
if (is.na(income_path) || !length(income_path)) {
  stop("Add the provided regional income CSV to exports/ (panama_regional_household_income_2023.csv), or use Panama_Encuesta_Hogares_Income_2023_by_Region.csv.", call. = FALSE)
}
income_raw <- read_csv(income_path, show_col_types = FALSE)
if (all(c("region", "mean_monthly_household_income_Balboas_2023") %in% names(income_raw))) {
  income <- income_raw %>% transmute(
    REGION = as.character(region),
    INCOME_2023 = parse_num(mean_monthly_household_income_Balboas_2023)
  )
} else if (all(c("REGION", "INCOME_2023") %in% names(income_raw))) {
  income <- income_raw %>% transmute(REGION, INCOME_2023 = parse_num(INCOME_2023))
} else {
  stop("Income CSV needs either region + mean_monthly_household_income_Balboas_2023 or REGION + INCOME_2023 columns.", call. = FALSE)
}

# Average district coverage within each region so it matches the regional
# resolution of the household-income outcome. This is an unweighted district
# mean, not a population-weighted estimate.
region_predictors <- predictors %>%
  mutate(
    REGION_KEY = normalize_name(REGION),
    PROTECTED_AREA_COVERAGE_PCT = parse_num(PROTECTED_AREA_COVERAGE_PCT)
  ) %>%
  group_by(REGION_KEY) %>%
  summarise(
    PROTECTED_AREA_COVERAGE_PCT = mean(PROTECTED_AREA_COVERAGE_PCT, na.rm = TRUE),
    DISTRICTS_IN_REGION = n_distinct(DISTRICT),
    .groups = "drop"
  ) %>%
  mutate(PROTECTED_AREA_COVERAGE_PCT = ifelse(is.nan(PROTECTED_AREA_COVERAGE_PCT), NA_real_, PROTECTED_AREA_COVERAGE_PCT))

model_data <- region_predictors %>%
  inner_join(income %>% mutate(REGION_KEY = normalize_name(REGION)), by = "REGION_KEY") %>%
  filter(is.finite(INCOME_2023), is.finite(PROTECTED_AREA_COVERAGE_PCT)) %>%
  arrange(REGION_KEY)

if (nrow(model_data) < 4) stop("Fewer than four regions matched with complete data; check region spellings and inputs.", call. = FALSE)
if (n_distinct(model_data$PROTECTED_AREA_COVERAGE_PCT) < 2) stop("Protected-area coverage has no variation across matched regions.", call. = FALSE)

model <- lm(INCOME_2023 ~ PROTECTED_AREA_COVERAGE_PCT, data = model_data)
model_data <- model_data %>% mutate(FITTED_INCOME_2023 = fitted(model), RESIDUAL_INCOME_2023 = resid(model))

cat("Regional household income model (Balboas/month, 2023)\n")
cat("Matched regions:", nrow(model_data), "\n")
cat("Predictor: regional mean district union protected-area coverage (%)\n\n")
print(summary(model))

write_csv(model_data, file.path(exports, "Panama_Regional_Income_Model_Data.csv"))
write_csv(broom::tidy(model, conf.int = TRUE), file.path(exports, "Panama_Regional_Income_Coefficients.csv"))
write_csv(broom::glance(model), file.path(exports, "Panama_Regional_Income_Model_Fit.csv"))
cat("Outputs saved under exports/. Association is exploratory and not causal.\n")
