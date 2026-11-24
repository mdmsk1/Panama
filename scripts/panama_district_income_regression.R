# District median monthly household income regression (INEC 2023).
# Run from repository root:
#   Rscript scripts/panama_district_income_regression.R
#
# Input exports/Panama_District_Median_Household_Income_2023.csv must contain:
# DISTRICT, REGION, MEDIAN_MONTHLY_HOUSEHOLD_INCOME_BALBOAS_2023
# The source should be an official INEC 2023 census district-level table or a
# documented REDATAM tabulation. Record the table title, URL, income definition,
# and geographic level in source notes. INEC Cuadro 38 is about household income
# distributions, but verify whether the version you downloaded actually reports
# district-level medians. Do not label bracket-derived estimates as observed
# medians. No district median values are fabricated by this script.
#
# A median household income is an income outcome (not merely a proxy). Match on
# both REGION and DISTRICT, so repeated names such as Santa Fe cannot cross-join.
# Predictor file is one row per DISTRICT + REGION; protected area must be union
# coverage, not a sum of overlapping park-pieces.

packages <- c("readr", "dplyr", "stringr", "broom")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install R packages: ", paste(missing, collapse = ", "), call. = FALSE)
library(readr); library(dplyr); library(stringr); library(broom)

exports <- file.path(getwd(), "exports")
if (!dir.exists(exports)) stop("Run from repository root; exports/ not found.", call. = FALSE)
normalize_name <- function(x) {
  x <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- str_squish(str_to_upper(str_replace_all(x, "[^A-Za-z0-9 ]", " ")))
  case_when(
    x %in% c("COMARCA KUNA YALA", "KUNA YALA", "GUNA YALA") ~ "GUNA YALA",
    x %in% c("COMARCA EMBERA", "EMBERA") ~ "EMBERA",
    x %in% c("COMARCA NGABE BUGLE", "NGABE BUGLE") ~ "NGABE BUGLE",
    x %in% c("PANAMA OESTE 1", "PANAMA OESTE") ~ "PANAMA OESTE",
    TRUE ~ x
  )
}
parse_num <- function(x) readr::parse_number(as.character(x),
  locale = readr::locale(decimal_mark = ".", grouping_mark = ","), na = c("", "-", ".."))

predictor_path <- file.path(exports, "Panama_District_Model_Predictors.csv")
income_path <- file.path(exports, "Panama_District_Median_Household_Income_2023.csv")
for (path in c(predictor_path, income_path)) if (!file.exists(path)) {
  stop("Required input missing: ", path, call. = FALSE)
}
pred_raw <- read_csv(predictor_path, show_col_types = FALSE)
income_raw <- read_csv(income_path, show_col_types = FALSE)
required_pred <- c("DISTRICT", "REGION", "POPULATION_DENSITY_PER_KM2", "PROTECTED_AREA_COVERAGE_PCT")
required_income <- c("DISTRICT", "REGION", "MEDIAN_MONTHLY_HOUSEHOLD_INCOME_BALBOAS_2023")
missing_pred <- setdiff(required_pred, names(pred_raw))
missing_income <- setdiff(required_income, names(income_raw))
if (length(missing_pred)) stop("Predictor CSV missing: ", paste(missing_pred, collapse = ", "), call. = FALSE)
if (length(missing_income)) stop("District income CSV missing: ", paste(missing_income, collapse = ", "), call. = FALSE)

predictor_vars <- c("POPULATION_DENSITY_PER_KM2", "PROTECTED_AREA_COVERAGE_PCT")
if ("AGRICULTURAL_COVERAGE_PCT" %in% names(pred_raw)) predictor_vars <- c(predictor_vars, "AGRICULTURAL_COVERAGE_PCT")
predictors <- pred_raw %>% mutate(
  DISTRICT_KEY = normalize_name(DISTRICT), REGION_KEY = normalize_name(REGION),
  across(all_of(predictor_vars), parse_num)) %>%
  filter(!is.na(DISTRICT_KEY), DISTRICT_KEY != "", !is.na(REGION_KEY), REGION_KEY != "")
income <- income_raw %>% transmute(
  DISTRICT, REGION,
  DISTRICT_KEY = normalize_name(DISTRICT), REGION_KEY = normalize_name(REGION),
  MEDIAN_MONTHLY_HOUSEHOLD_INCOME_BALBOAS_2023 = parse_num(MEDIAN_MONTHLY_HOUSEHOLD_INCOME_BALBOAS_2023)) %>%
  filter(!is.na(DISTRICT_KEY), DISTRICT_KEY != "", !is.na(REGION_KEY), REGION_KEY != "")
keys <- c("REGION_KEY", "DISTRICT_KEY")
if (anyDuplicated(predictors[keys])) stop("Predictor file has repeated REGION + DISTRICT keys.", call. = FALSE)
if (anyDuplicated(income[keys])) stop("Income file has repeated REGION + DISTRICT keys; select the right district rows before modeling.", call. = FALSE)

unmatched_income <- anti_join(income, predictors, by = keys)
unmatched_predictors <- anti_join(predictors, income, by = keys)
if (nrow(unmatched_income)) warning("Income rows without predictor match (check REGION/DISTRICT spellings):\n",
  paste(capture.output(print(head(unmatched_income %>% select(REGION, DISTRICT), 12))), collapse = "\n"))
if (nrow(unmatched_predictors)) message("Predictor rows without income values: ", nrow(unmatched_predictors))

model_data <- predictors %>%
  inner_join(income %>% select(all_of(keys), MEDIAN_MONTHLY_HOUSEHOLD_INCOME_BALBOAS_2023),
    by = keys, relationship = "one-to-one") %>%
  filter(is.finite(MEDIAN_MONTHLY_HOUSEHOLD_INCOME_BALBOAS_2023),
         if_all(all_of(predictor_vars), ~ is.finite(.x))) %>%
  arrange(REGION_KEY, DISTRICT_KEY)
if (nrow(model_data) < length(predictor_vars) + 3) stop("Too few matched complete districts for income regression.", call. = FALSE)

model <- lm(reformulate(predictor_vars, response = "MEDIAN_MONTHLY_HOUSEHOLD_INCOME_BALBOAS_2023"), data = model_data)
model_data <- model_data %>% mutate(FITTED_MEDIAN_INCOME = fitted(model), RESIDUAL = resid(model))
cat("INEC district median monthly household income regression (Balboas/month)\n")
cat("Matched districts:", nrow(model_data), "\n")
cat("Joined on REGION + DISTRICT; unmatched keys were reported above.\n\n")
print(summary(model))
write_csv(model_data, file.path(exports, "Panama_District_Median_Household_Income_Regression_Data.csv"))
write_csv(broom::tidy(model, conf.int = TRUE), file.path(exports, "Panama_District_Median_Household_Income_Regression_Coefficients.csv"))
write_csv(broom::glance(model), file.path(exports, "Panama_District_Median_Household_Income_Regression_Fit.csv"))
