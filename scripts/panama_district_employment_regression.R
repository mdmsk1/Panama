# Panama district employment regression using an INEC 2023 census indicator.
# Run from the repository root:
#   Rscript scripts/panama_district_employment_regression.R
#
# INEC census products portal: https://www.censospanama.pa/ProductosCensales
# Prepare exports/Panama_District_Employment_2023.csv from the official INEC
# district table on population 15+ by economic activity. Required columns:
#   DISTRICT, REGION, EMPLOYMENT_RATE_PCT
# or DISTRICT, REGION, EMPLOYED_2023, LABOUR_FORCE_2023.
# Document the age universe, definitions, and table/source in your project notes.
# Employment is a labor-market indicator, not household income.
#
# Predictors: exports/Panama_District_Model_Predictors.csv with one row per
# DISTRICT + REGION, POPULATION_DENSITY_PER_KM2, and
# PROTECTED_AREA_COVERAGE_PCT. Protected coverage must be district union
# coverage, never the sum of overlapping park pieces.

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
    x %in% c("PANAMA OESTE 1", "PANAMA OESTE") ~ "PANAMA OESTE",
    TRUE ~ x
  )
}
parse_num <- function(x) readr::parse_number(as.character(x),
  locale = readr::locale(decimal_mark = ".", grouping_mark = ","),
  na = c("", "-", ".."))

predictor_path <- file.path(exports, "Panama_District_Model_Predictors.csv")
employment_path <- file.path(exports, "Panama_District_Employment_2023.csv")
for (path in c(predictor_path, employment_path)) if (!file.exists(path)) {
  stop("Required input missing: ", path, call. = FALSE)
}

pred_raw <- read_csv(predictor_path, show_col_types = FALSE)
required_pred <- c("DISTRICT", "REGION", "POPULATION_DENSITY_PER_KM2", "PROTECTED_AREA_COVERAGE_PCT")
missing_cols <- setdiff(required_pred, names(pred_raw))
if (length(missing_cols)) stop("Predictor file missing columns: ", paste(missing_cols, collapse = ", "), call. = FALSE)
predictor_vars <- c("POPULATION_DENSITY_PER_KM2", "PROTECTED_AREA_COVERAGE_PCT")
if ("AGRICULTURAL_COVERAGE_PCT" %in% names(pred_raw)) predictor_vars <- c(predictor_vars, "AGRICULTURAL_COVERAGE_PCT")
predictors <- pred_raw %>%
  mutate(DISTRICT_KEY = normalize_name(DISTRICT), REGION_KEY = normalize_name(REGION),
         across(all_of(predictor_vars), parse_num)) %>%
  filter(!is.na(DISTRICT_KEY), DISTRICT_KEY != "", !is.na(REGION_KEY), REGION_KEY != "")
if (anyDuplicated(predictors[c("REGION_KEY", "DISTRICT_KEY")])) stop("Predictor file must have unique REGION + DISTRICT rows.", call. = FALSE)

emp_raw <- read_csv(employment_path, show_col_types = FALSE)
if (!all(c("DISTRICT", "REGION") %in% names(emp_raw))) stop("Employment file requires DISTRICT and REGION.", call. = FALSE)
if ("EMPLOYMENT_RATE_PCT" %in% names(emp_raw)) {
  employment <- emp_raw %>% transmute(DISTRICT, REGION, EMPLOYMENT_RATE_PCT = parse_num(EMPLOYMENT_RATE_PCT))
} else if (all(c("EMPLOYED_2023", "LABOUR_FORCE_2023") %in% names(emp_raw))) {
  employment <- emp_raw %>% transmute(
    DISTRICT, REGION,
    EMPLOYED_2023 = parse_num(EMPLOYED_2023),
    LABOUR_FORCE_2023 = parse_num(LABOUR_FORCE_2023),
    EMPLOYMENT_RATE_PCT = if_else(is.finite(LABOUR_FORCE_2023) & LABOUR_FORCE_2023 > 0,
      100 * EMPLOYED_2023 / LABOUR_FORCE_2023, NA_real_)
  )
} else stop("Employment file needs EMPLOYMENT_RATE_PCT or EMPLOYED_2023 + LABOUR_FORCE_2023.", call. = FALSE)
employment <- employment %>%
  mutate(DISTRICT_KEY = normalize_name(DISTRICT), REGION_KEY = normalize_name(REGION)) %>%
  filter(!is.na(DISTRICT_KEY), DISTRICT_KEY != "", !is.na(REGION_KEY), REGION_KEY != "")
if (anyDuplicated(employment[c("REGION_KEY", "DISTRICT_KEY")])) stop("Employment data has duplicate REGION + DISTRICT rows.", call. = FALSE)

unmatched <- anti_join(employment, predictors, by = c("REGION_KEY", "DISTRICT_KEY"))
if (nrow(unmatched)) {
  warning("Employment rows without matching predictors (first rows):\n",
    paste(capture.output(print(head(unmatched %>% select(REGION, DISTRICT), 10))), collapse = "\n"))
}
model_data <- predictors %>%
  inner_join(employment %>% select(REGION_KEY, DISTRICT_KEY, EMPLOYMENT_RATE_PCT),
    by = c("REGION_KEY", "DISTRICT_KEY"), relationship = "one-to-one") %>%
  filter(is.finite(EMPLOYMENT_RATE_PCT), if_all(all_of(predictor_vars), ~ is.finite(.x))) %>%
  arrange(REGION_KEY, DISTRICT_KEY)
if (nrow(model_data) < length(predictor_vars) + 3) stop("Too few complete matched districts to fit employment regression.", call. = FALSE)

model <- lm(reformulate(predictor_vars, response = "EMPLOYMENT_RATE_PCT"), data = model_data)
model_data <- model_data %>% mutate(FITTED_EMPLOYMENT_RATE_PCT = fitted(model), RESIDUAL = resid(model))
cat("INEC district employment-rate regression; matched districts:", nrow(model_data), "\n")
cat("This labor-market outcome is not household income. Model associations are not causal.\n\n")
print(summary(model))
write_csv(model_data, file.path(exports, "Panama_District_Employment_Regression_Data.csv"))
write_csv(broom::tidy(model, conf.int = TRUE), file.path(exports, "Panama_District_Employment_Regression_Coefficients.csv"))
write_csv(broom::glance(model), file.path(exports, "Panama_District_Employment_Regression_Fit.csv"))
