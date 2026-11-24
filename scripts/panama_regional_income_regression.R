# Panama regional household-income regression (2023)
# Run from repository root:
#   Rscript scripts/panama_regional_income_regression.R
#
# Inputs in exports/: Panama_District_Model_Predictors.csv (DISTRICT, REGION,
# PROTECTED_AREA_COVERAGE_PCT) and the provided regional income CSV
# panama_regional_household_income_2023.csv (region,
# mean_monthly_household_income_Balboas_2023), or the normalized alternative
# Panama_Encuesta_Hogares_Income_2023_by_Region.csv (REGION, INCOME_2023).
# Region means of district coverage are unweighted. This is exploratory: only
# 13 regional observations are available. Region aliases are normalized before
# joining; output reports incomplete matches rather than silently misassigning.

packages <- c("readr", "dplyr", "stringr", "broom")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install R packages: ", paste(missing, collapse = ", "), call. = FALSE)
library(readr); library(dplyr); library(stringr); library(broom)

exports <- file.path(getwd(), "exports")
if (!dir.exists(exports)) stop("Run from repository root; exports/ not found.", call. = FALSE)
normalize_region <- function(x) {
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
income_candidates <- c("panama_regional_household_income_2023.csv", "Panama_Encuesta_Hogares_Income_2023_by_Region.csv")
income_paths <- file.path(exports, income_candidates)
income_path <- income_paths[file.exists(income_paths)][1]
if (!file.exists(predictor_path)) stop("Missing exports/Panama_District_Model_Predictors.csv.", call. = FALSE)
if (is.na(income_path)) stop("Add regional household income CSV to exports/.", call. = FALSE)
pred_raw <- read_csv(predictor_path, show_col_types = FALSE)
required <- c("DISTRICT", "REGION", "PROTECTED_AREA_COVERAGE_PCT")
missing_cols <- setdiff(required, names(pred_raw))
if (length(missing_cols)) stop("Predictor CSV missing: ", paste(missing_cols, collapse = ", "), call. = FALSE)
income_raw <- read_csv(income_path, show_col_types = FALSE)
if (all(c("region", "mean_monthly_household_income_Balboas_2023") %in% names(income_raw))) {
  income <- income_raw %>% transmute(REGION = as.character(region), INCOME_2023 = parse_num(mean_monthly_household_income_Balboas_2023))
} else if (all(c("REGION", "INCOME_2023") %in% names(income_raw))) {
  income <- income_raw %>% transmute(REGION, INCOME_2023 = parse_num(INCOME_2023))
} else stop("Income CSV needs raw supplied columns or REGION + INCOME_2023.", call. = FALSE)

regional_predictors <- pred_raw %>% mutate(
  REGION_KEY = normalize_region(REGION),
  PROTECTED_AREA_COVERAGE_PCT = parse_num(PROTECTED_AREA_COVERAGE_PCT)) %>%
  filter(!is.na(REGION_KEY), REGION_KEY != "") %>%
  group_by(REGION_KEY) %>%
  summarise(
    PROTECTED_AREA_COVERAGE_PCT = mean(PROTECTED_AREA_COVERAGE_PCT, na.rm = TRUE),
    DISTRICTS_IN_REGION = n_distinct(DISTRICT),
    .groups = "drop") %>%
  mutate(PROTECTED_AREA_COVERAGE_PCT = ifelse(is.nan(PROTECTED_AREA_COVERAGE_PCT), NA_real_, PROTECTED_AREA_COVERAGE_PCT))
regional_income <- income %>% mutate(REGION_KEY = normalize_region(REGION))
if (anyDuplicated(regional_income$REGION_KEY)) stop("Regional income has more than one row per normalized region.", call. = FALSE)

unmatched_predictors <- anti_join(regional_predictors, regional_income, by = "REGION_KEY")
unmatched_income <- anti_join(regional_income, regional_predictors, by = "REGION_KEY")
if (nrow(unmatched_predictors)) warning("Regions in predictors without income rows: ", paste(regional_predictors$REGION[match(unmatched_predictors$REGION_KEY, regional_predictors$REGION_KEY)], collapse = ", "))
if (nrow(unmatched_income)) warning("Regions in income without predictor rows: ", paste(unmatched_income$REGION, collapse = ", "))

model_data <- regional_predictors %>%
  inner_join(regional_income %>% select(REGION_KEY, INCOME_2023), by = "REGION_KEY") %>%
  filter(is.finite(INCOME_2023), is.finite(PROTECTED_AREA_COVERAGE_PCT)) %>%
  arrange(REGION_KEY)
if (nrow(model_data) < 4 || n_distinct(model_data$PROTECTED_AREA_COVERAGE_PCT) < 2) stop("Insufficient matched regional observations or coverage variation.", call. = FALSE)
model <- lm(INCOME_2023 ~ PROTECTED_AREA_COVERAGE_PCT, data = model_data)
model_data <- model_data %>% mutate(FITTED_INCOME_2023 = fitted(model), RESIDUAL = resid(model))
cat("Regional household income (Balboas/month, 2023); matched regions:", nrow(model_data), "\n\n")
print(summary(model))
write_csv(model_data, file.path(exports, "Panama_Regional_Income_Model_Data.csv"))
write_csv(broom::tidy(model, conf.int = TRUE), file.path(exports, "Panama_Regional_Income_Coefficients.csv"))
write_csv(broom::glance(model), file.path(exports, "Panama_Regional_Income_Model_Fit.csv"))
