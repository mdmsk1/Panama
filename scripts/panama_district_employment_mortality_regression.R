# Panama district regressions: employment-rate proxy and mortality (2023)
# Run from the repository root:
#   Rscript scripts/panama_district_employment_mortality_regression.R
#
# Required inputs in exports/:
#   Panama_District_Model_Predictors.csv: one row per DISTRICT + REGION with
#     POPULATION_DENSITY_PER_KM2 and PROTECTED_AREA_COVERAGE_PCT; the latter
#     must be district union coverage, not a sum of overlapping park pieces.
#   Panama_District_Employment_2023.csv: DISTRICT, REGION, and either
#     EMPLOYMENT_RATE_PCT or both EMPLOYED_2023 and LABOUR_FORCE_2023.
#     Employment is a proxy for economic conditions, NOT measured income.
#   Census_2000_2023.csv and mortality2023_inec.csv (already in exports/).
#
# Mortality is deaths per 100,000 residents. Repeated district names are matched
# by BOTH normalized REGION and DISTRICT, rather than district name alone.

packages <- c("readr", "dplyr", "stringr", "tidyr", "broom")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install R packages: ", paste(missing, collapse = ", "), call. = FALSE)
library(readr)
library(dplyr)
library(stringr)
library(tidyr)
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

required_paths <- c(
  predictors = file.path(exports, "Panama_District_Model_Predictors.csv"),
  employment = file.path(exports, "Panama_District_Employment_2023.csv"),
  census = file.path(exports, "Census_2000_2023.csv"),
  mortality = file.path(exports, "mortality2023_inec.csv")
)
missing_files <- names(required_paths)[!file.exists(required_paths)]
if (length(missing_files)) stop("Missing required input(s): ", paste(basename(required_paths[missing_files]), collapse = ", "), call. = FALSE)

# District predictors must retain region so duplicate district names (for
# example, Santa Fe) cannot be attached to the wrong province.
predictors_raw <- read_csv(required_paths[["predictors"]], show_col_types = FALSE)
base_predictors <- c("DISTRICT", "REGION", "POPULATION_DENSITY_PER_KM2", "PROTECTED_AREA_COVERAGE_PCT")
missing_cols <- setdiff(base_predictors, names(predictors_raw))
if (length(missing_cols)) stop("Predictor CSV is missing: ", paste(missing_cols, collapse = ", "), call. = FALSE)

# Keep the model intentionally parsimonious. Agriculture is added if supplied.
predictor_vars <- c("POPULATION_DENSITY_PER_KM2", "PROTECTED_AREA_COVERAGE_PCT")
if ("AGRICULTURAL_COVERAGE_PCT" %in% names(predictors_raw)) predictor_vars <- c(predictor_vars, "AGRICULTURAL_COVERAGE_PCT")

predictors <- predictors_raw %>%
  mutate(
    DISTRICT_KEY = normalize_name(DISTRICT),
    REGION_KEY = normalize_name(REGION),
    across(all_of(predictor_vars), parse_num)
  ) %>%
  filter(!is.na(DISTRICT_KEY), DISTRICT_KEY != "", !is.na(REGION_KEY), REGION_KEY != "")
if (anyDuplicated(predictors[c("REGION_KEY", "DISTRICT_KEY")])) {
  stop("Panama_District_Model_Predictors.csv has repeated REGION + DISTRICT rows; resolve duplicates before modeling.", call. = FALSE)
}

# Census file is a formatted INEC table without a single header row. Region names
# appear in column 1; district rows and 2023 population are in columns 2 and 5.
census_raw <- read_csv(required_paths[["census"]], col_names = FALSE,
  col_types = cols(.default = col_character()), show_col_types = FALSE, progress = FALSE)
if (ncol(census_raw) < 5) stop("Census_2000_2023.csv has fewer than five columns.", call. = FALSE)
census <- census_raw %>%
  transmute(
    REGION_LABEL = na_if(str_trim(X1), ""),
    DISTRICT = str_trim(X2),
    POPULATION_2023 = parse_num(X5)
  ) %>%
  mutate(REGION_LABEL = if_else(!is.na(DISTRICT) & DISTRICT != "", NA_character_, REGION_LABEL)) %>%
  fill(REGION_LABEL, .direction = "down") %>%
  filter(!is.na(DISTRICT), DISTRICT != "", is.finite(POPULATION_2023), POPULATION_2023 > 0) %>%
  transmute(
    DISTRICT,
    REGION = REGION_LABEL,
    DISTRICT_KEY = normalize_name(DISTRICT),
    REGION_KEY = normalize_name(REGION_LABEL),
    POPULATION_2023
  ) %>%
  distinct(REGION_KEY, DISTRICT_KEY, .keep_all = TRUE)

# The mortality table's first row is a title; identify the official region,
# district and Total columns by their header names.
mortality_raw <- read_csv(required_paths[["mortality"]], skip = 1,
  col_types = cols(.default = col_character()), show_col_types = FALSE, progress = FALSE)
names(mortality_raw) <- str_trim(names(mortality_raw))
district_col <- names(mortality_raw)[str_detect(names(mortality_raw), regex("^Distrito$", ignore_case = TRUE))][1]
region_col <- names(mortality_raw)[str_detect(names(mortality_raw), regex("Provincia|comarca", ignore_case = TRUE))][1]
total_col <- names(mortality_raw)[str_detect(names(mortality_raw), regex("^Total$", ignore_case = TRUE))][1]
if (any(is.na(c(district_col, region_col, total_col)))) {
  stop("Could not identify province/comarca, Distrito, and Total columns in mortality2023_inec.csv.", call. = FALSE)
}
mortality <- mortality_raw %>%
  transmute(
    DISTRICT = str_trim(.data[[district_col]]),
    REGION = str_trim(.data[[region_col]]),
    DEATHS_2023 = parse_num(.data[[total_col]])
  ) %>%
  filter(!is.na(DISTRICT), DISTRICT != "", !is.na(REGION), REGION != "", is.finite(DEATHS_2023)) %>%
  mutate(DISTRICT_KEY = normalize_name(DISTRICT), REGION_KEY = normalize_name(REGION)) %>%
  distinct(REGION_KEY, DISTRICT_KEY, .keep_all = TRUE)

# Employment outcome: use a supplied rate, or calculate employed / labour force.
employment_raw <- read_csv(required_paths[["employment"]], show_col_types = FALSE)
if (!all(c("DISTRICT", "REGION") %in% names(employment_raw))) {
  stop("Employment CSV must include DISTRICT and REGION columns.", call. = FALSE)
}
if ("EMPLOYMENT_RATE_PCT" %in% names(employment_raw)) {
  employment <- employment_raw %>% transmute(
    DISTRICT, REGION, EMPLOYMENT_RATE_PCT = parse_num(EMPLOYMENT_RATE_PCT)
  )
} else if (all(c("EMPLOYED_2023", "LABOUR_FORCE_2023") %in% names(employment_raw))) {
  employment <- employment_raw %>% transmute(
    DISTRICT, REGION,
    EMPLOYED_2023 = parse_num(EMPLOYED_2023),
    LABOUR_FORCE_2023 = parse_num(LABOUR_FORCE_2023),
    EMPLOYMENT_RATE_PCT = if_else(
      is.finite(LABOUR_FORCE_2023) & LABOUR_FORCE_2023 > 0,
      EMPLOYED_2023 / LABOUR_FORCE_2023 * 100,
      NA_real_
    )
  )
} else {
  stop("Employment CSV needs EMPLOYMENT_RATE_PCT or both EMPLOYED_2023 and LABOUR_FORCE_2023.", call. = FALSE)
}
employment <- employment %>%
  mutate(DISTRICT_KEY = normalize_name(DISTRICT), REGION_KEY = normalize_name(REGION)) %>%
  filter(!is.na(DISTRICT_KEY), DISTRICT_KEY != "", !is.na(REGION_KEY), REGION_KEY != "") %>%
  distinct(REGION_KEY, DISTRICT_KEY, .keep_all = TRUE)
if (anyDuplicated(employment[c("REGION_KEY", "DISTRICT_KEY")])) {
  stop("Employment CSV has repeated REGION + DISTRICT rows; resolve duplicates.", call. = FALSE)
}

# A single joined district table is reused for the two separate outcomes.
analysis <- predictors %>%
  inner_join(census %>% select(REGION_KEY, DISTRICT_KEY, POPULATION_2023),
    by = c("REGION_KEY", "DISTRICT_KEY"), relationship = "one-to-one") %>%
  inner_join(mortality %>% select(REGION_KEY, DISTRICT_KEY, DEATHS_2023),
    by = c("REGION_KEY", "DISTRICT_KEY"), relationship = "one-to-one") %>%
  left_join(employment %>% select(REGION_KEY, DISTRICT_KEY, EMPLOYMENT_RATE_PCT),
    by = c("REGION_KEY", "DISTRICT_KEY"), relationship = "one-to-one") %>%
  mutate(MORTALITY_PER_100K = DEATHS_2023 / POPULATION_2023 * 100000)

# Fit an outcome-specific linear model with region fixed effects. Guard against
# fitting a model with too few observations for its predictor count.
fit_district_model <- function(data, outcome, output_stub, outcome_label) {
  model_data <- data %>%
    filter(is.finite(.data[[outcome]])) %>%
    filter(if_all(all_of(predictor_vars), ~ is.finite(.x))) %>%
    mutate(REGION = factor(REGION_KEY))

  terms <- c(predictor_vars, "REGION")
  formula <- reformulate(terms, response = outcome)
  if (nrow(model_data) <= length(predictor_vars) + nlevels(model_data$REGION) + 2) {
    stop("Too few complete districts for ", outcome_label,
      " after region fixed effects. Reduce predictors or obtain more complete district data.", call. = FALSE)
  }
  model <- lm(formula, data = model_data)
  model_data <- model_data %>% mutate(FITTED = fitted(model), RESIDUAL = resid(model))

  cat("\n", outcome_label, "\n", sep = "")
  cat("Complete districts:", nrow(model_data), "\n")
  cat("Predictors:", paste(predictor_vars, collapse = ", "), "+ region fixed effects\n")
  print(summary(model))

  write_csv(model_data, file.path(exports, paste0(output_stub, "_Data.csv")))
  write_csv(broom::tidy(model, conf.int = TRUE), file.path(exports, paste0(output_stub, "_Coefficients.csv")))
  write_csv(broom::glance(model), file.path(exports, paste0(output_stub, "_Model_Fit.csv")))
  invisible(model)
}

employment_model <- fit_district_model(
  analysis, "EMPLOYMENT_RATE_PCT", "Panama_District_Employment_Proxy_Regression",
  "District employment-rate proxy model (percent employed in labour force)"
)
mortality_model <- fit_district_model(
  analysis, "MORTALITY_PER_100K", "Panama_District_Mortality_Regression",
  "District mortality model (deaths per 100,000 residents)"
)

cat("\nDistrict regression outputs saved under exports/. Employment is an economic proxy, not household income. These observational models do not establish causality.\n")
