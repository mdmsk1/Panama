# Panama district mortality regression (2023)
# Run from the repository root:
#   Rscript scripts/panama_district_mortality_regression.R
#
# Inputs in exports/: Panama_District_Model_Predictors.csv (one row per
# DISTRICT + REGION, including POPULATION_DENSITY_PER_KM2 and
# PROTECTED_AREA_COVERAGE_PCT), Census_2000_2023.csv, and mortality2023_inec.csv.
# Protected area coverage must be the district union, not the sum of overlapping
# park pieces. District matching uses both region and district name.

packages <- c("readr", "dplyr", "stringr", "tidyr", "broom")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install R packages: ", paste(missing, collapse = ", "), call. = FALSE)
library(readr); library(dplyr); library(stringr); library(tidyr); library(broom)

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
  locale = readr::locale(decimal_mark = ".", grouping_mark = ","), na = c("", "-", ".."))
paths <- c(predictors = file.path(exports, "Panama_District_Model_Predictors.csv"),
           census = file.path(exports, "Census_2000_2023.csv"),
           mortality = file.path(exports, "mortality2023_inec.csv"))
if (any(!file.exists(paths))) stop("Missing files: ", paste(basename(paths[!file.exists(paths)]), collapse = ", "), call. = FALSE)

pred_raw <- read_csv(paths[["predictors"]], show_col_types = FALSE)
needed <- c("DISTRICT", "REGION", "POPULATION_DENSITY_PER_KM2", "PROTECTED_AREA_COVERAGE_PCT")
missing_cols <- setdiff(needed, names(pred_raw))
if (length(missing_cols)) stop("Predictor CSV missing: ", paste(missing_cols, collapse = ", "), call. = FALSE)
predictor_vars <- c("POPULATION_DENSITY_PER_KM2", "PROTECTED_AREA_COVERAGE_PCT")
if ("AGRICULTURAL_COVERAGE_PCT" %in% names(pred_raw)) predictor_vars <- c(predictor_vars, "AGRICULTURAL_COVERAGE_PCT")
predictors <- pred_raw %>% mutate(
  DISTRICT_KEY = normalize_name(DISTRICT), REGION_KEY = normalize_name(REGION),
  across(all_of(predictor_vars), parse_num)) %>%
  filter(!is.na(DISTRICT_KEY), DISTRICT_KEY != "", !is.na(REGION_KEY), REGION_KEY != "")
if (anyDuplicated(predictors[c("REGION_KEY", "DISTRICT_KEY")])) stop("Predictor data has duplicate REGION + DISTRICT rows.", call. = FALSE)

census_raw <- read_csv(paths[["census"]], col_names = FALSE,
  col_types = cols(.default = col_character()), show_col_types = FALSE, progress = FALSE)
if (ncol(census_raw) < 5) stop("Census file has fewer than five columns.", call. = FALSE)
population <- census_raw %>% transmute(
  REGION_HEADING = na_if(str_trim(X1), ""), DISTRICT = str_trim(X2), POPULATION_2023 = parse_num(X5)) %>%
  mutate(REGION_HEADING = if_else(!is.na(DISTRICT) & DISTRICT != "", NA_character_, REGION_HEADING)) %>%
  fill(REGION_HEADING, .direction = "down") %>%
  filter(!is.na(DISTRICT), DISTRICT != "", is.finite(POPULATION_2023), POPULATION_2023 > 0) %>%
  transmute(DISTRICT, DISTRICT_KEY = normalize_name(DISTRICT),
    REGION_KEY = normalize_name(REGION_HEADING), POPULATION_2023) %>%
  distinct(REGION_KEY, DISTRICT_KEY, .keep_all = TRUE)

mort_raw <- read_csv(paths[["mortality"]], skip = 1,
  col_types = cols(.default = col_character()), show_col_types = FALSE, progress = FALSE)
names(mort_raw) <- str_trim(names(mort_raw))
district_col <- names(mort_raw)[str_detect(names(mort_raw), regex("^Distrito$", ignore_case = TRUE))][1]
region_col <- names(mort_raw)[str_detect(names(mort_raw), regex("Provincia|comarca", ignore_case = TRUE))][1]
total_col <- names(mort_raw)[str_detect(names(mort_raw), regex("^Total$", ignore_case = TRUE))][1]
if (any(is.na(c(district_col, region_col, total_col)))) stop("Could not identify province/comarca, Distrito, and Total columns in mortality CSV.", call. = FALSE)
mortality <- mort_raw %>% transmute(
  DISTRICT = str_trim(.data[[district_col]]), REGION = str_trim(.data[[region_col]]),
  DEATHS_2023 = parse_num(.data[[total_col]])) %>%
  filter(!is.na(DISTRICT), DISTRICT != "", !is.na(REGION), REGION != "", is.finite(DEATHS_2023)) %>%
  mutate(DISTRICT_KEY = normalize_name(DISTRICT), REGION_KEY = normalize_name(REGION)) %>%
  distinct(REGION_KEY, DISTRICT_KEY, .keep_all = TRUE)

model_data <- predictors %>%
  inner_join(population %>% select(REGION_KEY, DISTRICT_KEY, POPULATION_2023),
    by = c("REGION_KEY", "DISTRICT_KEY"), relationship = "one-to-one") %>%
  inner_join(mortality %>% select(REGION_KEY, DISTRICT_KEY, DEATHS_2023),
    by = c("REGION_KEY", "DISTRICT_KEY"), relationship = "one-to-one") %>%
  mutate(MORTALITY_PER_100K = DEATHS_2023 / POPULATION_2023 * 100000) %>%
  filter(is.finite(MORTALITY_PER_100K), if_all(all_of(predictor_vars), ~ is.finite(.x))) %>%
  arrange(REGION_KEY, DISTRICT_KEY)
if (nrow(model_data) < length(predictor_vars) + 3) stop("Too few matched complete districts for mortality model.", call. = FALSE)

model <- lm(reformulate(predictor_vars, response = "MORTALITY_PER_100K"), data = model_data)
model_data <- model_data %>% mutate(FITTED_MORTALITY_PER_100K = fitted(model), RESIDUAL = resid(model))
cat("District mortality regression: 2023 deaths per 100,000; districts:", nrow(model_data), "\n\n")
print(summary(model))
write_csv(model_data, file.path(exports, "Panama_District_Mortality_Regression_Data.csv"))
write_csv(broom::tidy(model, conf.int = TRUE), file.path(exports, "Panama_District_Mortality_Regression_Coefficients.csv"))
write_csv(broom::glance(model), file.path(exports, "Panama_District_Mortality_Regression_Fit.csv"))
