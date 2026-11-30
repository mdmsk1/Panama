# Panama 2023 income, mortality, and disease regression preparation
# Run from the repository root with Rscript scripts/panama_2023_census_regressions.R
# Requires readr, dplyr, tidyr, stringr, broom, sandwich, lmtest.
# This is ecological district-level analysis, not a causal or individual-level model.

packages <- c("readr", "dplyr", "tidyr", "stringr", "broom", "sandwich", "lmtest")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install R packages: ", paste(missing, collapse = ", "))
invisible(lapply(packages, library, character.only = TRUE))

exports <- file.path(getwd(), "exports")
normalize <- function(x) {
  x <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- stringr::str_squish(stringr::str_to_upper(stringr::str_replace_all(x, "[^A-Za-z0-9 ]", " ")))
  dplyr::case_when(
    x %in% c("PANAMA OESTE 1", "PANAMA OESTE") ~ "PANAMA OESTE",
    x %in% c("COMARCA KUNA YALA", "KUNA YALA", "GUNA YALA") ~ "GUNA YALA",
    x %in% c("COMARCA EMBERA", "EMBERA") ~ "EMBERA",
    x %in% c("COMARCA NGABE BUGLE", "NGABE BUGLE") ~ "NGABE BUGLE",
    x %in% c("SANTA CATALINA O CALOVEVORA BLEDES", "SANTA CATALINA O CALOVEVORA") ~ "SANTA CATALINA O CALOVEVORA",
    TRUE ~ x
  )
}
num <- function(x) readr::parse_number(as.character(x), na = c("", "-", ".."),
  locale = readr::locale(decimal_mark = ".", grouping_mark = ","))
read_required <- function(path) {
  if (!file.exists(path)) stop("Missing required input: ", path)
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
}

income <- read_required(file.path(exports, "Panama_Census2023_District_Median_Household_Income.csv")) %>%
  transmute(REGION_KEY = normalize(Province_or_Comarca), DISTRICT_KEY = normalize(District),
            MEDIAN_HOUSEHOLD_INCOME = num(Median_Monthly_Household_Income_Balboas))
controls_raw <- read_required(file.path(exports, "Panama_Census2023_District_Socioeconomic_Controls.csv"))
controls <- controls_raw %>%
  mutate(REGION_KEY = normalize(Province_or_Comarca), DISTRICT_KEY = normalize(District)) %>%
  transmute(REGION_KEY, DISTRICT_KEY,
    AVERAGE_RESIDENTS_PER_DWELLING = num(Average_Residents_Per_Dwelling),
    MEDIAN_AGE = num(Median_Age),
    POPULATION_WITHOUT_SOCIAL_SECURITY_PCT = num(Population_Without_Social_Security_Percent),
    INDIGENOUS_POPULATION_PCT = num(Indigenous_Population_Percent),
    AFRODESCENDANT_POPULATION_PCT = num(Afrodescendant_Population_Percent),
    AVERAGE_YEARS_SCHOOLING = num(Average_Years_of_Schooling),
    ILLITERACY_PCT = num(Illiteracy_Percent_Age_10_Plus),
    UNEMPLOYMENT_PCT = num(Unemployment_Percent_Age_10_Plus),
    MEDIAN_EMPLOYMENT_INCOME = num(Median_Monthly_Employment_Income_Balboas),
    AVERAGE_LIVE_BIRTHS_PER_WOMAN = num(Average_Live_Births_Per_Woman))
if (anyDuplicated(income[c("REGION_KEY", "DISTRICT_KEY")]) ||
    anyDuplicated(controls[c("REGION_KEY", "DISTRICT_KEY")]))
  stop("Duplicate region-district keys in income or controls input.")

# Income as an outcome: bivariate employment-income model, selected multivariable
# socioeconomic model, province/comarca fixed effects, and log-income sensitivity.
income_data <- inner_join(income, controls, by = c("REGION_KEY", "DISTRICT_KEY")) %>%
  mutate(REGION = factor(REGION_KEY))
income_data <- income_data %>% filter(is.finite(MEDIAN_HOUSEHOLD_INCOME), MEDIAN_HOUSEHOLD_INCOME > 0)
income_simple <- lm(MEDIAN_HOUSEHOLD_INCOME ~ MEDIAN_EMPLOYMENT_INCOME, data = income_data)
income_vars <- c("MEDIAN_EMPLOYMENT_INCOME", "AVERAGE_RESIDENTS_PER_DWELLING", "MEDIAN_AGE",
  "POPULATION_WITHOUT_SOCIAL_SECURITY_PCT", "INDIGENOUS_POPULATION_PCT",
  "AVERAGE_YEARS_SCHOOLING", "ILLITERACY_PCT", "UNEMPLOYMENT_PCT")
income_complete <- income_data %>% filter(if_all(all_of(income_vars), is.finite))
income_multi <- lm(reformulate(income_vars, response = "MEDIAN_HOUSEHOLD_INCOME"), data = income_complete)
income_fe <- lm(reformulate(c(income_vars, "REGION"), response = "MEDIAN_HOUSEHOLD_INCOME"), data = income_complete)
income_log <- lm(reformulate(income_vars, response = "log(MEDIAN_HOUSEHOLD_INCOME)"), data = income_complete)

# 2023 mortality: use deaths/population rates with income and a compact set of
# prespecified controls. Population, deaths, and predictors join at district level.
census_raw <- readr::read_csv(file.path(exports, "Census_2000_2023.csv"), col_names = FALSE,
  col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE, progress = FALSE)
if (ncol(census_raw) < 5) stop("Unexpected Census_2000_2023.csv layout; expected 2023 population in column 5.")
population <- census_raw %>% transmute(REGION_HEADING = na_if(stringr::str_trim(X1), ""),
  DISTRICT = stringr::str_trim(X2), POPULATION_2023 = num(X5)) %>%
  mutate(REGION_HEADING = if_else(!is.na(DISTRICT) & DISTRICT != "", NA_character_, REGION_HEADING)) %>%
  tidyr::fill(REGION_HEADING, .direction = "down") %>%
  filter(!is.na(DISTRICT), DISTRICT != "", is.finite(POPULATION_2023), POPULATION_2023 > 0) %>%
  transmute(REGION_KEY = normalize(REGION_HEADING), DISTRICT_KEY = normalize(DISTRICT), POPULATION_2023) %>%
  distinct(REGION_KEY, DISTRICT_KEY, .keep_all = TRUE)
mortality_raw <- readr::read_csv(file.path(exports, "mortality2023_inec.csv"), skip = 1,
  col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE, progress = FALSE)
names(mortality_raw) <- stringr::str_trim(names(mortality_raw))
region_col <- names(mortality_raw)[stringr::str_detect(names(mortality_raw), stringr::regex("Provincia|comarca", ignore_case = TRUE))][1]
district_col <- names(mortality_raw)[stringr::str_detect(names(mortality_raw), stringr::regex("^Distrito$", ignore_case = TRUE))][1]
total_col <- names(mortality_raw)[stringr::str_detect(names(mortality_raw), stringr::regex("^Total$", ignore_case = TRUE))][1]
if (anyNA(c(region_col, district_col, total_col))) stop("Mortality input needs province/comarca, Distrito, and Total fields.")
mortality <- mortality_raw %>% transmute(REGION_KEY = normalize(.data[[region_col]]),
  DISTRICT_KEY = normalize(.data[[district_col]]), DEATHS_2023 = num(.data[[total_col]])) %>%
  filter(is.finite(DEATHS_2023)) %>% distinct(REGION_KEY, DISTRICT_KEY, .keep_all = TRUE)
mortality_data <- income_data %>%
  inner_join(controls, by = c("REGION_KEY", "DISTRICT_KEY"), suffix = c("", "_control")) %>%
  inner_join(population, by = c("REGION_KEY", "DISTRICT_KEY")) %>%
  inner_join(mortality, by = c("REGION_KEY", "DISTRICT_KEY")) %>%
  mutate(MORTALITY_PER_100K = DEATHS_2023 / POPULATION_2023 * 100000)
mort_vars <- c("MEDIAN_HOUSEHOLD_INCOME", "AVERAGE_RESIDENTS_PER_DWELLING", "MEDIAN_AGE",
  "POPULATION_WITHOUT_SOCIAL_SECURITY_PCT", "INDIGENOUS_POPULATION_PCT",
  "AVERAGE_YEARS_SCHOOLING", "UNEMPLOYMENT_PCT")
mort_complete <- mortality_data %>% filter(if_all(all_of(c("MORTALITY_PER_100K", mort_vars)), is.finite))
if (nrow(mort_complete) <= length(mort_vars) + 2) stop("Insufficient matched districts for mortality model.")
mort_model <- lm(reformulate(mort_vars, response = "MORTALITY_PER_100K"), data = mort_complete)

write_model <- function(model, stem) {
  readr::write_csv(broom::tidy(model, conf.int = TRUE), file.path(exports, paste0(stem, "_coefficients.csv")))
  readr::write_csv(broom::glance(model), file.path(exports, paste0(stem, "_fit.csv")))
  robust <- lmtest::coeftest(model, vcov. = sandwich::vcovHC(model, type = "HC3"))
  readr::write_csv(tibble::rownames_to_column(as.data.frame(robust), "term"),
    file.path(exports, paste0(stem, "_HC3_robust_coefficients.csv")))
  invisible(robust)
}
write_model(income_simple, "Panama_2023_income_simple")
write_model(income_multi, "Panama_2023_income_multiple")
write_model(income_fe, "Panama_2023_income_region_fixed_effects")
write_model(income_log, "Panama_2023_income_log_sensitivity")
write_model(mort_model, "Panama_2023_mortality_multiple")
readr::write_csv(mort_complete, file.path(exports, "Panama_2023_mortality_analysis_data.csv"))

# Do not fit health-region disease regressions from district-level predictors:
# supplied 2023 cases have no verified region denominators, and MINSA regions
# split Panamá district at corregimiento level. The 2024 file is a different year,
# and its estimated malaria rates are explicitly non-official. These outcomes need
# a verified region crosswalk and denominators before an ecological regression.
disease_note <- tibble::tibble(
  dataset = c("panama_infection_cases_2023_SE51_by_health_region.csv", "panama_malaria_dengue_health_region_2024.csv"),
  status = c("Not modeled: no verified 2023 health-region population denominators; SE51 counts only.",
    "Not modeled with 2023 census predictors: 2024 outcomes; malaria rates are estimates, not official rates."),
  next_requirement = c("Verified 2023 MINSA-region denominators and district/corregimiento crosswalk.",
    "Prefer 2024 matched predictors and official denominators/rates; verify geography."))
readr::write_csv(disease_note, file.path(exports, "Panama_disease_regression_data_requirements.csv"))
cat("Matched income rows:", nrow(income_complete), "\n")
cat("Matched mortality districts:", nrow(mort_complete), "\n")
cat("Disease regression not run: geography/denominator limitations recorded in exports/Panama_disease_regression_data_requirements.csv\n")
