# Panama 2023 dengue and malaria models, ready for a verified MINSA crosswalk.
# Run from the repository root after preparing:
#   exports/Panama_Minsa_HealthRegion_Crosswalk.csv
# Expected columns (one row per health-region allocation of a district or corregimiento):
#   health_region, Province_or_Comarca, District, population_2023
# population_2023 is the population allocated to that health region and must be
# based on official 2023 census geography. If a district is split across regions,
# provide separate rows with the population in each part. Do not copy the full
# district population to multiple regions.
#
# The script validates that allocation totals reconcile to the 2023 INEC district
# population table. For district-only socioeconomic inputs, split districts cannot
# be disaggregated exactly; weighted regional predictors are proxies, not true
# region medians. The results are exploratory ecological count-rate associations.
# Cases are 2023 SE51 counts (weeks 1-51), not final full-year totals. Separate
# Poisson models use log(population) exposure offsets. Fifteen regions are too few
# for a large control set; model uses income, education, and social-security access.

packages <- c("readr", "dplyr", "tidyr", "stringr", "broom")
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
read_req <- function(file) {
  path <- file.path(exports, file)
  if (!file.exists(path)) stop("Missing required file: ", path)
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
}

cross_raw <- read_req("Panama_Minsa_HealthRegion_Crosswalk.csv")
required_cross <- c("health_region", "Province_or_Comarca", "District", "population_2023")
if (length(setdiff(required_cross, names(cross_raw))))
  stop("Crosswalk must include: ", paste(required_cross, collapse = ", "))
cross <- cross_raw %>% transmute(
  HEALTH_REGION = stringr::str_squish(as.character(health_region)),
  REGION_KEY = normalize(Province_or_Comarca), DISTRICT_KEY = normalize(District),
  ALLOCATED_POPULATION = num(population_2023)) %>%
  filter(!is.na(HEALTH_REGION), HEALTH_REGION != "", !is.na(REGION_KEY), !is.na(DISTRICT_KEY))
if (any(!is.finite(cross$ALLOCATED_POPULATION) | cross$ALLOCATED_POPULATION <= 0))
  stop("Every crosswalk row needs a positive numeric population_2023 allocation.")

# Parse the INEC district populations using the same two-key geography.
census_path <- file.path(exports, "Census_2000_2023.csv")
if (!file.exists(census_path)) stop("Missing required file: ", census_path)
census <- readr::read_csv(census_path, col_names = FALSE,
  col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE, progress = FALSE)
if (ncol(census) < 5) stop("Census file has an unexpected layout; 2023 population must be column 5.")
district_population <- census %>% transmute(REGION_HEADING = dplyr::na_if(stringr::str_trim(X1), ""),
  DISTRICT = stringr::str_trim(X2), POPULATION_2023 = num(X5)) %>%
  mutate(REGION_HEADING = dplyr::if_else(!is.na(DISTRICT) & DISTRICT != "", NA_character_, REGION_HEADING)) %>%
  tidyr::fill(REGION_HEADING, .direction = "down") %>%
  filter(!is.na(DISTRICT), DISTRICT != "", is.finite(POPULATION_2023), POPULATION_2023 > 0) %>%
  transmute(REGION_KEY = normalize(REGION_HEADING), DISTRICT_KEY = normalize(DISTRICT), POPULATION_2023) %>%
  distinct(REGION_KEY, DISTRICT_KEY, .keep_all = TRUE)
allocated_by_district <- cross %>% group_by(REGION_KEY, DISTRICT_KEY) %>%
  summarise(ALLOCATED_POPULATION = sum(ALLOCATED_POPULATION), .groups = "drop")
reconciliation <- full_join(district_population, allocated_by_district, by = c("REGION_KEY", "DISTRICT_KEY")) %>%
  mutate(DIFFERENCE = ALLOCATED_POPULATION - POPULATION_2023,
    RELATIVE_DIFFERENCE = abs(DIFFERENCE) / POPULATION_2023)
if (anyNA(reconciliation$POPULATION_2023) || anyNA(reconciliation$ALLOCATED_POPULATION) ||
    any(reconciliation$RELATIVE_DIFFERENCE > 0.01, na.rm = TRUE)) {
  readr::write_csv(reconciliation, file.path(exports, "Panama_Minsa_Crosswalk_Population_Reconciliation.csv"))
  stop("Crosswalk allocations do not reconcile to INEC district populations within 1%. Review exports/Panama_Minsa_Crosswalk_Population_Reconciliation.csv")
}

income <- read_req("Panama_Census2023_District_Median_Household_Income.csv") %>%
  transmute(REGION_KEY = normalize(Province_or_Comarca), DISTRICT_KEY = normalize(District),
    DISTRICT_MEDIAN_HOUSEHOLD_INCOME = num(Median_Monthly_Household_Income_Balboas))
controls <- read_req("Panama_Census2023_District_Socioeconomic_Controls.csv") %>%
  transmute(REGION_KEY = normalize(Province_or_Comarca), DISTRICT_KEY = normalize(District),
    DISTRICT_SCHOOLING = num(Average_Years_of_Schooling),
    DISTRICT_WITHOUT_SOCIAL_SECURITY_PCT = num(Population_Without_Social_Security_Percent))
if (anyDuplicated(income[c("REGION_KEY", "DISTRICT_KEY")]) || anyDuplicated(controls[c("REGION_KEY", "DISTRICT_KEY")]))
  stop("Income and controls must have unique province/comarca + district rows.")

# Allocate district characteristics across regions using population allocation.
# This is only an approximation for a district split across regions; district-level
# median income is not the true median for a subdistrict or health region.
regional_predictors <- cross %>%
  left_join(income, by = c("REGION_KEY", "DISTRICT_KEY")) %>%
  left_join(controls, by = c("REGION_KEY", "DISTRICT_KEY")) %>%
  group_by(HEALTH_REGION) %>%
  summarise(REGION_POPULATION_2023 = sum(ALLOCATED_POPULATION),
    REGION_INCOME_PROXY = weighted.mean(DISTRICT_MEDIAN_HOUSEHOLD_INCOME, ALLOCATED_POPULATION, na.rm = TRUE),
    REGION_SCHOOLING = weighted.mean(DISTRICT_SCHOOLING, ALLOCATED_POPULATION, na.rm = TRUE),
    REGION_WITHOUT_SOCIAL_SECURITY_PCT = weighted.mean(DISTRICT_WITHOUT_SOCIAL_SECURITY_PCT, ALLOCATED_POPULATION, na.rm = TRUE),
    .groups = "drop")
if (any(!is.finite(as.matrix(regional_predictors[, c("REGION_INCOME_PROXY", "REGION_SCHOOLING", "REGION_WITHOUT_SOCIAL_SECURITY_PCT")]))))
  stop("Some regions lack matched income/control data. Check crosswalk names and source coverage.")

cases <- read_req("panama_infection_cases_2023_SE51_by_health_region.csv") %>%
  transmute(HEALTH_REGION = stringr::str_squish(health_region),
    DENGUE_CASES_SE51 = num(dengue_confirmed_cases_SE51),
    MALARIA_CASES_SE51 = num(malaria_confirmed_cases_SE51))
if (anyDuplicated(cases$HEALTH_REGION)) stop("Disease file must have one row per health region.")
analysis <- inner_join(regional_predictors, cases, by = "HEALTH_REGION")
if (nrow(analysis) < 8) stop("Fewer than 8 matched health regions; review region-name crosswalk.")
if (nrow(analysis) <= 4) stop("Too few health regions for exploratory multiple predictor models.")

fit_disease <- function(data, outcome, name) {
  if (any(data[[outcome]] < 0 | data[[outcome]] != floor(data[[outcome]])))
    stop(outcome, " must contain non-negative integer case counts.")
  model <- glm(reformulate(c("REGION_INCOME_PROXY", "REGION_SCHOOLING",
    "REGION_WITHOUT_SOCIAL_SECURITY_PCT", "offset(log(REGION_POPULATION_2023))"),
    response = outcome), family = poisson(link = "log"), data = data)
  disp <- sum(residuals(model, type = "pearson")^2) / df.residual(model)
  data[[paste0("FITTED_", name, "_CASES")]] <- fitted(model)
  data[[paste0("OBSERVED_", name, "_RATE_PER_100K")]] <- data[[outcome]] / data$REGION_POPULATION_2023 * 100000
  data[[paste0("FITTED_", name, "_RATE_PER_100K")]] <- fitted(model) / data$REGION_POPULATION_2023 * 100000
  coefficients <- broom::tidy(model, conf.int = TRUE) %>%
    mutate(INCIDENCE_RATE_RATIO = exp(estimate), IRR_CONF_LOW = exp(conf.low),
      IRR_CONF_HIGH = exp(conf.high), PEARSON_DISPERSION = disp, DISEASE = name)
  fit <- broom::glance(model) %>% mutate(DISEASE = name, N_REGIONS = nrow(data),
    PEARSON_DISPERSION = disp, MODEL_NOTE = if_else(disp > 1.5,
      "Possible overdispersion; Poisson standard errors may be optimistic; consider negative binomial.",
      "Check residuals and influential regions; exploratory small-sample model."))
  list(data = data, coefficients = coefficients, fit = fit)
}

dengue <- fit_disease(analysis, "DENGUE_CASES_SE51", "DENGUE")
malaria <- fit_disease(analysis, "MALARIA_CASES_SE51", "MALARIA")
readr::write_csv(bind_rows(dengue$data, malaria$data), file.path(exports, "Panama_2023_health_region_disease_model_data.csv"))
readr::write_csv(bind_rows(dengue$coefficients, malaria$coefficients), file.path(exports, "Panama_2023_health_region_disease_coefficients.csv"))
readr::write_csv(bind_rows(dengue$fit, malaria$fit), file.path(exports, "Panama_2023_health_region_disease_fit.csv"))
readr::write_csv(reconciliation, file.path(exports, "Panama_Minsa_Crosswalk_Population_Reconciliation.csv"))
cat("Completed separate exploratory 2023 SE51 disease count models for", nrow(analysis), "health regions.\n")
cat("Interpretation caveat: census controls for split districts are population-weighted district proxies, not corregimiento-level values or true regional medians.\n")
