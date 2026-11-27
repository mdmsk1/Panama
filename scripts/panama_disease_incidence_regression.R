# Panama malaria and dengue district-level incidence regression
# Run from the repository root:
#   Rscript scripts/panama_disease_incidence_regression.R
#
# Input: exports/Panama_District_Disease_Cases.csv with one row per disease,
# region, district, and year. Required columns:
#   DISEASE, REGION, DISTRICT, YEAR, CASES, POPULATION
# DISEASE should identify malaria or dengue. CASES are reported case counts;
# POPULATION is the population at risk for that district-year. Use matching
# years and geographic definitions, and document the surveillance/population
# sources and case definitions. The script does not download or invent data.
#
# Each disease gets a separate Poisson count model. Population is an exposure
# offset, and district fixed effects control for time-invariant differences
# between districts; year fixed effects are included when multiple years exist.
# Exponentiated coefficients are incidence-rate ratios (IRRs). This is an
# ecological association, not a causal or individual-risk model.

packages <- c("readr", "dplyr", "stringr", "broom")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install R packages: ", paste(missing, collapse = ", "), call. = FALSE)
library(readr)
library(dplyr)
library(stringr)
library(broom)

exports <- file.path(getwd(), "exports")
if (!dir.exists(exports)) stop("Run from the repository root; exports/ not found.", call. = FALSE)
input_path <- file.path(exports, "Panama_District_Disease_Cases.csv")
if (!file.exists(input_path)) {
  stop("Required input missing: ", input_path,
       "\nPrepare it with DISEASE, REGION, DISTRICT, YEAR, CASES, and POPULATION columns.",
       call. = FALSE)
}

normalize_name <- function(x) {
  x <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  str_squish(str_to_upper(str_replace_all(x, "[^A-Za-z0-9 ]", " ")))
}
parse_num <- function(x) readr::parse_number(as.character(x),
  locale = readr::locale(decimal_mark = ".", grouping_mark = ","),
  na = c("", "-", ".."))

raw <- read_csv(input_path, show_col_types = FALSE, col_types = cols(.default = col_character()))
required <- c("DISEASE", "REGION", "DISTRICT", "YEAR", "CASES", "POPULATION")
missing_cols <- setdiff(required, names(raw))
if (length(missing_cols)) stop("Input is missing columns: ", paste(missing_cols, collapse = ", "), call. = FALSE)

data <- raw %>%
  transmute(
    DISEASE = normalize_name(DISEASE),
    REGION = str_squish(REGION),
    DISTRICT = str_squish(DISTRICT),
    REGION_KEY = normalize_name(REGION),
    DISTRICT_KEY = normalize_name(DISTRICT),
    YEAR = parse_num(YEAR),
    CASES = parse_num(CASES),
    POPULATION = parse_num(POPULATION)
  ) %>%
  filter(DISEASE %in% c("MALARIA", "DENGUE"))

if (!nrow(data)) stop("No rows found for MALARIA or DENGUE.", call. = FALSE)
if (anyNA(data[c("REGION_KEY", "DISTRICT_KEY", "YEAR", "CASES", "POPULATION")])) {
  stop("Disease input has missing or unparseable region, district, year, cases, or population values.", call. = FALSE)
}
if (any(data$CASES < 0 | data$CASES != floor(data$CASES))) {
  stop("CASES must be non-negative integer counts.", call. = FALSE)
}
if (any(data$POPULATION <= 0)) stop("POPULATION must be positive.", call. = FALSE)
if (any(data$YEAR != floor(data$YEAR))) stop("YEAR must contain integer calendar years.", call. = FALSE)
key_cols <- c("DISEASE", "REGION_KEY", "DISTRICT_KEY", "YEAR")
if (anyDuplicated(data[key_cols])) {
  stop("Input must have one row per DISEASE + REGION + DISTRICT + YEAR. Aggregate duplicate case rows first.", call. = FALSE)
}

fit_one_disease <- function(disease_data, disease_name) {
  disease_data <- disease_data %>%
    mutate(DISTRICT_ID = interaction(REGION_KEY, DISTRICT_KEY, drop = TRUE),
           YEAR_ID = factor(YEAR)) %>%
    arrange(REGION_KEY, DISTRICT_KEY, YEAR)
  if (nrow(disease_data) < 4 || n_distinct(disease_data$DISTRICT_ID) < 2) {
    stop("Too few observations or districts for ", disease_name, " regression.", call. = FALSE)
  }
  terms <- c("DISTRICT_ID", if (n_distinct(disease_data$YEAR_ID) > 1) "YEAR_ID")
  model_formula <- as.formula(paste(
    "CASES ~", paste(terms, collapse = " + "), "+ offset(log(POPULATION))"
  ))
  model <- glm(model_formula, family = poisson(link = "log"), data = disease_data)
  disease_data$FITTED_CASES <- fitted(model)
  disease_data$OBSERVED_RATE_PER_100K <- disease_data$CASES / disease_data$POPULATION * 100000
  disease_data$FITTED_RATE_PER_100K <- disease_data$FITTED_CASES / disease_data$POPULATION * 100000
  disease_data$RESIDUAL_DEVIANCE <- residuals(model, type = "deviance")

  coefficients <- broom::tidy(model, conf.int = TRUE) %>%
    mutate(DISEASE = disease_name,
           INCIDENCE_RATE_RATIO = exp(estimate),
           IRR_CONF_LOW = exp(conf.low),
           IRR_CONF_HIGH = exp(conf.high))
  fit <- broom::glance(model) %>%
    mutate(DISEASE = disease_name,
           DISPERSION_PEARSON = sum(residuals(model, type = "pearson")^2) / df.residual(model),
           N_DISTRICTS = n_distinct(disease_data$DISTRICT_ID),
           N_YEARS = n_distinct(disease_data$YEAR_ID))
  list(data = disease_data, coefficients = coefficients, fit = fit)
}

disease_names <- sort(unique(data$DISEASE))
results <- lapply(disease_names, function(d) fit_one_disease(filter(data, DISEASE == d), d))
names(results) <- disease_names

for (d in disease_names) {
  cat("\n", d, " Poisson incidence regression; observations: ", nrow(results[[d]]$data),
      "; districts: ", unique(results[[d]]$fit$N_DISTRICTS),
      "; years: ", unique(results[[d]]$fit$N_YEARS), "\n", sep = "")
  print(results[[d]]$fit)
  if (unique(results[[d]]$fit$DISPERSION_PEARSON) > 1.5) {
    warning(d, " shows possible overdispersion (Pearson dispersion > 1.5); consider a negative-binomial model.", call. = FALSE)
  }
}

write_csv(bind_rows(lapply(results, `[[`, "data")),
          file.path(exports, "Panama_District_Disease_Incidence_Regression_Data.csv"))
write_csv(bind_rows(lapply(results, `[[`, "coefficients")),
          file.path(exports, "Panama_District_Disease_Incidence_Regression_Coefficients.csv"))
write_csv(bind_rows(lapply(results, `[[`, "fit")),
          file.path(exports, "Panama_District_Disease_Incidence_Regression_Fit.csv"))
cat("\nWrote disease regression data, coefficients, and fit summaries to exports/.\n")
