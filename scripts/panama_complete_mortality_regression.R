# Panama One Health mortality regression (R)
# =============================================
# Predictors: dominant land use, AETI, health institutions, infrastructure,
# road density, and 2023 population. Mortality is adjusted per 100,000 people.
#
# Run from the repository root:
#   Rscript scripts/panama_complete_mortality_regression.R

required <- c("readr", "dplyr", "tidyr", "stringr", "ggplot2", "car", "broom")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  stop("Install missing R packages: ", paste(missing, collapse = ", "), call. = FALSE)
}

library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)

root <- normalizePath(".", mustWork = TRUE)
exports <- file.path(root, "exports")
if (!dir.exists(exports)) stop("Could not find exports/", call. = FALSE)

normalize_district <- function(x) {
  x <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- str_squish(str_to_upper(x))
  x <- str_replace_all(x, "[^A-Z0-9 ]", " ")
  x <- str_squish(x)
  case_when(
    x %in% c("NURUM", "NURUN") ~ "NURUN",
    x == "CEMACO AREA 1" ~ "CEMACO",
    x == "SAMBU AREA 2" ~ "SAMBU",
    TRUE ~ x
  )
}

parse_number <- function(x) {
  readr::parse_number(as.character(x),
    locale = readr::locale(decimal_mark = ".", grouping_mark = ","),
    na = c("", "-", "..")
  )
}

read_first_existing_csv <- function(names, required_columns = NULL) {
  for (name in names) {
    path <- file.path(exports, name)
    if (file.exists(path)) {
      candidates <- list(
        readr::read_csv(path, show_col_types = FALSE, progress = FALSE),
        readr::read_csv(path, skip = 1, show_col_types = FALSE, progress = FALSE)
      )
      for (dat in candidates) {
        if (is.null(required_columns) || all(required_columns %in% names(dat))) return(dat)
      }
    }
  }
  NULL
}

# 1. Census population
census <- readr::read_csv(file.path(exports, "Census_2000_2023.csv"),
  col_names = FALSE, col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE, progress = FALSE)

population <- tibble(
  DISTRICT = str_trim(census$X2),
  POPULATION_2023 = parse_number(census$X5)
) %>%
  filter(!is.na(DISTRICT), DISTRICT != "", !is.na(POPULATION_2023), POPULATION_2023 > 0) %>%
  mutate(DISTRICT_KEY = normalize_district(DISTRICT)) %>%
  distinct(DISTRICT_KEY, .keep_all = TRUE)

# 2. 2023 mortality
mortality <- readr::read_csv(file.path(exports, "mortality2023_inec.csv"), skip = 1,
  col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE)

mortality <- mortality %>%
  rename(
    DISTRICT = matches("^Distrito"),
    DEATHS_2023 = matches("^Total$")
  ) %>%
  transmute(
    DISTRICT = str_trim(DISTRICT),
    DEATHS_2023 = parse_number(DEATHS_2023)
  ) %>%
  filter(!is.na(DISTRICT), DISTRICT != "", !is.na(DEATHS_2023)) %>%
  mutate(DISTRICT_KEY = normalize_district(DISTRICT)) %>%
  distinct(DISTRICT_KEY, .keep_all = TRUE)

# 3. Infrastructure density
infrastructure <- read_first_existing_csv(
  c("Panama_District_Infrastructure_Density.csv", "infrastructure_density.csv"),
  c("DISTRICT_NAME", "infrastructure_density")
)
if (is.null(infrastructure)) stop("Missing Panama_District_Infrastructure_Density.csv", call. = FALSE)
if ("DISTRICT_NAME" %in% names(infrastructure)) {
  infrastructure <- infrastructure %>% transmute(
    DISTRICT_KEY = normalize_district(DISTRICT_NAME),
    INFRASTRUCTURE_DENSITY = parse_number(infrastructure_density)
  )
} else stop("Infrastructure CSV does not contain DISTRICT_NAME/infrastructure_density", call. = FALSE)

# 4. Road density
roads <- read_first_existing_csv(
  c("Panama_District_Road_Density.csv", "road_density.csv"),
  c("Distrito", "road_density")
)
if (is.null(roads)) stop("Missing Panama_District_Road_Density.csv", call. = FALSE)
roads <- roads %>% transmute(
  DISTRICT_KEY = normalize_district(Distrito),
  ROAD_DENSITY = parse_number(road_density)
)

# 5. Optional predictor exports generated from notebooks
# Dominant land use
lulc <- read_first_existing_csv(
  c("Panama_Dominant_Landuse_by_District.csv", "panama_one_health_districts.csv"),
  c("DISTRICT", "DOMINANT_LANDUSE")
)
if (!is.null(lulc)) {
  if ("dominant_landuse" %in% names(lulc)) {
    lulc <- lulc %>% transmute(DISTRICT_KEY = normalize_district(Distrito), DOMINANT_LANDUSE = dominant_landuse)
  } else {
    lulc <- lulc %>% transmute(DISTRICT_KEY = normalize_district(DISTRICT), DOMINANT_LANDUSE = DOMINANT_LANDUSE)
  }
  lulc <- lulc %>% distinct(DISTRICT_KEY, .keep_all = TRUE)
}

# Evapotranspiration: choose change or trend if the CSV exists
aeti <- read_first_existing_csv(
  c("Panama_AETI_Change_by_District_2024_2025.csv", "panama_one_health_districts.csv"),
  c("DISTRICT", "AETI_CHANGE_MM")
)
if (!is.null(aeti)) {
  if ("AETI_CHANGE_2021_2023" %in% names(aeti)) {
    aeti <- aeti %>% transmute(DISTRICT_KEY = normalize_district(DISTRICT), AETI_CHANGE = parse_number(AETI_CHANGE_2021_2023))
  } else if ("AETI_CHANGE_MM" %in% names(aeti)) {
    aeti <- aeti %>% transmute(DISTRICT_KEY = normalize_district(DISTRICT), AETI_CHANGE = parse_number(AETI_CHANGE_MM))
  } else if ("AETI_TREND_2021_2023" %in% names(aeti)) {
    aeti <- aeti %>% transmute(DISTRICT_KEY = normalize_district(DISTRICT), AETI_CHANGE = parse_number(AETI_TREND_2021_2023))
  }
  aeti <- aeti %>% distinct(DISTRICT_KEY, .keep_all = TRUE)
}

# Health facilities: counts or health institutions
health <- read_first_existing_csv(
  c("Panama_Health_Institution_Counts.csv", "panama_one_health_districts.csv"),
  c("DISTRICT", "NUMBER_OF_HEALTH_INSTITUTIONS")
)
if (!is.null(health)) {
  if ("NUMBER_OF_HEALTH_INSTITUTIONS" %in% names(health)) {
    health <- health %>% transmute(DISTRICT_KEY = normalize_district(DISTRICT), HEALTH_FACILITY_COUNT = parse_number(NUMBER_OF_HEALTH_INSTITUTIONS))
  } else if ("HEALTH_FACILITY_COUNT" %in% names(health)) {
    health <- health %>% transmute(DISTRICT_KEY = normalize_district(DISTRICT), HEALTH_FACILITY_COUNT = parse_number(HEALTH_FACILITY_COUNT))
  }
  health <- health %>% distinct(DISTRICT_KEY, .keep_all = TRUE)
}

# 6. Assemble matched analysis data
analysis <- population %>%
  inner_join(mortality, by = "DISTRICT_KEY", suffix = c("", "")) %>%
  inner_join(infrastructure, by = "DISTRICT_KEY") %>%
  inner_join(roads, by = "DISTRICT_KEY")

if (!is.null(lulc)) analysis <- analysis %>% left_join(lulc, by = "DISTRICT_KEY")
if (!is.null(aeti)) analysis <- analysis %>% left_join(aeti, by = "DISTRICT_KEY")
if (!is.null(health)) analysis <- analysis %>% left_join(health, by = "DISTRICT_KEY")

analysis <- analysis %>%
  mutate(MORTALITY_PER_100K = DEATHS_2023 / POPULATION_2023 * 100000)

# Remove districts that require unknown/ambiguous province matching
analysis <- analysis %>% filter(!DISTRICT_KEY %in% c("SANTA FE"))

predictors <- c("INFRASTRUCTURE_DENSITY", "ROAD_DENSITY")
if (!is.null(lulc)) predictors <- c(predictors, "DOMINANT_LANDUSE")
if (!is.null(aeti)) predictors <- c(predictors, "AETI_CHANGE")
if (!is.null(health)) predictors <- c(predictors, "HEALTH_FACILITY_COUNT")

complete_variables <- c("MORTALITY_PER_100K", predictors)
analysis_complete <- analysis %>%
  filter(across(all_of(complete_variables), is.finite))

if (nrow(analysis_complete) < length(predictors) + 2) {
  stop(
    "Only ", nrow(analysis_complete), " complete districts are available for ",
    length(predictors), " predictors. Export the missing notebook CSVs first.",
    call. = FALSE
  )
}

formula_terms <- predictors
if ("DOMINANT_LANDUSE" %in% formula_terms) {
  formula_terms[formula_terms == "DOMINANT_LANDUSE"] <- "factor(DOMINANT_LANDUSE)"
}
regression_formula <- as.formula(paste("MORTALITY_PER_100K ~", paste(formula_terms, collapse = " + ")))
model <- lm(regression_formula, data = analysis_complete)

cat("\n=== Complete-case regression ===\n")
print(summary(model))

cat("\n=== Sequential/Type I ANOVA ===\n")
print(anova(model))

cat("\n=== Type II ANOVA ===\n")
print(car::Anova(model, type = 2))

write_csv(analysis_complete %>% arrange(DISTRICT), file.path(exports, "Panama_Complete_Mortality_Regression_Data_R.csv"))
write_csv(broom::tidy(model, conf.int = TRUE), file.path(exports, "Panama_Complete_Mortality_Coefficients_R.csv"))
write_csv(broom::tidy(car::Anova(model, type = 2)), file.path(exports, "Panama_Complete_Mortality_TypeII_ANOVA_R.csv"))

p <- ggplot(analysis_complete, aes(FITTED_VALUE <- fitted(model), MORTALITY_PER_100K)) +
  geom_point(size = 2.5, alpha = 0.8, color = "#2A6FBB") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray45") +
  labs(title = "Panama Population-Adjusted Mortality Regression",
       subtitle = paste0("n = ", nrow(analysis_complete), " | Adjusted R-squared = ", round(summary(model)$adj.r.squared, 3)),
       x = "Fitted mortality per 100,000",
       y = "Observed mortality per 100,000") +
  theme_minimal(base_size = 12)

ggsave(file.path(exports, "Panama_Complete_Mortality_Regression_R.png"), p,
       width = 8, height = 6, dpi = 300)

png(file.path(exports, "Panama_Complete_Mortality_Diagnostics_R.png"), 1200, 900, res = 150)
par(mfrow = c(2, 2)); plot(model); dev.off()

cat("\nOutputs saved in exports/\n")
