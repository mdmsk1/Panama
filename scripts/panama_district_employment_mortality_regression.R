# Compatibility wrapper: mortality and employment are now separate scripts.
# Run the mortality model with:
#   Rscript scripts/panama_district_mortality_regression.R
# Run the INEC employment model with:
#   Rscript scripts/panama_district_employment_regression.R
# Run district median household income model with:
#   Rscript scripts/panama_district_income_regression.R
source(file.path("scripts", "panama_district_mortality_regression.R"), local = FALSE)
