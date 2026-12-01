# =============================================================================
# Panama MINSA health-region crosswalk: complete, reconcile, validate
# -----------------------------------------------------------------------------
# What this does
#   1. Reads the crosswalk (health region x district/corregimiento allocations)
#   2. Reads the INEC 2023 district population reference (82 districts)
#   3. Fills any blank whole-district population from the INEC reference
#   4. Reconciles allocated vs INEC district totals (rule: |diff| <= 1%)
#   5. Runs structural checks (coverage, duplicates, positivity, national total)
#   6. Writes the final crosswalk, audit table and regional denominators
#   7. Reports whether the other regression inputs are present in exports/
#
# Run from the project root (the folder that contains exports/):
#   source("scripts/panama_crosswalk_validate.R")
# =============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(stringr)
  library(stringi)
  library(tidyr)
})

# ---- Config ------------------------------------------------------------------
exports_dir      <- "exports"
crosswalk_in     <- file.path(exports_dir, "Panama_Minsa_HealthRegion_Crosswalk_Completed.csv")
inec_ref_in      <- file.path(exports_dir, "Panama_INEC_2023_District_Population.csv")
tolerance_pct    <- 1          # script rule: no more than 1% difference
national_total   <- 4064780    # INEC 2023 Censos, Cuadro 1, TOTAL
n_inec_districts <- 82

out_crosswalk <- file.path(exports_dir, "Panama_Minsa_HealthRegion_Crosswalk_FINAL.csv")
out_audit     <- file.path(exports_dir, "Panama_Minsa_Crosswalk_District_Reconciliation_Audit.csv")
out_regional  <- file.path(exports_dir, "Panama_Minsa_HealthRegion_Population_2023.csv")

# ---- Helpers -----------------------------------------------------------------
# Normalise names for joining: drop INEC footnote markers like "(1)" or "(38)",
# drop the "(excluding Veracruz)" label, strip accents, lower-case, squish spaces.
# Joins must always use province + district because names repeat across
# provinces (e.g. Santa Fe in Darien and Veraguas).
norm_key <- function(x) {
  x |>
    str_replace_all("\\s*\\(excluding Veracruz\\)", "") |>
    str_replace_all("\\s*\\(\\d+\\)\\s*$", "") |>
    stri_trans_general("Latin-ASCII") |>
    str_to_lower() |>
    str_squish()
}

fail <- character()
note_fail <- function(msg) { fail <<- c(fail, msg); message("FAIL: ", msg) }

# ---- 1. Read inputs ----------------------------------------------------------
stopifnot(file.exists(crosswalk_in), file.exists(inec_ref_in))

xw <- read_csv(crosswalk_in, show_col_types = FALSE) |>
  rename_with(str_to_lower) |>
  mutate(
    prov_key = norm_key(province_or_comarca),
    dist_key = norm_key(district)
  )

inec <- read_csv(inec_ref_in, show_col_types = FALSE) |>
  mutate(
    prov_key = norm_key(province_or_comarca),
    dist_key = norm_key(district)
  ) |>
  select(prov_key, dist_key, inec_district = district,
         inec_province = province_or_comarca, inec_population_2023)

required_cols <- c("health_region", "province_or_comarca", "district",
                   "corregimiento_when_available", "population_2023",
                   "parent_district_population_2023",
                   "population_allocation_percentage")
missing_cols <- setdiff(required_cols, names(xw))
if (length(missing_cols)) stop("Crosswalk is missing columns: ", paste(missing_cols, collapse = ", "))

# Rows flagged as explanatory only (e.g. Cerro Azul) are excluded from sums.
if (!"count_in_population_totals" %in% names(xw)) xw$count_in_population_totals <- TRUE
xw <- xw |> mutate(count_in_population_totals = as.logical(count_in_population_totals))

# ---- 2. Fill blanks from the INEC reference ----------------------------------
# Only whole-district rows (100% allocation, no corregimiento) are auto-filled.
# Split districts must be allocated from corregimiento data, never guessed.
xw <- xw |>
  left_join(inec |> select(prov_key, dist_key, inec_population_2023),
            by = c("prov_key", "dist_key")) |>
  mutate(
    parent_district_population_2023 =
      coalesce(parent_district_population_2023, inec_population_2023),
    is_whole_district = is.na(corregimiento_when_available) &
      coalesce(population_allocation_percentage, NA_real_) == 100,
    population_2023 = if_else(
      is.na(population_2023) & is_whole_district & count_in_population_totals,
      round(parent_district_population_2023 * population_allocation_percentage / 100),
      population_2023
    )
  )

counted <- xw |> filter(count_in_population_totals)

# ---- 3. Structural checks ----------------------------------------------------
if (anyNA(counted$population_2023))
  note_fail(sprintf("%d counted rows still have blank population_2023: %s",
                    sum(is.na(counted$population_2023)),
                    paste(unique(counted$district[is.na(counted$population_2023)]), collapse = ", ")))

if (any(counted$population_2023 <= 0, na.rm = TRUE))
  note_fail("Some counted rows have non-positive population_2023.")

if (nrow(inec) != n_inec_districts)
  note_fail(sprintf("INEC reference has %d districts, expected %d.", nrow(inec), n_inec_districts))

if (sum(inec$inec_population_2023) != national_total)
  note_fail(sprintf("INEC reference sums to %s, expected %s.",
                    format(sum(inec$inec_population_2023), big.mark = ","),
                    format(national_total, big.mark = ",")))

dups <- counted |>
  count(prov_key, dist_key, corregimiento_when_available) |>
  filter(n > 1)
if (nrow(dups)) note_fail(sprintf("%d duplicated district/corregimiento rows.", nrow(dups)))

unmatched <- counted |> filter(is.na(inec_population_2023))
if (nrow(unmatched))
  note_fail(paste("Crosswalk districts with no INEC match:",
                  paste(unique(unmatched$district), collapse = ", ")))

# ---- 4. District reconciliation (<= 1%) --------------------------------------
audit <- inec |>
  left_join(
    counted |>
      group_by(prov_key, dist_key) |>
      summarise(
        health_region_count = n_distinct(health_region),
        rows_in_crosswalk   = n(),
        allocated_population_2023 = sum(population_2023, na.rm = TRUE),
        .groups = "drop"),
    by = c("prov_key", "dist_key")
  ) |>
  mutate(
    allocated_population_2023 = coalesce(allocated_population_2023, 0),
    difference_people  = allocated_population_2023 - inec_population_2023,
    difference_percent = 100 * difference_people / inec_population_2023,
    reconciliation_status = case_when(
      is.na(rows_in_crosswalk)                   ~ "NOT IN CROSSWALK",
      abs(difference_percent) <= tolerance_pct   ~ "PASS <=1%",
      TRUE                                       ~ "FAIL >1%"
    )
  ) |>
  arrange(inec_province, inec_district)

n_bad <- sum(audit$reconciliation_status != "PASS <=1%")
if (n_bad) note_fail(sprintf("%d of %d districts do not reconcile within %s%%.",
                             n_bad, nrow(audit), tolerance_pct))

if (abs(sum(counted$population_2023, na.rm = TRUE) - national_total) >
    national_total * tolerance_pct / 100)
  note_fail("Crosswalk total is more than 1% away from the INEC national total.")

# ---- 5. Regional denominators ------------------------------------------------
regional <- counted |>
  group_by(health_region) |>
  summarise(population_2023 = sum(population_2023, na.rm = TRUE),
            n_rows = n(), .groups = "drop") |>
  arrange(health_region)

# ---- 6. Write outputs (only the audit is written if validation failed) -------
audit_out <- audit |>
  transmute(province_or_comarca = inec_province, district = inec_district,
            health_region_count, rows_in_crosswalk,
            allocated_population_2023,
            inec_parent_district_population_2023 = inec_population_2023,
            difference_people, difference_percent, reconciliation_status)
write_csv(audit_out, out_audit)

if (length(fail) == 0) {
  xw |>
    select(-prov_key, -dist_key, -inec_population_2023, -is_whole_district) |>
    write_csv(out_crosswalk)
  write_csv(regional, out_regional)
  message("\nPASS: all ", nrow(audit), " districts reconcile; total = ",
          format(sum(regional$population_2023), big.mark = ","))
  message("Wrote: ", out_crosswalk, "\n       ", out_audit, "\n       ", out_regional)
} else {
  message("\nVALIDATION FAILED (", length(fail), " issue(s)). Final files were NOT written.",
          "\nSee ", out_audit, " for the district-level detail.")
}

# ---- 7. Provisional assignments that still need MINSA confirmation -----------
# Reconciling to INEC proves the NUMBERS add up. It does not prove a district
# belongs to the health region listed. Review these before final rates.
cat("\n--- Items to verify against MINSA surveillance geography ---\n")
xw |>
  filter(str_detect(coalesce(verification_status, ""), regex("provisional|confirm|no separate", TRUE)) |
         str_detect(health_region, "provisional") |
         !count_in_population_totals) |>
  distinct(health_region, province_or_comarca, district, corregimiento_when_available) |>
  print(n = 100)
# Known split / boundary cases:
#   * Arraijan: Veracruz -> Panama Metro, remainder -> Panama Oeste
#   * Cerro Azul sits inside 24 de Diciembre (Metro) but is a Panama Este
#     service area; no separate 2023 population, so it is not split out
#   * Embera comarca (Cemaco, Sambu) labelled provisionally under Darien
#   * Chepo district includes Madungandi and Torti; Pinogana includes Wargandi
#     -> confirm none of these are reported as a separate MINSA region

# ---- 8. Are the other regression inputs ready? -------------------------------
# Required columns for employment/predictors/income live in the repo scripts;
# edit the vectors below to match them. Presence is checked here, schema is not
# assumed.
inputs <- list(
  predictors = list(file = "Panama_District_Model_Predictors.csv",  must_have = c("province_or_comarca", "district")),
  employment = list(file = "Panama_District_Employment_2023.csv",   must_have = c("province_or_comarca", "district")),
  income     = list(file = "Panama_Regional_Income.csv",            must_have = c("health_region")),
  cases      = list(file = "Panama_Dengue_Malaria_Cases_by_HealthRegion.csv", must_have = c("health_region"))
)

cat("\n--- Downstream input check ---\n")
for (nm in names(inputs)) {
  path <- file.path(exports_dir, inputs[[nm]]$file)
  if (!file.exists(path)) {
    cat(sprintf("%-11s MISSING  %s\n", nm, path)); next
  }
  hdr  <- names(read_csv(path, n_max = 0, show_col_types = FALSE))
  miss <- setdiff(inputs[[nm]]$must_have, hdr)
  cat(sprintf("%-11s %s  %s\n", nm,
              if (length(miss)) paste("PRESENT, missing cols:", paste(miss, collapse = ", ")) else "OK",
              path))
}
# Income caveat: the existing income script models only 13 regions. Do not run
# an all-predictors model on 13 regions without penalisation or a reduced
# predictor set; and confirm the income geography matches MINSA regions
# (Panama Metro / Norte / Este are corregimiento-level splits of one district).
