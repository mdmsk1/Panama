#!/usr/bin/env Rscript
# Panama district AETI change for 2024-2025, translated from
# exports/Evapotranspiration_change.ipynb.
# Run from the repository root with: Rscript scripts/panama_evapotranspiration_change.R
# Requires access to the Earth Engine asset:
# projects/deforestation-panama/assets/Districts

packages <- c("rgee", "sf", "dplyr", "readr")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  stop("Install R packages: ", paste(missing, collapse = ", "), call. = FALSE)
}
invisible(lapply(packages, library, character.only = TRUE))

exports <- file.path(getwd(), "exports")
if (!dir.exists(exports)) {
  stop("Run from the repository root; exports/ not found.", call. = FALSE)
}

# Authenticate on first run, then initialize the Earth Engine session.
rgee::ee_Initialize()

years <- c(2024L, 2025L)
panama_geom <- ee$FeatureCollection("FAO/GAUL/2015/level0")$
  filter(ee$Filter$eq("ADM0_NAME", "Panama"))$
  geometry()

districts <- ee$FeatureCollection("projects/deforestation-panama/assets/Districts")
wapor_aeti <- ee$ImageCollection("FAO/WAPOR/3/L1_AETI_D")$
  filterDate("2024-01-01", "2026-01-01")$
  filterBounds(panama_geom)$
  select("L1-AETI-D")

calculate_yearly_aeti <- function(year) {
  year <- as.integer(year)
  start <- ee$Date$fromYMD(year, 1, 1)
  end <- ee$Date$fromYMD(year + 1L, 1, 1)
  collection <- wapor_aeti$filterDate(start, end)

  # WaPOR observations are dekadal. Convert each observation's scaled rate
  # to its contribution in mm by multiplying by the dekad's number of days.
  convert_to_mm <- function(image) {
    image <- ee$Image(image)$toFloat()
    date <- ee$Date(image$get("system:time_start"))
    day <- date$get("day")
    month_end <- ee$Date$fromYMD(date$get("year"), date$get("month"), 1)$
      advance(1, "month")

    days <- ee$Number(ee$Algorithms$If(
      day$lte(10),
      10,
      ee$Algorithms$If(day$lte(20), 10, month_end$difference(date, "day"))
    ))

    image$
      multiply(0.1)$
      multiply(days)$
      toFloat()$
      copyProperties(image, list("system:time_start"))
  }

  collection$
    map(convert_to_mm)$
    sum()$
    toFloat()$
    rename(paste0("aeti_", year))
}

annual_images <- lapply(years, calculate_yearly_aeti)
yearly_aeti <- ee$Image$cat(annual_images)

district_aeti <- yearly_aeti$reduceRegions(
  collection = districts,
  reducer = ee$Reducer$mean(),
  scale = 326.13,
  tileScale = 4
)$select(list("Distrito", "aeti_2024", "aeti_2025"))

# Convert the small district-level FeatureCollection to a local sf object.
district_sf <- rgee::ee_as_sf(district_aeti, via = "getInfo")
required_columns <- c("Distrito", "aeti_2024", "aeti_2025")
missing_columns <- setdiff(required_columns, names(district_sf))
if (length(missing_columns)) {
  stop("Earth Engine result is missing expected fields: ",
       paste(missing_columns, collapse = ", "), call. = FALSE)
}

result <- district_sf |>
  sf::st_drop_geometry() |>
  dplyr::transmute(
    DISTRICT = as.character(.data$Distrito),
    AETI_2024_MM = round(as.numeric(.data$aeti_2024), 2),
    AETI_2025_MM = round(as.numeric(.data$aeti_2025), 2),
    AETI_CHANGE_MM = dplyr::if_else(
      !is.na(.data$aeti_2024) & !is.na(.data$aeti_2025),
      round(as.numeric(.data$aeti_2025) - as.numeric(.data$aeti_2024), 2),
      NA_real_
    )
  ) |>
  dplyr::arrange(.data$DISTRICT)

output_path <- file.path(exports, "Panama_AETI_Change_by_District_2024_2025.csv")
readr::write_csv(result, output_path, na = "")
print(result)
message("Wrote ", output_path)
