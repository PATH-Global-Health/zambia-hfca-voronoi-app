# R/load_boundaries.R
#
# Read the bundled, simplified Zambia boundaries (produced by
# data-raw/prepare_boundaries.R) and filter them to a chosen geographic scope.
#
# Bundled files (WGS84). Columns use the canonical admin names province/district.
#   inst/extdata/zambia_districts.gpkg  (layer "districts": province, district)
#   inst/extdata/zambia_provinces.gpkg  (layer "provinces": province)
#
# District names are globally unique across Zambia (116/116), so district-level
# scope can key on district directly. Shiny-free and namespaced so it can be
# source()d by app.R and tested independently.

# Default location of the bundled boundaries, relative to the app working dir.
.boundaries_dir <- function() file.path("inst", "extdata")

# Load both layers. Returns list(districts = <sf>, provinces = <sf>), both WGS84.
load_boundaries <- function(extdata_dir = .boundaries_dir()) {
  dist_path <- file.path(extdata_dir, "zambia_districts.gpkg")
  prov_path <- file.path(extdata_dir, "zambia_provinces.gpkg")

  if (!file.exists(dist_path)) {
    stop("Bundled districts not found: ", dist_path,
         "\nRun data-raw/prepare_boundaries.R first.")
  }
  if (!file.exists(prov_path)) {
    stop("Bundled provinces not found: ", prov_path,
         "\nRun data-raw/prepare_boundaries.R first.")
  }

  districts <- sf::st_read(dist_path, layer = "districts", quiet = TRUE)
  provinces <- sf::st_read(prov_path, layer = "provinces", quiet = TRUE)

  list(districts = districts, provinces = provinces)
}

# Choices for a province selectInput: sorted province names.
province_choices <- function(boundaries) {
  sort(unique(boundaries$districts$province))
}

# Choices for a district selectInput, optionally restricted to one or more
# provinces. Returns a named list (province -> districts) suitable for a grouped
# selectInput, or a flat sorted vector when no province filter is supplied.
district_choices <- function(boundaries, provinces = NULL) {
  d <- sf::st_drop_geometry(boundaries$districts)
  if (!is.null(provinces) && length(provinces) > 0) {
    d <- d[d$province %in% provinces, , drop = FALSE]
  }
  d <- d[order(d$province, d$district), , drop = FALSE]
  split(d$district, d$province)
}

# Filter boundaries to a geographic scope.
#
#   level    : "country", "province", or "district"
#   selected : province names (level "province") or district names
#              (level "district"); ignored for "country"
#
# Returns list(districts = <sf>, provinces = <sf>) where `districts` is the set
# to tessellate over and `provinces` is the province polygons within scope for
# the map outline. Errors loudly on an empty or unknown selection.
filter_boundaries <- function(boundaries,
                              level = c("country", "province", "district"),
                              selected = character(0)) {
  level <- match.arg(level)
  districts <- boundaries$districts
  provinces <- boundaries$provinces

  if (level == "country") {
    return(list(districts = districts, provinces = provinces))
  }

  selected <- selected[!is.na(selected) & nzchar(selected)]
  if (length(selected) == 0) {
    stop("No ", level, " selected for scope filtering.")
  }

  if (level == "province") {
    unknown <- setdiff(selected, districts$province)
    if (length(unknown) > 0) {
      stop("Unknown province(s): ", paste(unknown, collapse = ", "))
    }
    d <- districts[districts$province %in% selected, , drop = FALSE]
    p <- provinces[provinces$province %in% selected, , drop = FALSE]
    return(list(districts = d, provinces = p))
  }

  # level == "district": only the selected district boundaries, no province
  # outline (maps skip an empty province layer).
  unknown <- setdiff(selected, districts$district)
  if (length(unknown) > 0) {
    stop("Unknown district(s): ", paste(unknown, collapse = ", "))
  }
  d <- districts[districts$district %in% selected, , drop = FALSE]
  list(districts = d, provinces = provinces[0, , drop = FALSE])
}

# Narrow a filter_boundaries() result to the districts (and their provinces) that
# actually contain uploaded facilities. `facilities` must carry `district`.
restrict_to_data <- function(fb, facilities) {
  data_districts <- unique(facilities$district)
  d <- fb$districts[fb$districts$district %in% data_districts, , drop = FALSE]
  p <- fb$provinces[fb$provinces$province %in% unique(d$province), , drop = FALSE]
  list(districts = d, provinces = p)
}
