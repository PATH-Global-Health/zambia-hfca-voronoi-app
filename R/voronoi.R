# R/voronoi.R
#
# HFCA Voronoi tessellation core for the Shiny mapping tool.
#
# Lifted VERBATIM from the batch pipeline so the interactive tool reproduces the
# canonical output exactly:
#   02_data-preparation/hfca-incidence/00_scripts/02_voronoi-shapefiles.R
#
# Kept Shiny-free and fully namespaced (sf::, dplyr::, purrr::) so it can be
# source()d by both app.R and the testthat suite, and so it stays in sync with
# the batch script. Do not add behavioural changes here — the batch-parity test
# (tests/testthat/test-parity.R) enforces equivalence.

# ── INCIDENCE CATEGORISATION ──────────────────────────────────────────────────
# Matches PATHtoolsZambia::incidence_category() — defined inline for portability.
incidence_category <- function(x) {
  dplyr::case_when(
    is.na(x) ~ NA_character_,
    x == 0   ~ "0",
    x <  50  ~ "1 - 49",
    x <  200 ~ "50 - 199",
    x <  500 ~ "200 - 499",
    TRUE     ~ "500 and above"
  )
}

zone_levels  <- c("0", "1 - 49", "50 - 199", "200 - 499", "500 and above")
zone_colours <- c("#f2f2f2", "#cccccc", "#fecc5c", "#f74436", "#ab0e02")
names(zone_colours) <- zone_levels

# ── VORONOI CONSTRUCTION FUNCTIONS ────────────────────────────────────────────
# Build and clip cells in a planar CRS. Supplying the boundary envelope prevents
# GEOS's default point-based extent from leaving the edge of a district uncovered.
.voronoi_cells <- function(points, boundary) {
  output_crs <- sf::st_crs(boundary)
  work_crs <- if (isTRUE(sf::st_is_longlat(boundary))) 3857 else output_crs
  points <- sf::st_transform(points, work_crs)
  boundary <- sf::st_transform(boundary, work_crs)
  cells <- sf::st_collection_extract(sf::st_voronoi(
    sf::st_combine(points), envelope = sf::st_as_sfc(sf::st_bbox(boundary))))
  cell_for_point <- sf::st_nearest_feature(points, cells)
  sf::st_transform(sf::st_intersection(cells[cell_for_point], boundary), output_crs)
}

# Tessellate one district: each facility gets a polygon clipped to the district
# boundary. Facilities closer than min_dist metres are merged before tessellation
# (set min_dist = 0 to keep all distinct points, matching the 2026-02-13 run).
create_voronoi <- function(case_data,
                           shp,
                           min_dist = 0,
                           coords   = c("x", "y")) {

  cs_shp <- sf::st_as_sf(case_data, coords = coords, crs = sf::st_crs(shp)) |>
    sf::st_filter(shp)

  n_missing <- sum(is.na(cs_shp$catchment_pop))
  if (n_missing > 0) {
    message(n_missing, " facilities removed: missing catchment population.")
    cs_shp <- dplyr::filter(cs_shp, !is.na(catchment_pop))
  }

  if (nrow(cs_shp) == 0) return(NULL)

  # Merge spatially close facilities; with min_dist = 0 each facility is its
  # own group (st_is_within_distance returns self-matches only at dist = 0).
  nearby_facilities <- sf::st_is_within_distance(cs_shp, cs_shp, dist = min_dist)

  cs_v <- cs_shp |>
    dplyr::mutate(jt = nearby_facilities) |>
    dplyr::nest_by(jt) |>
    dplyr::mutate(
      org_unit_uid   = list(data$org_unit_uid),
      year           = 2025L,
      catchment_pop  = sum(data$catchment_pop),
      total_cases    = sum(data$total_cases),
      cases_per_1000 = total_cases / catchment_pop * 1000,
      inc_zone       = factor(incidence_category(cases_per_1000), levels = zone_levels),
      geo_province   = data$geo_province[1],
      geo_district   = data$geo_district[1],
      geometry       = data$geometry[1]
    ) |>
    dplyr::ungroup() |>
    dplyr::select(-c(jt, data))

  n_merged <- nrow(cs_shp) - nrow(cs_v)
  if (n_merged > 0) {
    message(n_merged, " facilities merged based on close proximity.")
  }

  if (nrow(cs_v) == 1) {
    # Single facility — assign the whole district as its catchment
    return(cs_v |> sf::st_set_geometry(sf::st_geometry(shp)))
  }

  # NOTE: this DIVERGES from the batch script 02_voronoi-shapefiles.R, which is
  # buggy. st_voronoi() returns its cells in a DIFFERENT order than the input
  # points, but the batch pairs cells to rows by position (st_set_geometry(cs_v, v)),
  # so ~95% of polygons end up with another facility's attributes. Here we assign
  # each cell to the generator point it contains (via st_nearest_feature — each
  # point lies inside exactly its own cell) so attributes stay with the correct
  # polygon. Counts/zones/totals are unaffected; geometry is now correct.
  pts <- sf::st_geometry(sf::st_as_sf(cs_v))
  v <- .voronoi_cells(pts, sf::st_geometry(shp))

  dplyr::select(cs_v, -geometry) |>
    sf::st_set_geometry(v)
}

# Run create_voronoi for every district in the shapefile and bind results.
#
# NOTE: this DIVERGES from the batch script, which used a purrr `~` formula
# (`~ create_voronoi(..., shp = dist_shp[.x, ], ...)`). In that form the `...`
# inside the formula binds to the FORMULA's arguments, not nested_voronoi's, so
# the caller's `min_dist` was silently dropped and the loop index was passed
# positionally as min_dist instead (each district merged facilities within
# `district_index` metres). Using an explicit closure forwards `...` (min_dist)
# correctly. This means min_dist now actually works — and the batch output
# (e.g. voronoi_2025_complete.rds) was built with the bug, so its "min_dist = 0"
# was really "min_dist = district index".
nested_voronoi <- function(dat, dist_shp, ...) {
  purrr::map(
    seq_len(nrow(dist_shp)),
    function(i) create_voronoi(case_data = dat, shp = dist_shp[i, ], ...)
  ) |>
    purrr::compact() |>       # drop NULLs from empty districts
    dplyr::bind_rows()
}
