# R/make_exports.R
#
# Output writers for the download module (§6). Pure + namespaced so they can be
# unit-tested. Two audit tiers (confirmed with Justin):
#   * the PIPELINE RDS matches voronoi_2025_complete.rds EXACTLY (drop-in);
#   * polygon-level audit (merge flag) rides on the GeoPackage + summary CSV;
#   * facility-level audit (snapped_inside_admin, distance_moved_m) lives in the
#     cleaning-review CSV from the upload module.
# An optional ANNOTATED RDS keeps the audit columns for users who want one object.

# Exact column order/types of voronoi_2025_complete.rds.
PIPELINE_RDS_COLS <- c("org_unit_uid", "year", "catchment_pop", "total_cases",
                       "facility_cases", "community_cases", "cases_per_1000",
                       "inc_zone", "geo_province", "geo_district")

# Ensure the active geometry column is named "geometry" (matches the reference).
.standardize_geometry <- function(v) {
  gc <- attr(v, "sf_column")
  if (!identical(gc, "geometry")) {
    names(v)[names(v) == gc] <- "geometry"
    v <- sf::st_set_geometry(v, "geometry")
  }
  v
}

# Pipeline-compatible RDS: exactly the voronoi_2025_complete.rds schema.
export_pipeline_rds <- function(v_result, path) {
  v <- .standardize_geometry(v_result)
  v[setdiff(PIPELINE_RDS_COLS, names(v))] <- NA_real_
  v <- v[, c(PIPELINE_RDS_COLS, "geometry")]      # geometry sticky/last
  saveRDS(v, path)
  invisible(path)
}

# Annotated RDS: pipeline schema plus the polygon-level merge audit columns.
export_annotated_rds <- function(v_result, path) {
  v <- .standardize_geometry(v_result)
  v[setdiff(PIPELINE_RDS_COLS, names(v))] <- NA_real_
  audit <- intersect(c("n_facilities_merged", "retained_org_unit_uid",
                       "merged_org_unit_uids", "merge_note"), names(v))
  v <- v[, c(PIPELINE_RDS_COLS, audit, "geometry")]
  saveRDS(v, path)
  invisible(path)
}

# OGR (GeoPackage/Shapefile) can't store the org_unit_uid list-column or a factor
# cleanly, so flatten the uids to a string and inc_zone to character. Keeps the
# polygon merge-flag columns.
.flatten_for_ogr <- function(v_result) {
  v <- .standardize_geometry(v_result)
  v$org_unit_uids <- vapply(v$org_unit_uid,
                            function(u) paste(u, collapse = " | "), character(1))
  v$org_unit_uid <- NULL
  if (is.factor(v$inc_zone)) v$inc_zone <- as.character(v$inc_zone)
  v
}

export_geopackage <- function(v_result, path) {
  suppressWarnings(
    sf::st_write(.flatten_for_ogr(v_result), path, delete_dsn = TRUE, quiet = TRUE)
  )
  invisible(path)
}

# GeoJSON also carries the facility point coordinates (facility_lon/facility_lat,
# the retained anchor's coords) so facility locations are recoverable from it.
export_geojson <- function(v_result, path, facilities = NULL) {
  v <- .flatten_for_ogr(v_result)
  if (!is.null(facilities) && all(c("org_unit_uid", "lon", "lat") %in% names(facilities))) {
    key <- if ("retained_org_unit_uid" %in% names(v)) v$retained_org_unit_uid
           else sub(" .*", "", v$org_unit_uids)   # first id
    v$facility_lon <- unname(stats::setNames(facilities$lon, facilities$org_unit_uid)[key])
    v$facility_lat <- unname(stats::setNames(facilities$lat, facilities$org_unit_uid)[key])
  }
  suppressWarnings(
    sf::st_write(v, path, driver = "GeoJSON", delete_dsn = TRUE, quiet = TRUE)
  )
  invisible(path)
}

# Write a Shapefile to a temp dir and zip the .shp/.shx/.dbf/.prj set into `path`.
export_shapefile_zip <- function(v_result, path) {
  tmp <- file.path(tempdir(), paste0("hfca_shp_", as.integer(stats::runif(1, 1, 1e8))))
  dir.create(tmp, showWarnings = FALSE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  shp <- file.path(tmp, "hfca_voronoi.shp")
  suppressWarnings(
    sf::st_write(.flatten_for_ogr(v_result), shp, delete_dsn = TRUE, quiet = TRUE)
  )
  parts <- list.files(tmp, pattern = "^hfca_voronoi\\.", full.names = TRUE)
  utils::zip(zipfile = path, files = parts, flags = "-jq")  # -j: junk paths
  invisible(path)
}

# Per-HFCA summary CSV (polygon-level, incl. merge flag).
export_summary_csv <- function(v_result, path) {
  readr::write_csv(hfca_summary_table(v_result), path)
  invisible(path)
}

# Map image via ggsave (PNG or PDF).
export_map <- function(plot, path, format = c("png", "pdf"),
                       width = 12, height = 10, dpi = 300) {
  format <- match.arg(format)
  ggplot2::ggsave(path, plot = plot, device = format,
                  width = width, height = height, dpi = dpi, bg = "white")
  invisible(path)
}

# ── filenames ─────────────────────────────────────────────────────────────────
# Scope -> short slug for filenames.
scope_slug <- function(scope) {
  if (is.null(scope) || identical(scope$level, "country")) return("zambia")
  sel <- scope$selected
  if (length(sel) == 0) return(scope$level)
  if (length(sel) <= 2) {
    paste(tolower(gsub("[^A-Za-z0-9]+", "-", sel)), collapse = "_")
  } else {
    paste0(length(sel), "-", scope$level, "s")
  }
}

build_filename <- function(prefix, scope, ext) {
  paste0(prefix, "_", scope_slug(scope), "_",
         format(Sys.Date(), "%Y%m%d"), ".", ext)
}
