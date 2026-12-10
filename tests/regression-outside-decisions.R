# Regression check: per-facility outside-boundary decisions override the global
# snap setting without allowing an unchanged outside point into tessellation.

suppressPackageStartupMessages({
  library(dplyr)
  library(sf)
  library(shiny)
})

source("R/admin_checks.R")
source("R/validate_upload.R")
source("R/example_template.R")
source("R/mod_upload.R")

square <- sf::st_polygon(list(rbind(
  c(28, -15), c(29, -15), c(29, -14), c(28, -14), c(28, -15)
)))
districts <- sf::st_sf(
  province = "P1", district = "D1",
  geometry = sf::st_sfc(square, crs = 4326)
)
boundary_bundle <- list(districts = districts)
facilities <- tibble::tibble(
  org_unit_uid = c("inside", "outside"),
  name = c("Inside", "Outside"),
  lon = c(28.5, 27), lat = c(-14.5, -14.5),
  total_cases = c(10, 20), catchment_pop = c(1000, 2000),
  province = "P1", district = "D1"
)

facilities$.outside_action <- c(NA, "snap")
snapped <- run_upload_qa(facilities, boundary_bundle, opts = list(enable_snap = FALSE))
stopifnot(
  setequal(snapped$facilities$org_unit_uid, c("inside", "outside")),
  snapped$cleaning_review$snapped_inside_admin[
    snapped$cleaning_review$org_unit_uid == "outside"
  ]
)

facilities$.outside_action <- c(NA, "exclude")
excluded <- run_upload_qa(
  facilities, boundary_bundle,
  opts = list(enable_snap = TRUE, snap_distance_m = 2e5)
)
stopifnot(
  identical(excluded$facilities$org_unit_uid, "inside"),
  identical(
    excluded$cleaning_review$outside_action[
      excluded$cleaning_review$org_unit_uid == "outside"
    ],
    "exclude"
  )
)

tmp <- tempfile(fileext = ".csv")
readr::write_csv(dplyr::select(facilities, -dplyr::any_of(".outside_action")), tmp)
shiny::testServer(mod_upload_server,
                  args = list(boundaries = reactive(boundary_bundle)), {
  session$setInputs(file = list(datapath = tmp, name = "facilities.csv"))
  mapped_fields <- intersect(canonical_fields(), names(facilities))
  do.call(session$setInputs, stats::setNames(
    as.list(mapped_fields), paste0("map_", mapped_fields)
  ))
  session$setInputs(enable_snap = FALSE, snap_distance_m = 2000,
                    proximity_threshold_m = 100, enable_exact_merge = FALSE,
                    confirm = 1)

  review_html <- as.character(output$outside_review)
  if (!any(grepl("Review facilities outside boundaries", review_html, fixed = TRUE))) {
    stop("Outside review card did not render")
  }
  session$setInputs(outside_action_2 = "snap", apply_outside_actions = 1)
  reviewed <- session$returned()
  if (!identical(
    reviewed$cleaning_review$outside_action_override[
      reviewed$cleaning_review$.row_id == 2
    ], "snap"
  )) stop("UI did not store the per-row override")
  if (!"outside" %in% reviewed$facilities$org_unit_uid) {
    stop("UI did not retain the explicitly snapped facility")
  }
})

message("Per-facility outside-boundary decisions: OK")
