suppressPackageStartupMessages({
  library(shiny)
  library(sf)
  library(dplyr)
})

for (file in c(
  "R/voronoi.R", "R/load_boundaries.R", "R/admin_checks.R",
  "R/validate_upload.R", "R/example_template.R", "R/recovery.R",
  "R/make_map.R", "R/mod_upload.R"
)) source(file)

data <- make_example_template()
settings <- list(
  qa = list(enable_snap = TRUE, snap_distance_m = 3000,
            proximity_threshold_m = 200, enable_exact_merge = TRUE),
  scope = list(level = "province", selected = "Lusaka", data_only = TRUE),
  tessellation = list(min_dist = 50, clip = "selection",
                      view_mode = "interactive", show_facilities = TRUE)
)
now <- as.POSIXct("2026-07-31 12:00:00", tz = "UTC")
payload <- make_recovery_payload(data, settings, now)
restored <- parse_recovery_payload(payload, now + 60)
incomplete <- payload
incomplete$row_count <- incomplete$row_count + 1

stopifnot(
  is.character(payload$data_json),
  identical(restored$data$org_unit_uid, data$org_unit_uid),
  identical(restored$data$total_cases, data$total_cases),
  identical(restored$settings, normalize_recovery_settings(settings)),
  inherits(try(parse_recovery_payload(payload, now + 8 * 24 * 60 * 60),
               silent = TRUE), "try-error"),
  inherits(try(parse_recovery_payload(incomplete, now), silent = TRUE), "try-error")
)

reviewed <- data
reviewed$.outside_action <- NA_character_
reviewed$.outside_action[1] <- "exclude"
restored_reviewed <- parse_recovery_payload(
  make_recovery_payload(reviewed, settings, now), now + 60
)
stopifnot(identical(restored_reviewed$data$.outside_action,
                    reviewed$.outside_action))

boundaries <- load_boundaries()
restored_input <- reactiveVal(NULL)
testServer(
  mod_upload_server,
  args = list(boundaries = reactive(boundaries), restored_data = restored_input),
  {
    session$setInputs(enable_snap = FALSE, snap_distance_m = 2000,
                      proximity_threshold_m = 100, enable_exact_merge = FALSE)
    restored_input(data)
    session$flushReact()
    result <- session$returned()
    stopifnot(
      !is.null(result),
      result$summary$n[result$summary$metric == "total_uploaded"] == nrow(data),
      identical(result$mapped_input$org_unit_uid, data$org_unit_uid)
    )
  }
)

message("Session recovery regression passed.")
