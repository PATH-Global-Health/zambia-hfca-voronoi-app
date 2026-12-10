# Browser-local recovery for the bundled Zambia workflow.

RECOVERY_VERSION <- 1L
RECOVERY_MAX_AGE_DAYS <- 7

.recovery_choice <- function(x, choices, default) {
  x <- as.character(unlist(x, use.names = FALSE))[1]
  if (length(x) && !is.na(x) && x %in% choices) x else default
}

.recovery_number <- function(x, default) {
  x <- suppressWarnings(as.numeric(unlist(x, use.names = FALSE))[1])
  if (length(x) && is.finite(x) && x >= 0) x else default
}

.recovery_flag <- function(x, default = FALSE) {
  x <- unlist(x, use.names = FALSE)[1]
  if (length(x) && !is.na(x)) isTRUE(as.logical(x)) else default
}

normalize_recovery_settings <- function(x) {
  x <- if (is.list(x)) x else list()
  qa <- if (is.list(x$qa)) x$qa else list()
  scope <- if (is.list(x$scope)) x$scope else list()
  tess <- if (is.list(x$tessellation)) x$tessellation else list()
  level <- .recovery_choice(scope$level,
                            c("country", "province", "district"), "country")

  list(
    qa = list(
      enable_snap = .recovery_flag(qa$enable_snap),
      snap_distance_m = .recovery_number(qa$snap_distance_m, 2000),
      proximity_threshold_m = .recovery_number(qa$proximity_threshold_m, 100),
      enable_exact_merge = .recovery_flag(qa$enable_exact_merge)
    ),
    scope = list(
      level = level,
      selected = if (level == "country") character(0) else
        utils::head(as.character(unlist(scope$selected, use.names = FALSE)), 200),
      data_only = .recovery_flag(scope$data_only)
    ),
    tessellation = list(
      min_dist = .recovery_number(tess$min_dist, 0),
      clip = .recovery_choice(tess$clip, c("district", "selection"), "district"),
      view_mode = .recovery_choice(tess$view_mode,
                                   c("static", "interactive"), "static"),
      show_facilities = .recovery_flag(tess$show_facilities)
    )
  )
}

make_recovery_payload <- function(mapped_data, settings, now = Sys.time()) {
  stopifnot(is.data.frame(mapped_data), nrow(mapped_data) > 0)
  list(
    version = RECOVERY_VERSION,
    created_at = format(now, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    row_count = nrow(mapped_data),
    boundary_source = "bundled",
    data_json = as.character(jsonlite::toJSON(
      mapped_data, dataframe = "rows", na = "null",
      auto_unbox = TRUE, digits = NA
    )),
    settings = normalize_recovery_settings(settings)
  )
}

parse_recovery_payload <- function(payload, now = Sys.time()) {
  if (!is.list(payload) || !identical(as.integer(payload$version), RECOVERY_VERSION) ||
      !identical(as.character(payload$boundary_source), "bundled")) {
    stop("This saved session is not compatible with the current app.")
  }

  created_at <- as.character(payload$created_at)
  if (length(created_at) != 1 || is.na(created_at))
    stop("This saved session has no valid timestamp.")
  created <- as.POSIXct(created_at,
                        format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  age <- as.numeric(difftime(now, created, units = "days"))
  if (length(created) != 1 || is.na(created) ||
      age < -1 / 24 || age > RECOVERY_MAX_AGE_DAYS) {
    stop("This saved session has expired.")
  }

  data_json <- as.character(payload$data_json)
  if (length(data_json) != 1 || is.na(data_json) ||
      nchar(data_json, type = "bytes") > 30 * 1024^2) {
    stop("The saved facility data is invalid or too large.")
  }
  data <- tryCatch(
    jsonlite::fromJSON(data_json, simplifyDataFrame = TRUE),
    error = function(e) stop("The saved facility data cannot be read.")
  )
  if (!is.data.frame(data) || nrow(data) < 1 ||
      !all(required_fields() %in% names(data)) ||
      !identical(nrow(data), as.integer(payload$row_count))) {
    stop("The saved facility data is incomplete.")
  }

  fields <- intersect(canonical_fields(), names(data))
  mapped <- apply_mapping(data, stats::setNames(fields, fields))
  if (!mapped$ok) stop(paste(mapped$errors, collapse = " "))
  # Keep reviewed outside-boundary decisions; run_upload_qa() validates values.
  if (".outside_action" %in% names(data)) {
    mapped$data$.outside_action <- as.character(data$.outside_action)
  }

  list(data = mapped$data,
       settings = normalize_recovery_settings(payload$settings),
       created_at = created)
}

recovery_controls_ui <- function(meta) {
  if (!is.list(meta) || !isTRUE(meta$available)) {
    return(tags$p(
      class = "step-help",
      "With bundled Zambia boundaries, recovery turns on after quality checks and stays in this browser for 7 days."
    ))
  }
  saved <- as.POSIXct(as.character(meta$created_at),
                      format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  when <- if (is.na(saved)) "recently" else format(saved, "%d %b %Y, %H:%M UTC", tz = "UTC")
  div(
    class = "alert alert-info",
    tags$strong("Saved session available"),
    tags$p(sprintf("%s facilities · saved %s", format(meta$row_count, big.mark = ","), when)),
    actionButton("recovery_restore_button", "Restore saved session", class = "btn-primary btn-sm"),
    actionButton("recovery_clear_button", "Clear", class = "btn-outline-secondary btn-sm")
  )
}
