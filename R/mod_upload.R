# R/mod_upload.R
#
# Shiny module: upload -> column mapping -> three-tier QA -> review tables.
# Wraps the pure engine in R/validate_upload.R + R/admin_checks.R. The server
# returns a reactive holding the run_upload_qa() result (or NULL) for the parent
# app to consume in later phases (scope, tessellation, downloads).

# Read an uploaded CSV/XLSX as all-character (mapping/coercion happen later).
parse_upload <- function(path, ext = tools::file_ext(path)) {
  ext <- tolower(ext)
  if (ext == "csv") {
    readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()),
                    progress = FALSE, show_col_types = FALSE)
  } else if (ext %in% c("xlsx", "xls")) {
    readxl::read_excel(path, col_types = "text")
  } else {
    stop("Unsupported file type: '", ext, "'. Upload a .csv or .xlsx file.")
  }
}

# First few non-NA values of a column, for the mapping preview.
.preview_values <- function(raw, col, n = 3) {
  if (is.null(col) || !nzchar(col) || !col %in% names(raw)) return("—")
  v <- raw[[col]]
  v <- v[!is.na(v) & nzchar(trimws(as.character(v)))]
  if (!length(v)) return("—")
  paste(utils::head(v, n), collapse = ", ")
}

# ── UI ────────────────────────────────────────────────────────────────────────
# Split into the input controls (sidebar) and the review outputs (main area).
mod_upload_input_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fileInput(ns("file"), "Upload facility list (.csv or .xlsx)",
              accept = c(".csv", ".xlsx", ".xls")),
    downloadLink(ns("template"), "Download example template (.csv)"),
    tags$hr(),
    uiOutput(ns("mapper")),
    uiOutput(ns("qa_options"))
  )
}

mod_upload_review_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("warnings")),
    uiOutput(ns("summary_card")),
    uiOutput(ns("outside_review")),
    uiOutput(ns("facility_map_card")),
    uiOutput(ns("review_panel"))
  )
}

# ── Server ────────────────────────────────────────────────────────────────────
# boundaries: a reactive returning list(districts, provinces) (bundled or uploaded).
mod_upload_server <- function(id, boundaries, restored_data = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    if (is.null(restored_data)) restored_data <- reactive(NULL)

    output$template <- downloadHandler(
      filename = function() "hfca_example_facilities.csv",
      content  = function(file) readr::write_csv(make_example_template(), file)
    )

    uploaded_raw <- reactive({
      if (is.null(input$file)) return(NULL)
      tryCatch(
        parse_upload(input$file$datapath, tools::file_ext(input$file$name)),
        error = function(e) {
          showNotification(conditionMessage(e), type = "error", duration = NULL)
          NULL
        }
      )
    })
    raw <- reactive({
      uploaded <- uploaded_raw()
      if (!is.null(uploaded)) uploaded else restored_data()
    })

    detected <- reactive({ req(raw()); detect_columns(names(raw())) })

    # ── column-mapping widget ────────────────────────────────────────────────
    output$mapper <- renderUI({
      req(raw())
      cols <- names(raw())
      det  <- detected()
      field_row <- function(field) {
        spec <- CANONICAL_SCHEMA[[field]]
        none_label <- if (spec$required) "— select —" else "— none —"
        choices <- c(stats::setNames("", none_label), stats::setNames(cols, cols))
        sel <- det$matched_header[det$canonical == field]
        sel <- if (is.na(sel)) "" else sel
        label <- paste0(field, if (spec$required) " *" else " (optional)")
        column(12, selectInput(ns(paste0("map_", field)), label,
                               choices = choices, selected = sel, width = "100%"))
      }
      tagList(
        tags$h4("Match your columns"),
        tags$p(tags$small("Required fields are marked *. Headers were auto-detected ",
                          "from your file; review and adjust below.")),
        lapply(canonical_fields(), field_row),
        uiOutput(ns("mapping_review")),
        actionButton(ns("confirm"), "Confirm mapping & run checks",
                     class = "btn-primary")
      )
    })

    cur_mapping <- reactive({
      req(raw())
      vals <- vapply(canonical_fields(),
                     function(f) {
                       v <- input[[paste0("map_", f)]]
                       if (is.null(v)) "" else v
                     }, character(1))
      stats::setNames(vals, canonical_fields())
    })

    # Live status + preview + validity message.
    mapping_validity <- reactive({
      m <- cur_mapping()
      mapped <- m[nzchar(m)]
      missing_req <- setdiff(required_fields(), names(mapped))
      dups <- unique(mapped[duplicated(mapped)])
      list(missing_req = missing_req, dups = dups,
           ok = length(missing_req) == 0 && length(dups) == 0)
    })

    output$mapping_review <- renderUI({
      req(raw())
      m <- cur_mapping(); r <- raw()
      rows <- lapply(canonical_fields(), function(f) {
        spec <- CANONICAL_SCHEMA[[f]]; sel <- m[[f]]
        status <- if (!nzchar(sel)) {
          if (spec$required) "⚠ required" else "– skipped"
        } else "✓ mapped"
        tags$tr(tags$td(f), tags$td(if (nzchar(sel)) sel else "—"),
                tags$td(status), tags$td(.preview_values(r, sel)))
      })
      v <- mapping_validity()
      msg <- NULL
      if (length(v$missing_req))
        msg <- tags$p(class = "text-danger",
                      paste("Unmapped required field(s):", paste(v$missing_req, collapse = ", ")))
      if (length(v$dups))
        msg <- tagList(msg, tags$p(class = "text-danger",
                      paste("A column is mapped more than once:", paste(v$dups, collapse = ", "))))
      tagList(
        tags$table(class = "table table-condensed",
          tags$thead(tags$tr(tags$th("Field"), tags$th("Mapped to"),
                             tags$th("Status"), tags$th("Preview"))),
          tags$tbody(rows)),
        msg
      )
    })

    # ── QA options ───────────────────────────────────────────────────────────
    output$qa_options <- renderUI({
      req(raw())
      tagList(
        tags$hr(), tags$h4("Quality-check options"),
        checkboxInput(ns("enable_snap"),
          "Snap facilities just outside the boundaries to the nearest district",
          value = FALSE),
        numericInput(ns("snap_distance_m"), "Snap distance (metres)",
                     value = 2000, min = 0, step = 100),
        numericInput(ns("proximity_threshold_m"),
                     "Proximity review threshold (metres)",
                     value = 100, min = 0, step = 10),
        checkboxInput(ns("enable_exact_merge"),
          "Pre-merge facilities at identical coordinates in the exported table",
          value = FALSE)
      )
    })

    # ── apply mapping on confirm ─────────────────────────────────────────────
    mapped <- reactiveVal(NULL)
    observeEvent(input$file, mapped(NULL), ignoreInit = TRUE)
    observeEvent(restored_data(), mapped(restored_data()), ignoreInit = TRUE)
    observeEvent(input$confirm, {
      req(raw())
      v <- mapping_validity()
      if (!v$ok) {
        showNotification("Fix the column mapping before running checks.",
                         type = "error")
        return()
      }
      m <- cur_mapping(); m <- m[nzchar(m)]
      res <- apply_mapping(raw(), m)
      if (!res$ok) {
        showNotification(paste(res$errors, collapse = " "),
                         type = "error", duration = NULL)
        return()
      }
      mapped(res$data)
    })

    # ── run QA (reacts to mapped data + options) ─────────────────────────────
    qa <- reactive({
      md <- mapped()
      if (is.null(md)) return(NULL)
      withProgress(message = "Running quality checks…", value = 0.5, {
        res <- run_upload_qa(md, boundaries(), opts = list(
          enable_snap        = isTRUE(input$enable_snap),
          snap_distance_m    = input$snap_distance_m %||% 2000,
          proximity_threshold_m = input$proximity_threshold_m %||% 100,
          enable_exact_merge = isTRUE(input$enable_exact_merge)
        ))
        res$mapped_input <- md
        res
      })
    })

    # ── out-of-boundary warning ──────────────────────────────────────────────
    output$warnings <- renderUI({
      res <- qa(); req(res)
      n_out <- res$summary$n[res$summary$metric == "outside_boundaries_pre_snap"]
      n_snap <- res$summary$n[res$summary$metric == "snapped_inside_admin"]
      n_drop <- res$summary$n[res$summary$metric == "dropped_outside_not_snapped"]
      if (n_out == 0) return(NULL)
      div(class = "alert alert-warning",
        tags$strong(paste0("⚠ ", n_out,
          " facility(ies) have coordinates outside the selected boundaries. ")),
        if (isTRUE(input$enable_snap)) {
          paste0(n_snap, " within the snap distance were moved just inside the ",
                 "nearest district (flagged as moved); ", n_drop,
                 " beyond the snap distance were dropped from all outputs.")
        } else {
          paste0("By default these are DROPPED from every output (map, shapefile, ",
                 "RDS, summary). To keep those within ", input$snap_distance_m %||% 2000,
                 " m, enable snapping above.")
        }
      )
    })

    # ── summary card ─────────────────────────────────────────────────────────
    output$summary_card <- renderUI({
      res <- qa(); req(res)
      s <- res$summary
      item <- function(metric, label) {
        n <- s$n[s$metric == metric]
        tags$li(tags$strong(format(n, big.mark = ",")), " ", label)
      }
      div(class = "card card-body mb-3",
        tags$h4("Upload summary"),
        tags$ul(
          item("total_uploaded", "facilities uploaded"),
          item("retained_for_mapping", "retained for mapping"),
          item("dropped_missing_coordinates", "dropped: missing coordinates"),
          item("dropped_pop_invalid", "dropped: catchment pop missing or ≤ 0"),
          item("dropped_cases_invalid", "dropped: cases missing or negative"),
          item("dropped_outside_not_snapped", "dropped: outside boundaries"),
          item("snapped_inside_admin", "snapped inside boundary"),
          item("admin_mismatch_flagged", "flagged: admin mismatch"),
          item("exact_coordinate_duplicate_rows", "flagged: exact-coordinate duplicates"),
          item("cases_retained", "cases retained")
        )
      )
    })

    # ── per-facility outside-boundary decisions ─────────────────────────────
    output$outside_review <- renderUI({
      res <- qa(); req(res)
      outside <- res$cleaning_review |>
        dplyr::filter(outside_boundaries_pre_snap)
      if (!nrow(outside)) return(NULL)

      default_label <- if (isTRUE(input$enable_snap)) {
        paste0("Accept automatic recommendation (snap within ",
               format(input$snap_distance_m %||% 2000, big.mark = ","), " m; otherwise exclude)")
      } else {
        "Accept automatic recommendation (exclude)"
      }
      rows <- lapply(seq_len(nrow(outside)), function(i) {
        row <- outside[i, ]
        distance <- row$distance_to_nearest_district_m
        tags$tr(
          tags$td(tags$strong(row$name), tags$br(), tags$small(row$org_unit_uid)),
          tags$td(if (is.na(distance)) "—" else paste0(format(round(distance), big.mark = ","), " m")),
          tags$td(selectInput(
            ns(paste0("outside_action_", row$.row_id)), NULL,
            choices = c(stats::setNames("", default_label),
                        "Snap to nearest district and retain" = "snap",
                        "Exclude from outputs" = "exclude"),
            selected = row$outside_action_override %||% "", width = "100%"
          ))
        )
      })

      div(class = "card card-body mb-3",
        tags$h4("Review facilities outside boundaries"),
        tags$p(class = "step-help",
          "Accept the automatic recommendation, or override it for each facility. ",
          "A manual snap may exceed the global distance because it is explicitly reviewed; ",
          "the movement is recorded in the cleaning review."),
        tags$table(class = "table table-condensed",
          tags$thead(tags$tr(tags$th("Facility"), tags$th("Nearest boundary"),
                             tags$th("Decision"))),
          tags$tbody(rows)),
        actionButton(ns("apply_outside_actions"), "Apply facility decisions",
                     class = "btn-primary")
      )
    })

    observeEvent(input$apply_outside_actions, {
      md <- mapped(); res <- qa(); req(md, res)
      outside <- res$cleaning_review |>
        dplyr::filter(outside_boundaries_pre_snap)
      if (!".outside_action" %in% names(md)) md$.outside_action <- NA_character_
      for (row_id in outside$.row_id) {
        action <- input[[paste0("outside_action_", row_id)]] %||% ""
        md$.outside_action[row_id] <- if (nzchar(action)) action else NA_character_
      }
      mapped(md)
      showNotification("Facility decisions applied.", type = "message")
    })

    # ── facility-location preview map (interactive) ──────────────────────────
    output$facility_map_card <- renderUI({
      req(qa())
      tags$div(
        class = "card mb-3",
        tags$div(class = "card-header", "Facility locations (uploaded)"),
        tags$div(class = "card-body",
          tags$p(class = "step-help",
                 "Each point is a facility coloured by its quality-check status. ",
                 "Use the layer control to show one or more statuses."),
          shinycssloaders::withSpinner(
            leaflet::leafletOutput(ns("facility_map"), height = "450px"))
        )
      )
    })

    output$facility_map <- leaflet::renderLeaflet({
      q <- qa(); req(q)
      make_qa_facility_map(q$cleaning_review, boundaries()$districts)
    })

    # ── review tables + downloads ────────────────────────────────────────────
    output$review_panel <- renderUI({
      req(qa())
      tabsetPanel(
        tabPanel("Cleaning review",
          downloadButton(ns("dl_cleaning"), "Download cleaning-review CSV"),
          shinycssloaders::withSpinner(DT::DTOutput(ns("dt_cleaning")))),
        tabPanel("Proximity",
          downloadButton(ns("dl_prox_pairs"), "Download proximity pairs CSV"),
          DT::DTOutput(ns("dt_prox"))),
        tabPanel("Exact-coordinate merge",
          downloadButton(ns("dl_exact"), "Download exact-merge CSV"),
          DT::DTOutput(ns("dt_exact")))
      )
    })

    output$dt_cleaning <- DT::renderDT(
      { req(qa()); qa()$cleaning_review }, options = list(scrollX = TRUE, pageLength = 10))
    output$dt_prox <- DT::renderDT(
      { req(qa()); qa()$proximity$pairs }, options = list(scrollX = TRUE, pageLength = 10))
    output$dt_exact <- DT::renderDT(
      { req(qa()); qa()$exact_merge }, options = list(scrollX = TRUE, pageLength = 10))

    dl <- function(name, getter) downloadHandler(
      filename = function() name,
      content  = function(file) readr::write_csv(getter(), file)
    )
    output$dl_cleaning   <- dl("facility_cleaning_review.csv", function() qa()$cleaning_review)
    output$dl_prox_pairs <- dl("facility_proximity_pairs.csv", function() qa()$proximity$pairs)
    output$dl_exact      <- dl("facility_exact_coordinate_merge.csv", function() qa()$exact_merge)

    qa
  })
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || is.na(a)) b else a
