# R/mod_preview.R
#
# Run the tessellation on the QA'd facilities within the selected scope and show
# the map + per-HFCA summary. Tessellation is expensive, so it only runs on the
# Run button (not on every input change). Returns a reactive holding the result
# (list with v_result + scoped boundaries) for the downloads module (Phase 5).
#
# qa_reactive   : reactive() returning the run_upload_qa() result (or NULL)
# scope_reactive: reactive() returning list(level, selected)
# boundaries    : reactive() returning list(districts, provinces)

mod_preview_controls_ui <- function(id) {
  ns <- NS(id)
  tagList(
    numericInput(ns("min_dist"),
                 "Merge facilities closer than (metres) before tessellation",
                 value = 0, min = 0, step = 10),
    radioButtons(ns("clip"), "Clip catchments to",
      choices = c("District boundaries (matches SNT pipeline)" = "district",
                  "Selection outer boundary (catchments cross districts)" = "selection"),
      selected = "district"),
    radioButtons(ns("view_mode"), "Map view",
      choices = c("Static (report style)" = "static",
                  "Interactive (zoom, facilities)" = "interactive"),
      selected = "static"),
    checkboxInput(ns("show_facilities"),
                  "Show facility points on the static map and export",
                  value = FALSE),
    actionButton(ns("run"), "Run tessellation", class = "btn-success")
  )
}

mod_preview_output_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("map_area")),
    tags$hr(),
    DT::DTOutput(ns("summary"))
  )
}

mod_preview_server <- function(id, qa_reactive, scope_reactive, boundaries,
                               restore_trigger = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    if (is.null(restore_trigger)) restore_trigger <- reactive(NULL)

    # reactiveVal (not eventReactive) so it is genuinely NULL before the first
    # run — lets the downloads module distinguish "no result yet" cleanly.
    result_val <- reactiveVal(NULL)
    run_preview <- function() {
      qa <- qa_reactive()
      if (is.null(qa)) {
        showNotification("Upload and run the quality checks first.", type = "warning")
        result_val(NULL); return()
      }
      n_bad_cases <- qa$summary$n[qa$summary$metric == "dropped_cases_invalid"]
      if (length(n_bad_cases) && n_bad_cases > 0) {
        showNotification("Correct missing or negative total_cases values before tessellating.",
                         type = "error", duration = NULL)
        result_val(NULL); return()
      }
      scope <- scope_reactive()
      if (scope$level != "country" && length(scope$selected) == 0) {
        showNotification("Select at least one area for the chosen scope.", type = "warning")
        result_val(NULL); return()
      }

      fb <- filter_boundaries(boundaries(), scope$level, scope$selected)
      facilities <- qa$facilities |>
        dplyr::filter(district %in% fb$districts$district)
      if (isTRUE(scope$data_only)) fb <- restrict_to_data(fb, facilities)

      v <- withProgress(message = "Building Voronoi polygons…", value = 0.4, {
        run_tessellation(facilities, fb$districts,
                         min_dist = input$min_dist %||% 0,
                         clip = input$clip %||% "district")
      })
      if (is.null(v)) {
        showNotification("No facilities fall within the selected scope.", type = "warning")
        result_val(NULL); return()
      }
      v <- annotate_merges(v, facilities)
      result_val(list(v_result = v, districts = fb$districts,
                      provinces = fb$provinces, facilities = facilities))
    }
    observeEvent(input$run, run_preview())
    observeEvent(restore_trigger(), run_preview(), ignoreInit = TRUE)
    result <- reactive({
      res <- result_val()
      if (!is.null(res)) res$show_facilities <- isTRUE(input$show_facilities)
      res
    })

    # Swap the map widget based on the static/interactive toggle.
    output$map_area <- renderUI({
      if (identical(input$view_mode, "interactive")) {
        shinycssloaders::withSpinner(leaflet::leafletOutput(ns("map_leaflet"),
                                                            height = "600px"))
      } else {
        shinycssloaders::withSpinner(plotOutput(ns("map_static"), height = "600px"))
      }
    })

    output$map_static <- renderPlot({
      res <- result(); req(res)
      make_hfca_map(res$v_result, provinces = res$provinces,
                    districts = res$districts,
                    facilities = if (res$show_facilities) res$facilities)
    })

    output$map_leaflet <- leaflet::renderLeaflet({
      res <- result(); req(res)
      make_leaflet_map(res$v_result, provinces = res$provinces,
                       districts = res$districts, facilities = res$facilities)
    })

    output$summary <- DT::renderDT({
      res <- result(); req(res)
      hfca_summary_table(res$v_result)
    }, options = list(scrollX = TRUE, pageLength = 10))

    result
  })
}
