# R/mod_access.R
#
# Tab 3 — access to care. Computes the % of population within a walking-time
# threshold of an uploaded facility, population-weighted, per district, for the
# selected scope. Static choropleth + per-district CSV. Province-tiled compute
# (whole country loops the provinces) via R/access_to_care.R.
#
# qa_reactive   : reactive() -> run_upload_qa() result (uploaded facilities)
# scope_reactive: reactive() -> list(level, selected)   (its own mod_scope)
# boundaries    : reactive() -> list(districts, provinces)
# layers        : list(friction, pop) from load_access_layers() (loaded once)

mod_access_controls_ui <- function(id) {
  ns <- NS(id)
  tagList(
    radioButtons(ns("mode"), "Travel mode",
                 c("Walking" = "walk", "Driving" = "drive"),
                 selected = "walk", inline = TRUE),
    numericInput(ns("minutes"), "Travel-time threshold (minutes)",
                 value = 60, min = 1, step = 5),
    radioButtons(ns("view_mode"), "Map view",
                 c("Static (report style)" = "static",
                   "Interactive" = "interactive"), selected = "static"),
    tags$p(class = "step-help",
           "Whole-country runs process each province in turn and can take a ",
           "couple of minutes."),
    actionButton(ns("run"), "Run access analysis", class = "btn-success")
  )
}

mod_access_output_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("scope_summary")),
    uiOutput(ns("map_area")),
    tags$hr(),
    downloadButton(ns("dl_csv"), "Summary CSV"),
    downloadButton(ns("dl_map"), "Map (PNG)"),
    tags$hr(),
    DT::DTOutput(ns("table"))
  )
}

mod_access_server <- function(id, qa_reactive, scope_reactive, boundaries, layers) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    result_val <- reactiveVal(NULL)

    observeEvent(input$run, {
      qa <- qa_reactive()
      if (is.null(qa)) {
        showNotification("Upload and run the quality checks first.", type = "warning")
        result_val(NULL); return()
      }
      scope <- scope_reactive()
      if (scope$level != "country" && length(scope$selected) == 0) {
        showNotification("Select at least one area for the chosen scope.", type = "warning")
        result_val(NULL); return()
      }
      threshold <- input$minutes %||% 60
      mode <- input$mode %||% "walk"
      fric <- if (identical(mode, "drive")) layers$drive else layers$friction
      fb <- filter_boundaries(boundaries(), scope$level, scope$selected)
      if (isTRUE(scope$data_only)) fb <- restrict_to_data(fb, qa$facilities)

      acc <- withProgress(message = "Computing travel time by province…", value = 0, {
        access_within_threshold(
          qa$facilities, fb$districts, fric, layers$pop,
          threshold_min = threshold,
          progress = function(frac, label) {
            setProgress(value = frac, detail = label)
          }
        )
      })
      result_val(list(access = acc, provinces = fb$provinces,
                      threshold = threshold,
                      mode = if (identical(mode, "drive")) "drive" else "walk"))
    })

    output$scope_summary <- renderUI({
      res <- result_val(); req(res)
      a <- res$access
      pop <- sum(a$population_total, na.rm = TRUE)
      within <- sum(a$population_total * a$pct_within / 100, na.rm = TRUE)
      pct <- if (pop > 0) round(100 * within / pop, 1) else NA
      div(class = "card card-body mb-3",
        tags$h4("Access summary"),
        tags$p(tags$strong(paste0(pct, "%")),
               sprintf(" of the population (%s) is within %d minutes' %s of a facility, across %d district(s).",
                       format(round(pop), big.mark = ","), res$threshold, res$mode, nrow(a)))
      )
    })

    access_map <- reactive({
      res <- result_val(); req(res)
      make_access_map(res$access, res$threshold, provinces = res$provinces,
                      mode = res$mode)
    })

    output$map_area <- renderUI({
      if (identical(input$view_mode, "interactive")) {
        shinycssloaders::withSpinner(leaflet::leafletOutput(ns("map_leaflet"),
                                                            height = "560px"))
      } else {
        shinycssloaders::withSpinner(plotOutput(ns("map_static"), height = "560px"))
      }
    })
    output$map_static  <- renderPlot({ access_map() })
    output$map_leaflet <- leaflet::renderLeaflet({
      res <- result_val(); req(res)
      make_access_leaflet(res$access, res$threshold, res$mode)
    })

    output$table <- DT::renderDT({
      res <- result_val(); req(res)
      access_summary_table(res$access, res$threshold)
    }, options = list(scrollX = TRUE, pageLength = 10))

    fname <- function(prefix, ext) {
      build_filename(prefix, scope_reactive(), ext)
    }
    output$dl_csv <- downloadHandler(
      filename = function() fname("hfca_access_summary", "csv"),
      content  = function(file) {
        res <- result_val(); req(res)
        readr::write_csv(access_summary_table(res$access, res$threshold), file)
      }
    )
    output$dl_map <- downloadHandler(
      filename = function() fname("hfca_access_map", "png"),
      content  = function(file) {
        ggplot2::ggsave(file, plot = access_map(), width = 9, height = 7, dpi = 300)
      }
    )

    result_val
  })
}
