# R/mod_downloads.R
#
# Download module (§6). A single "output type" dropdown (incl. "All outputs") plus
# one Download button, gated until a tessellation result exists. Consumes the
# preview result (list with v_result + scoped boundaries), the scope reactive
# (for filenames), and the QA reactive (for the review CSVs in the "All" bundle).

# Output types offered in the dropdown.
DOWNLOAD_CHOICES <- c(
  "All outputs (.zip)"      = "all",
  "Map image (PNG/PDF)"     = "map",
  "GeoPackage (.gpkg)"      = "gpkg",
  "GeoJSON (.geojson)"      = "geojson",
  "Shapefile (.zip)"        = "shp",
  "Pipeline RDS"            = "rds",
  "Annotated RDS"           = "rds_annot",
  "Summary CSV"             = "summary"
)

mod_downloads_ui <- function(id) {
  ns <- NS(id)
  uiOutput(ns("panel"))
}

mod_downloads_server <- function(id, result_reactive, scope_reactive, qa_reactive) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Gate the controls on a result existing.
    output$panel <- renderUI({
      if (is.null(result_reactive())) {
        return(div(class = "step-help",
                   "Run a tessellation (above) to enable downloads."))
      }
      tagList(
        selectInput(ns("dl_type"), "Output", choices = DOWNLOAD_CHOICES,
                    selected = "all"),
        conditionalPanel(
          sprintf("input['%s'] == 'map' || input['%s'] == 'all'",
                  ns("dl_type"), ns("dl_type")),
          radioButtons(ns("map_format"), "Map format",
                       choices = c("PNG" = "png", "PDF" = "pdf"),
                       selected = "png", inline = TRUE),
          fluidRow(
            column(6, numericInput(ns("map_w"), "Width (in)", value = 12, min = 1)),
            column(6, numericInput(ns("map_h"), "Height (in)", value = 10, min = 1))
          )
        ),
        downloadButton(ns("download"), "Download", class = "btn-primary")
      )
    })

    v_result <- reactive({ req(result_reactive()); result_reactive()$v_result })
    map_plot <- reactive({
      res <- result_reactive(); req(res)
      make_hfca_map(res$v_result, provinces = res$provinces, districts = res$districts,
                    facilities = if (isTRUE(res$show_facilities)) res$facilities)
    })

    # File extension per output type (for the download filename).
    type_ext <- function(type, fmt) switch(type,
      all = "zip", map = fmt, gpkg = "gpkg", geojson = "geojson", shp = "zip",
      rds = "rds", rds_annot = "rds", summary = "csv")
    type_prefix <- function(type) switch(type,
      all = "hfca_voronoi_all", map = "hfca_voronoi_map", gpkg = "hfca_voronoi",
      geojson = "hfca_voronoi", shp = "hfca_voronoi_shp", rds = "hfca_voronoi",
      rds_annot = "hfca_voronoi_annotated", summary = "hfca_summary")

    output$download <- downloadHandler(
      filename = function() {
        type <- input$dl_type %||% "all"
        build_filename(type_prefix(type), scope_reactive(),
                       type_ext(type, input$map_format %||% "png"))
      },
      content = function(file) {
        res <- result_reactive(); req(res)
        type <- input$dl_type %||% "all"
        fmt  <- input$map_format %||% "png"
        w    <- input$map_w %||% 12
        h    <- input$map_h %||% 10
        switch(type,
          map       = export_map(map_plot(), file, format = fmt, width = w, height = h),
          gpkg      = export_geopackage(res$v_result, file),
          geojson   = export_geojson(res$v_result, file, res$facilities),
          shp       = export_shapefile_zip(res$v_result, file),
          rds       = export_pipeline_rds(res$v_result, file),
          rds_annot = export_annotated_rds(res$v_result, file),
          summary   = export_summary_csv(res$v_result, file),
          all       = bundle_all_outputs(res, scope_reactive(), qa_reactive(),
                                         map_plot(), fmt, w, h, file)
        )
      }
    )
  })
}

# Write every output to a temp dir and zip into `file`.
bundle_all_outputs <- function(res, scope, qa, plot, fmt, w, h, file) {
  tmp <- file.path(tempdir(), paste0("all_", as.integer(stats::runif(1, 1, 1e8))))
  dir.create(tmp, showWarnings = FALSE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  f <- function(prefix, ext) file.path(tmp, build_filename(prefix, scope, ext))

  export_map(plot, f("hfca_voronoi_map", fmt), format = fmt, width = w, height = h)
  export_geopackage(res$v_result, f("hfca_voronoi", "gpkg"))
  export_geojson(res$v_result, f("hfca_voronoi", "geojson"), res$facilities)
  export_pipeline_rds(res$v_result, f("hfca_voronoi", "rds"))
  export_summary_csv(res$v_result, f("hfca_summary", "csv"))
  if (!is.null(qa)) {
    readr::write_csv(qa$cleaning_review, f("facility_cleaning_review", "csv"))
    readr::write_csv(qa$proximity$pairs, f("facility_proximity_pairs", "csv"))
    readr::write_csv(qa$exact_merge,     f("facility_exact_coordinate_merge", "csv"))
  }
  utils::zip(zipfile = file, files = list.files(tmp, full.names = TRUE), flags = "-jq")
}
