# R/mod_boundary.R
#
# Boundary-source module: use the bundled Zambia boundaries (default) or upload a
# custom boundary (.gpkg / .geojson / zipped .shp) with an admin-name mapping.
# Returns a REACTIVE list(districts, provinces) consumed by the upload, scope, and
# preview modules.

# Read an uploaded boundary file into an sf object.
parse_boundary_upload <- function(path, name, layer = NULL) {
  ext <- tolower(tools::file_ext(name))
  if (ext == "gpkg") {
    if (is.null(layer) || !nzchar(layer)) {
      sf::st_read(path, quiet = TRUE)                        # first layer
    } else {
      sf::st_read(path, layer = layer, quiet = TRUE)
    }
  } else if (ext %in% c("geojson", "json")) {
    sf::st_read(path, quiet = TRUE)
  } else if (ext == "zip") {
    tmp <- file.path(tempdir(), paste0("bnd_", as.integer(stats::runif(1, 1, 1e8))))
    dir.create(tmp, showWarnings = FALSE)
    utils::unzip(path, exdir = tmp)
    shp <- list.files(tmp, pattern = "[.]shp$", full.names = TRUE, recursive = TRUE)
    if (length(shp) == 0) stop("No .shp found in the zip archive.")
    sf::st_read(shp[1], quiet = TRUE)
  } else {
    stop("Unsupported boundary format: '", ext,
         "'. Use .gpkg, .geojson, or a zipped shapefile (.zip).")
  }
}

# Build the canonical list(districts, provinces) from an uploaded boundary.
# district_col is required (the tessellation unit); province_col is optional and
# defaults to the district column (so scope-by-province still works).
build_boundaries_from_upload <- function(boundary_sf, district_col,
                                         province_col = NULL) {
  if (!district_col %in% names(boundary_sf)) {
    stop("District column '", district_col, "' not found in the boundary.")
  }
  prov <- if (is.null(province_col) || !nzchar(province_col) ||
              !province_col %in% names(boundary_sf)) {
    as.character(boundary_sf[[district_col]])
  } else {
    as.character(boundary_sf[[province_col]])
  }

  districts <- boundary_sf
  districts$province <- prov
  districts$district <- as.character(boundary_sf[[district_col]])
  districts <- districts |>
    dplyr::select(province, district) |>
    sf::st_make_valid()

  if (is.na(sf::st_crs(districts))) stop("Uploaded boundary has no CRS.")
  if (sf::st_crs(districts) != sf::st_crs(4326)) {
    districts <- sf::st_transform(districts, 4326)
  }

  provinces <- districts |>
    dplyr::group_by(province) |>
    dplyr::summarise(.groups = "drop") |>
    sf::st_make_valid()

  list(districts = districts, provinces = provinces)
}

# ── UI ────────────────────────────────────────────────────────────────────────
mod_boundary_ui <- function(id) {
  ns <- NS(id)
  tagList(
    radioButtons(ns("source"), NULL,
      choices = c("Zambia (bundled)" = "bundled",
                  "Upload my own boundary" = "upload"),
      selected = "bundled"),
    conditionalPanel(
      sprintf("input['%s'] == 'upload'", ns("source")),
      fileInput(ns("file"), "Boundary file (.gpkg, .geojson, or zipped .shp)",
                accept = c(".gpkg", ".geojson", ".json", ".zip")),
      uiOutput(ns("layer_ui")),
      uiOutput(ns("mapping_ui")),
      uiOutput(ns("status"))
    )
  )
}

# ── Server ────────────────────────────────────────────────────────────────────
# bundled: the startup list(districts, provinces) from load_boundaries().
mod_boundary_server <- function(id, bundled) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    active <- reactiveVal(NULL)   # holds an accepted uploaded boundary

    # Layer picker for multi-layer GeoPackages.
    output$layer_ui <- renderUI({
      req(input$source == "upload", input$file)
      if (tolower(tools::file_ext(input$file$name)) != "gpkg") return(NULL)
      lyrs <- tryCatch(sf::st_layers(input$file$datapath)$name, error = function(e) NULL)
      if (length(lyrs) > 1) {
        selectInput(ns("layer"), "Layer", choices = lyrs)
      }
    })

    raw <- reactive({
      req(input$source == "upload", input$file)
      tryCatch(
        parse_boundary_upload(input$file$datapath, input$file$name, layer = input$layer),
        error = function(e) {
          showNotification(conditionMessage(e), type = "error", duration = NULL)
          NULL
        }
      )
    })

    output$mapping_ui <- renderUI({
      b <- raw(); req(b)
      cols <- setdiff(names(b), attr(b, "sf_column"))
      tagList(
        selectInput(ns("district_col"), "District column (required)",
                    choices = c("— select —" = "", cols)),
        selectInput(ns("province_col"), "Province column (optional)",
                    choices = c("— none —" = "", cols)),
        actionButton(ns("confirm"), "Use this boundary", class = "btn-primary")
      )
    })

    observeEvent(input$confirm, {
      b <- raw(); req(b)
      if (!nzchar(input$district_col %||% "")) {
        showNotification("Select the district column.", type = "error")
        return()
      }
      res <- tryCatch(
        build_boundaries_from_upload(b, input$district_col, input$province_col),
        error = function(e) {
          showNotification(conditionMessage(e), type = "error", duration = NULL)
          NULL
        }
      )
      if (!is.null(res)) {
        active(res)
        showNotification(
          sprintf("Using uploaded boundary: %d districts, %d provinces.",
                  nrow(res$districts), nrow(res$provinces)),
          type = "message"
        )
      }
    })

    output$status <- renderUI({
      if (identical(input$source, "upload") && !is.null(active())) {
        div(class = "alert alert-success",
            sprintf("Active boundary: %d districts.", nrow(active()$districts)))
      }
    })

    # The active boundaries: uploaded (if chosen and accepted) else bundled.
    reactive({
      if (identical(input$source, "upload") && !is.null(active())) active() else bundled
    })
  })
}
