# HFCA Voronoi Incidence Mapping Tool — Shiny app entry point.
#
# Tabbed workflow (Data & quality → Map → Downloads) with an NMEC-inspired theme.
# Branding chrome uses Zambian national colours (green/orange) as a stand-in for
# the Zambia National Malaria Elimination Centre identity — kept distinct from the
# red incidence palette so the data colours never clash with the UI. Swap the hex
# values below once the exact NMEC brand colours are confirmed.

library(shiny)
library(bslib)

# Source every R/ module (core, loaders, QA engine, map, and UI modules).
for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(f)

# National facility lists can exceed the 5 MB default.
options(shiny.maxRequestSize = 30 * 1024^2)

# Bundled boundaries are read once at startup (used as the default source).
bundled_boundaries <- load_boundaries()

# Access-to-care rasters (friction + population) read once at startup.
access_layers <- load_access_layers()

# ── Theme ─────────────────────────────────────────────────────────────────────
nmec_green      <- "#1B7A3E"   # primary chrome (Zambian green)
nmec_green_dark <- "#0F5C2E"
nmec_orange     <- "#F08A24"   # accent (Zambian eagle / call-to-action)

# Google fonts (bundled locally so there is no runtime CDN dependency).
nmec_base_font <- font_google("Source Sans 3")
nmec_head_font <- font_google("Barlow")

nmec_theme <- bs_theme(
  version      = 5,
  primary      = nmec_green,
  secondary    = "#5B6770",
  success      = nmec_green,
  info         = nmec_green,
  "navbar-bg"  = nmec_green,
  base_font    = nmec_base_font,
  heading_font = nmec_head_font
)

app_css <- HTML(sprintf("
  .navbar-brand { font-weight: 700; letter-spacing: .2px; }
  .navbar { box-shadow: 0 2px 8px rgba(0,0,0,.12); }
  .navbar .nav-link { font-weight: 600; }
  .brand-sub { color: #e9f3ec; font-size: .78rem; font-weight: 400;
               margin-left: .6rem; }
  .card-header { background: rgba(27,122,62,.06); font-weight: 600; }
  .step-help { color: #5B6770; font-size: .92rem; margin: .2rem 0 1rem; }
  .btn-success { background-color: %s; border-color: %s; }
  .btn-success:hover { background-color: %s; border-color: %s; }
  .btn-primary { background-color: %s; border-color: %s; }
  .partner-bar { display:flex; justify-content:flex-end; align-items:center;
                 gap:20px; padding:6px 18px; background:#ffffff;
                 border-bottom:1px solid #e6e6e6; }
  .partner-bar img { height:34px; width:auto; }
", nmec_green, nmec_green, nmec_green_dark, nmec_green_dark,
   nmec_green, nmec_green))

# Partner branding strip shown under the navbar on every tab.
partner_bar <- div(
  class = "partner-bar",
  tags$img(src = "zmoh.png", alt = "Zambia Ministry of Health"),
  tags$img(src = "path.png", alt = "PATH", style = "height:26px;")
)

step_help <- function(...) div(class = "step-help", ...)

# ── UI ────────────────────────────────────────────────────────────────────────
ui <- page_navbar(
  title = tags$span(
    "HFCA Voronoi Incidence Mapping",
    tags$span(class = "brand-sub", "Zambia NMEC · SNT 2026")
  ),
  theme = nmec_theme,
  fluid = FALSE,
  header = tagList(tags$head(tags$style(app_css), tags$script(src = "recovery.js")),
                   partner_bar),
  id = "workflow",

  nav_panel(
    "Getting Started", value = "start", icon = bsicons::bs_icon("book"),
    getting_started_ui()
  ),

  nav_panel(
    "1 · Data & quality", value = "data", icon = bsicons::bs_icon("clipboard-data"),
    layout_sidebar(
      sidebar = sidebar(
        width = 360, title = "Inputs",
        accordion(
          open = "Upload facilities",
          accordion_panel(
            "Boundary source", icon = bsicons::bs_icon("map"),
            mod_boundary_ui("boundary")
          ),
          accordion_panel(
            "Geographic scope", icon = bsicons::bs_icon("bounding-box"),
            tags$p(class = "step-help",
                   "Applies to both the map and the access analysis."),
            mod_scope_ui("scope")
          ),
          accordion_panel(
            "Upload facilities", icon = bsicons::bs_icon("upload"),
            uiOutput("recovery_controls"),
            mod_upload_input_ui("upload")
          )
        )
      ),
      step_help("Upload a facility list (or download the template), match your ",
                "columns, set the quality-check options, then review the results ",
                "below before moving to the Map tab."),
      mod_upload_review_ui("upload")
    )
  ),

  nav_panel(
    "2 · Map & downloads", value = "map", icon = bsicons::bs_icon("geo-alt"),
    layout_sidebar(
      sidebar = sidebar(
        width = 360, title = "Map",
        accordion(
          id = "map_accordion",
          open = "Run",
          accordion_panel(
            "Run", icon = bsicons::bs_icon("sliders"),
            mod_preview_controls_ui("preview")
          ),
          accordion_panel(
            "Downloads", icon = bsicons::bs_icon("download"),
            mod_downloads_ui("downloads")
          )
        )
      ),
      uiOutput("scope_note_map"),
      step_help("Run the tessellation to preview the HFCA incidence map. Scope is ",
                "set on the Data & quality tab. Exports are in the Downloads ",
                "section of the sidebar once a tessellation has run."),
      mod_preview_output_ui("preview")
    )
  ),

  nav_panel(
    "3 · Access to care", value = "access", icon = bsicons::bs_icon("signpost-2"),
    layout_sidebar(
      sidebar = sidebar(
        width = 360, title = "Access analysis",
        mod_access_controls_ui("access")
      ),
      uiOutput("scope_note_access"),
      step_help("Estimate the share of population within a travel-time threshold ",
                "of an uploaded facility, by district, using the MAP friction ",
                "surface and a 1 km population grid. Scope is set on the Data & ",
                "quality tab."),
      mod_access_output_ui("access")
    )
  ),

  nav_spacer(),
  nav_item(tags$a(href = "https://github.com/PATH-Global-Health/zambia-hfca-voronoi-app",
                  target = "_blank", rel = "noopener", title = "View source on GitHub",
                  `aria-label` = "View source on GitHub", bsicons::bs_icon("github")))
)

# ── Server ────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {
  # Getting Started: jump to the upload tab + example-template download.
  observeEvent(input$gs_start, nav_select("workflow", "data"))
  output$gs_template <- downloadHandler(
    filename = function() "hfca_example_facilities.csv",
    content  = function(file) readr::write_csv(make_example_template(), file)
  )

  recovery_meta <- reactiveVal(NULL)
  restored_data <- reactiveVal(NULL)
  pending_restore <- reactiveVal(NULL)
  restore_run <- reactiveVal(NULL)

  observeEvent(input$recovery_available, recovery_meta(input$recovery_available))
  output$recovery_controls <- renderUI(recovery_controls_ui(recovery_meta()))
  observeEvent(input$recovery_restore_button,
               session$sendCustomMessage("hfca-recovery-load", list()))
  observeEvent(input$recovery_clear_button, {
    session$sendCustomMessage("hfca-recovery-clear", list())
    showNotification("Saved session cleared.", type = "message")
  })
  observeEvent(input$recovery_error, {
    showNotification("This browser could not save the session.",
                     type = "warning", duration = NULL)
  })

  # boundaries is a reactive: bundled Zambia by default, or a user upload.
  boundaries <- mod_boundary_server("boundary", bundled_boundaries)
  qa_result  <- mod_upload_server("upload", boundaries, restored_data)
  scope      <- mod_scope_server("scope", boundaries)
  preview    <- mod_preview_server("preview", qa_result, scope, boundaries,
                                   restore_run)
  mod_downloads_server("downloads", preview, scope, qa_result)

  current_recovery_settings <- reactive({
    level <- input[["scope-level"]] %||% "country"
    selected <- switch(level,
      province = input[["scope-provinces"]] %||% character(0),
      district = input[["scope-districts"]] %||% character(0),
      character(0)
    )
    list(
      qa = list(
        enable_snap = isTRUE(input[["upload-enable_snap"]]),
        snap_distance_m = input[["upload-snap_distance_m"]] %||% 2000,
        proximity_threshold_m = input[["upload-proximity_threshold_m"]] %||% 100,
        enable_exact_merge = isTRUE(input[["upload-enable_exact_merge"]])
      ),
      scope = list(level = level, selected = selected,
                   data_only = isTRUE(input[["scope-data_only"]])),
      tessellation = list(
        min_dist = input[["preview-min_dist"]] %||% 0,
        clip = input[["preview-clip"]] %||% "district",
        view_mode = input[["preview-view_mode"]] %||% "static",
        show_facilities = isTRUE(input[["preview-show_facilities"]])
      )
    )
  })

  observe({
    q <- qa_result(); settings <- current_recovery_settings()
    req(q, q$mapped_input)
    # ponytail: custom boundary files are not persisted; use external storage if
    # cross-boundary recovery becomes a real requirement.
    req(identical(input[["boundary-source"]] %||% "bundled", "bundled"))
    session$sendCustomMessage(
      "hfca-recovery-save",
      make_recovery_payload(q$mapped_input, settings)
    )
  })

  observeEvent(input$recovery_restore, {
    restored <- tryCatch(
      parse_recovery_payload(input$recovery_restore),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = NULL)
        NULL
      }
    )
    if (is.null(restored)) return()

    s <- restored$settings
    pending_restore(s)
    updateRadioButtons(session, "boundary-source", selected = "bundled")
    restored_data(restored$data)
    nav_select("workflow", "data")
    session$onFlushed(function() {
      updateCheckboxInput(session, "upload-enable_snap", value = s$qa$enable_snap)
      updateNumericInput(session, "upload-snap_distance_m", value = s$qa$snap_distance_m)
      updateNumericInput(session, "upload-proximity_threshold_m",
                         value = s$qa$proximity_threshold_m)
      updateCheckboxInput(session, "upload-enable_exact_merge",
                          value = s$qa$enable_exact_merge)
      updateRadioButtons(session, "scope-level", selected = s$scope$level)
      updateCheckboxInput(session, "scope-data_only", value = s$scope$data_only)
      updateNumericInput(session, "preview-min_dist", value = s$tessellation$min_dist)
      updateRadioButtons(session, "preview-clip", selected = s$tessellation$clip)
      updateRadioButtons(session, "preview-view_mode", selected = s$tessellation$view_mode)
      updateCheckboxInput(session, "preview-show_facilities",
                          value = s$tessellation$show_facilities)
      session$onFlushed(function() {
        if (s$scope$level == "province")
          updateSelectInput(session, "scope-provinces", selected = s$scope$selected)
        if (s$scope$level == "district")
          updateSelectInput(session, "scope-districts", selected = s$scope$selected)
      }, once = TRUE)
    }, once = TRUE)
    showNotification("Saved session restored.", type = "message")
  })

  observe({
    wanted <- pending_restore(); q <- qa_result(); req(wanted, q)
    current <- normalize_recovery_settings(current_recovery_settings())
    if (identical(current, wanted)) {
      pending_restore(NULL)
      n_bad_cases <- q$summary$n[q$summary$metric == "dropped_cases_invalid"]
      if (length(n_bad_cases) && n_bad_cases > 0) {
        nav_select("workflow", "data")
        showNotification(
          "Saved data restored. Correct missing or negative cases before mapping.",
          type = "warning", duration = NULL
        )
        return()
      }
      restore_run(Sys.time())
      nav_select("workflow", "map")
      showNotification("Rebuilding the saved map.", type = "message")
    }
  })

  # Auto-expand the Downloads section once a tessellation result exists.
  observeEvent(preview(), {
    accordion_panel_open("map_accordion", "Downloads")
  })

  # Tab 3 — access to care (shares the app-wide scope + uploaded facilities).
  mod_access_server("access", qa_result, scope, boundaries, access_layers)

  # App-wide scope reminder shown on the Map and Access tabs.
  scope_label <- function(s) {
    base <- if (identical(s$level, "country")) "Whole country"
      else if (length(s$selected) == 0) paste0("(select ", s$level, "s on the Data tab)")
      else paste0(tools::toTitleCase(s$level), "(s): ", paste(s$selected, collapse = ", "))
    if (isTRUE(s$data_only)) paste0(base, " · areas with data only") else base
  }
  scope_note <- function() div(class = "step-help",
                               tags$strong("Scope: "), scope_label(scope()))
  output$scope_note_map    <- renderUI(scope_note())
  output$scope_note_access <- renderUI(scope_note())
}

shinyApp(ui, server)
