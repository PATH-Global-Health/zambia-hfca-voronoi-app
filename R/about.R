# R/about.R
#
# "Getting Started" landing tab — purpose + how-to walkthrough. Static content
# plus two controls handled in the main app server (plain, un-namespaced ids):
#   gs_start    — actionButton that jumps to the upload tab (nav_select)
#   gs_template — downloadButton for the example template
# Tone: professional, readable by Ministry of Health users with mixed data
# backgrounds.

# A numbered "step" card for the how-to section.
.gs_step <- function(n, icon, title, body) {
  bslib::card(
    bslib::card_header(
      tags$span(class = "gs-step-num", n), " ",
      bsicons::bs_icon(icon), " ", tags$strong(title)
    ),
    tags$p(body)
  )
}

getting_started_ui <- function() {
  tagList(
    tags$style(HTML("
      .gs-hero { padding: .5rem 0 1rem; }
      .gs-hero h2 { font-weight: 700; margin-bottom: .25rem; }
      .gs-lead { color: #41504a; font-size: 1.05rem; max-width: 60rem; }
      .gs-step-num { display:inline-block; min-width:1.6rem; height:1.6rem;
        line-height:1.6rem; text-align:center; border-radius:50%;
        background:#1B7A3E; color:#fff; font-weight:700; font-size:.9rem; }
      .gs-section { max-width: 70rem; }
    ")),

    div(class = "gs-hero gs-section",
      tags$h2("HFCA Voronoi Incidence Mapping Tool"),
      tags$p(class = "gs-lead",
        "Generate health-facility catchment area (HFCA) incidence maps and ",
        "access-to-care estimates from a facility list — without GIS software ",
        "or coding."),
      actionButton("gs_start", tagList("Upload a facility list ",
                   bsicons::bs_icon("arrow-right")), class = "btn-success btn-lg")
    ),

    div(class = "gs-section",
      bslib::card(
        bslib::card_header(bsicons::bs_icon("info-circle"), " Overview"),
        tags$p(
          "This tool builds health facility catchment areas (HFCAs) from a list ",
          "of facilities, classifies each catchment by malaria incidence, and ",
          "estimates the population's access to care. It supports Zambia's ",
          "subnational tailoring (SNT) process and is intended for the National ",
          "Malaria Elimination Centre and Ministry of Health partners. Although ",
          "configured for Zambia, it can use a boundary you supply for other ",
          "settings.")
      ),

      bslib::card(
        bslib::card_header(bsicons::bs_icon("table"), " What you'll need"),
        tags$p(
          "A facility dataset (CSV or Excel), one row per facility, containing a ",
          tags$strong("facility name"), ", a ",
          tags$strong("unique facility identifier"), " (kept because facilities ",
          "in different areas can share a name), ", tags$strong("longitude"),
          " and ", tags$strong("latitude"), " (WGS84), ",
          tags$strong("total malaria cases"), ", and an ",
          tags$strong("estimated catchment population"), ". Optional fields ",
          "(province, district, type) are used for grouping and quality checks."),
        downloadButton("gs_template", "Download the example template (.csv)")
      ),

      bslib::card(
        bslib::card_header(bsicons::bs_icon("github"), " Source code"),
        tags$p("The source code is public on ",
          tags$a(href = "https://github.com/PATH-Global-Health/zambia-hfca-voronoi-app",
                 target = "_blank", rel = "noopener", "GitHub"), ". You can copy or ",
          "clone it and run the app locally in R.")
      ),

      tags$h4(class = "mt-3 mb-2", "How to use it"),
      bslib::layout_columns(
        col_widths = c(4, 4, 4),
        .gs_step(1, "upload", "Upload & validate",
          paste("On the Data & quality tab, select the boundary set (Zambia is",
                "provided, or upload your own), upload your facility file, confirm",
                "the automatic column matching, and review the quality summary —",
                "a facility map and the records retained, flagged, or removed.")),
        .gs_step(2, "geo-alt", "Generate the map",
          paste("On the Map & downloads tab, choose the geographic scope",
                "(national, province, or district) and run the tessellation.",
                "Review the incidence map as a static report figure or an",
                "interactive map, then export the outputs.")),
        .gs_step(3, "signpost-2", "Assess access to care",
          paste("On the Access to care tab, set a walking-time threshold",
                "(default 60 minutes) to estimate the share of the population",
                "within reach of a facility, summarised by district as a map",
                "and table."))
      ),

      bslib::card(
        bslib::card_header(bsicons::bs_icon("sliders"),
                           " Snapping & proximity merging"),
        tags$p(tags$strong("Facilities outside the boundaries."),
          " By default, any facility whose coordinates fall outside the selected ",
          "boundaries is dropped from every output — a point far outside is ",
          "usually a data-entry error. If coordinates are only slightly off (or ",
          "the boundary is imprecise), enable snapping on the Data & quality tab ",
          "to move facilities within a set distance (default 2 km) just inside the ",
          "nearest district; each moved facility is flagged with the distance ",
          "moved. The review panel lets you accept that automatic recommendation, ",
          "or override it by snapping or excluding each facility individually."),
        tags$p(tags$strong("Facilities close together."),
          " Facilities recorded at the same or nearly the same point create tiny, ",
          "meaningless sliver catchments. Exact-coordinate duplicates are always ",
          "merged (their cases and population are summed). The ",
          tags$em("“Merge facilities closer than N metres”"),
          " control on the Map tab extends this to near-duplicates before ",
          "tessellation. Leave it at 0 to keep all distinct facilities (matching ",
          "the SNT pipeline); increase it only to collapse known duplicate points ",
          "or dense clusters. The proximity review on the Data & quality tab ",
          "lists close pairs to help you decide.")
      ),

      bslib::layout_columns(
        col_widths = c(6, 6),
        bslib::card(
          bslib::card_header(bsicons::bs_icon("download"), " Outputs"),
          tags$ul(
            tags$li("Map images (PNG / PDF)"),
            tags$li("Spatial files (GeoPackage, zipped shapefile)"),
            tags$li("An analysis-ready RDS matching the SNT pipeline schema"),
            tags$li("Per-HFCA summary and quality-check CSVs"),
            tags$li("Access-to-care summary (CSV) and map")
          )
        ),
        bslib::card(
          bslib::card_header(bsicons::bs_icon("shield-check"), " Notes & methods"),
          tags$p(
            "Uploaded data is processed only within your active session and is ",
            "not sent to external storage. After quality checks, the mapped facility ",
            "table and workflow settings are saved in this browser for seven days so ",
            "the session can be recovered after a refresh. Catchments are delineated ",
            "using Voronoi tessellation; ",
            "walking times use the Malaria Atlas Project friction surface with a ",
            "gridded population layer."),
          tags$p(class = "text-muted mb-0",
            "Developed by PATH in support of the Zambia National Malaria ",
            "Elimination Centre.")
        )
      )
    )
  )
}
