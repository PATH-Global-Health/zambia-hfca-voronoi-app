# R/mod_scope.R
#
# Geographic scope selection: whole country / by province / by district, with
# conditional multi-select inputs populated from the bundled boundaries. Returns
# a reactive list(level, selected) consumed by the preview/tessellation module.

mod_scope_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$h4("Geographic scope"),
    radioButtons(ns("level"), NULL,
      choices = c("Whole country" = "country",
                  "By province"   = "province",
                  "By district"   = "district"),
      selected = "country"),
    uiOutput(ns("selectors")),
    checkboxInput(ns("data_only"),
                  "Only areas with uploaded facilities", value = FALSE)
  )
}

# boundaries: a reactive returning list(districts, provinces).
mod_scope_server <- function(id, boundaries) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$selectors <- renderUI({
      b <- boundaries()
      switch(input$level,
        country = NULL,
        province = selectInput(ns("provinces"), "Province(s)",
                               choices = province_choices(b),
                               multiple = TRUE),
        district = selectInput(ns("districts"), "District(s)",
                               choices = district_choices(b),
                               multiple = TRUE)
      )
    })

    reactive({
      level <- input$level
      selected <- switch(level,
        country  = character(0),
        province = input$provinces,
        district = input$districts
      )
      list(level = level, selected = selected %||% character(0),
           data_only = isTRUE(input$data_only))
    })
  })
}
