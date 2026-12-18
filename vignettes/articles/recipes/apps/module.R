library(shiny)
library(hovercraft)

site_ui <- function(id, name) {
  ns <- NS(id)
  div(
    style = "display: flex; gap: 1rem; align-items: center; margin-bottom: 5rem",
    tip_on(
      actionButton(ns("run"), name),
      paste("Runs the **check** for", name),
      id = ns("run"),
      pin = TRUE,
      events = "pin"
    ),
    textOutput(ns("state"))
  )
}

site_server <- function(id, name) {
  moduleServer(id, function(input, output, session) {
    output$state <- renderText(paste0(name, ": ", if (is.null(input$run_pin)) "not pinned" else input$run_pin$state))
  })
}

ui <- bslib::page_fluid(site_ui("north", "North"), site_ui("south", "South"))

server <- function(input, output, session) {
  site_server("north", "North")
  site_server("south", "South")
}

shinyApp(ui, server)
