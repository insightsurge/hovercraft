library(shiny)
library(hovercraft)

clinic_ui <- function(id, name) {
  ns <- NS(id)
  div(
    class = "mb-4",
    # In the module's UI the tip's id carries the namespace
    tip_on(
      actionButton(ns("run"), name),
      paste0("Runs the **check** for ", name),
      id = ns("run"),
      pin = TRUE,
      events = "pin",
      placement = "right"
    ),
    div(textOutput(ns("state")), class = "mt-2")
  )
}

clinic_server <- function(id, name) {
  moduleServer(id, function(input, output, session) {
    # In the module's server the id is its own, with no namespace: this is the tip's input$run_pin
    observeEvent(input$run_pin, {
      if (identical(input$run_pin$state, "pinned")) {
        tip_update("run", text = paste0("Runs the **check** for ", name, ". Last run: **12 minutes** ago"))
      }
    })
    output$state <- renderText(paste0(name, ": ", if (isTRUE(input$run_pinned)) "pinned" else "not pinned"))
  })
}

ui <- bslib::page_fluid(
  clinic_ui("north", "North"),
  clinic_ui("south", "South")
)

server <- function(input, output, session) {
  clinic_server("north", "North")
  clinic_server("south", "South")
}

shinyApp(ui, server)
