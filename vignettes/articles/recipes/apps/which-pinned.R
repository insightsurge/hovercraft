library(shiny)
library(hovercraft)

ui <- bslib::page_fluid(
  textOutput("state"),
  tip_on(actionButton("run", "Run"), "Runs the **check** on every dataset", id = "run", pin = TRUE, events = "pin")
)

server <- function(input, output, session) {
  output$state <- renderText({
    if (is.null(input$run_pin)) "Nothing pinned yet" else paste("The tip of Run is", input$run_pin$state)
  })
}

shinyApp(ui, server)
