library(shiny)
library(hovercraft)

demo <- tagList(
  tip_on(actionButton("run", "Run"), "Runs the **check** on every dataset", id = "run", pin = TRUE)
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
