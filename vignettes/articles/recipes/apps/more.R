library(shiny)
library(hovercraft)

demo <- tagList(
  tip_on(
    actionButton("run", "Run"),
    "Runs the **check**",
    more = "Compares every column of every dataset with the last run, and prints a summary of what changed."
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
