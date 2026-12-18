library(shiny)
library(hovercraft)

demo <- tagList(
  use_hovercraft(labels = c(more = "Read on", less = "Show less", copy = "Copy code", close = "Dismiss")),
  tip_on(
    actionButton("run", "Run"),
    "Runs the **check**",
    more = "Compares every column of every dataset with the last run."
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
