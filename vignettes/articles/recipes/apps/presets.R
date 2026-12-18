library(shiny)
library(hovercraft)

demo <- tagList(
  # One look for every tip on the page; tip_presets() lists the names
  use_hovercraft(style = "modern"),
  tip_on(actionButton("run", "Run"), "Runs the **check** on every dataset"),
  tip_on(actionButton("export", "Export"), "Saves the table as a CSV file")
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
