library(shiny)
library(hovercraft)

mine <- tip_style(
  "sober",
  theme = tip_theme(light = list(radius = 12), dark = list(radius = 12)),
  max_width = 220
)

demo <- tagList(
  tip_on(
    actionButton("run", "Run"),
    "Runs the **check** on every dataset and prints a summary",
    style = mine
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
