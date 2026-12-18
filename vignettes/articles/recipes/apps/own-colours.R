library(shiny)
library(hovercraft)

brand <- tip_theme(
  light = list(bg = "#1b3a6b", text = "#ffffff", radius = 10),
  dark = list(bg = "#9ec5fe", text = "#0b1f3a", radius = 10)
)

demo <- tagList(
  tip_on(actionButton("run", "Run"), "Runs the **check** on every dataset", style = brand)
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
