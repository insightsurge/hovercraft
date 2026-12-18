library(shiny)
library(hovercraft)

theme <- bslib::bs_theme(
  version = 5,
  bg = "#fdf6e3",
  fg = "#073642",
  primary = "#268bd2",
  "border-radius" = "0.6rem"
)

ui <- bslib::page_fluid(
  theme = theme,
  tip_on(actionButton("run", "Run", class = "btn-primary"), "Runs the **check** on every dataset")
)

server <- function(input, output, session) {}

shinyApp(ui, server)
