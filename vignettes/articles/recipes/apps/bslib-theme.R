library(shiny)
library(hovercraft)

# The app's own bslib theme, with two colours for dark mode. Nothing here is about tips.
theme <- bslib::bs_theme(
  version = 5,
  bg = "#fdf6e3",
  fg = "#073642",
  primary = "#268bd2",
  base_font = "Georgia, serif",
  "border-radius" = "1rem",
  "body-bg-dark" = "#002b36",
  "body-color-dark" = "#eee8d5"
)

ui <- bslib::page_fluid(
  theme = theme,
  bslib::input_dark_mode(),
  tip_on(
    actionButton("run", "Run the model", class = "btn-primary"),
    "Writes `results.csv` in **two minutes**"
  )
)

server <- function(input, output, session) {}

shinyApp(ui, server)
