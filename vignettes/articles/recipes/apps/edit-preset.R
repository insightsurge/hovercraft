library(shiny)
library(hovercraft)

# The app's own bslib theme. Nothing here is about tips, and a tip with no style takes its colours and typeface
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

# The preset "sober" with two values changed: rounder corners and a monospace typeface
mono <- tip_style("sober", theme = tip_theme(light = list(radius = 14, font = "Menlo, Consolas, monospace")))

# The same preset in the team's green, with a second set of colours for dark pages
team <- tip_style(
  "sober",
  theme = tip_theme(
    light = list(bg = "#dcfce7", text = "#14532d"),
    dark = list(bg = "#052e16", text = "#dcfce7")
  )
)

report <- list(name = "Monthly report", note = "Built from 12 files")

# A button with the report's tip. It can be pinned, so that the three looks can be compared side by side
report_button <- function(id, label, ...) {
  div(
    style = "margin-bottom: 3.5rem",
    tip_on(actionButton(id, label), template = "report", record = report, placement = "right", pin = TRUE, ...)
  )
}

demo <- tagList(
  use_hovercraft(max_pins = 3),
  tip_define(report = tip_template(tip_title("{{ name }}"), tip_text("{{ note }}"))),
  report_button("themed", "Theme only"),
  report_button("edited", "Two values changed", style = mono),
  report_button("green", "Team colours", style = team)
)

ui <- bslib::page_fluid(theme = theme, bslib::input_dark_mode(), demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
