library(shiny)
library(hovercraft)

# The preset "modern" with two values changed: square corners and a serif typeface. The rest stays as it was.
square <- tip_style("modern", theme = tip_theme(light = list(radius = 0, font = "Georgia, serif")))

report <- list(name = "Monthly report", note = "Built from 12 files")

demo <- tagList(
  tip_define(report = tip_template(tip_title("{{ name }}"), tip_text("{{ note }}"))),
  div(
    style = "margin-bottom: 90px",
    tip_on(
      actionButton("shipped", "As shipped"),
      template = "report",
      record = report,
      style = "modern",
      placement = "right",
      pin = TRUE
    )
  ),
  div(
    style = "margin-bottom: 90px",
    tip_on(actionButton("edited", "Edited"), template = "report", record = report, style = square, placement = "right")
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
