library(shiny)
library(hovercraft)

# The tips' own colours: one list for a light page and one for a dark page
brand <- tip_theme(
  light = list(bg = "#14532d", text = "#ffffff", radius = 10),
  dark = list(bg = "#bbf7d0", text = "#052e16")
)

demo <- tagList(
  use_hovercraft(style = brand),
  tip_on(actionButton("publish", "Publish"), "Sends the report to the **finance** team")
)

# input_dark_mode() is the switch that turns the page, and so the tips, dark
ui <- bslib::page_fluid(bslib::input_dark_mode(), demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
