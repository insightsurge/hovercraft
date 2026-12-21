library(shiny)
library(hovercraft)

# For the whole page: a ring pulse in magenta, and a lighter magenta when the page is dark
demo <- tagList(
  use_hovercraft(
    style = tip_style(pulse = "ring", theme = tip_theme(pulse = c(light = "#c026d3", dark = "#f0abfc")))
  ),
  div(
    style = "display: flex; gap: 0.5rem; padding: 1rem 0 4rem",
    actionButton("save", "Save"),
    # pulse = TRUE draws the page's look until the reader rests on the button
    tip_on(actionButton("excel", "Export to Excel"), "Saves the table as an **Excel** file", pulse = TRUE),
    # A look given here beats the page's look, and turns the pulse on
    tip_on(actionButton("share", "Share a link"), "Copies a link to this view", pulse = "dot")
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
