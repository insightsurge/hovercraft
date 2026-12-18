library(shiny)
library(hovercraft)

demo <- tagList(
  use_hovercraft(style = tip_style(pulse = "ring", theme = tip_theme(pulse = c("#c026d3", dark = "#f0abfc")))),
  tip_on(actionButton("excel", "New: export to Excel"), "Saves the table as an **Excel** file", pulse = TRUE)
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
