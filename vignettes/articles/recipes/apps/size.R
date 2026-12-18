library(shiny)
library(hovercraft)

roomy <- tip_style(gap = 14, max_width = 220, pin_width = 320)

demo <- tagList(
  tip_on(
    actionButton("note", "Read the note"),
    "The check compares every column with the last run, and lists each change with its row and the old value.",
    style = roomy
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
