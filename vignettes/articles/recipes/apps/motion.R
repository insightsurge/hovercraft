library(shiny)
library(hovercraft)

smooth <- tip_style(motion = tip_motion(enter = "rise", across = "glide", delay = 150))

demo <- div(
  style = "display: flex; gap: 0.5rem",
  tip_on(actionButton("cut", "Cut"), "Moves the rows to the clipboard", style = smooth),
  tip_on(actionButton("copy", "Copy"), "Copies the rows", style = smooth),
  tip_on(actionButton("paste", "Paste"), "Adds the rows from the clipboard", style = smooth)
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
