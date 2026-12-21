library(shiny)
library(hovercraft)

# For the whole page: a tip rises in, fades out, glides from one button to the next, and waits 150 ms first
demo <- tagList(
  use_hovercraft(style = tip_motion(enter = "rise", exit = "fade", across = "glide", delay = 150)),
  div(
    style = "display: flex; gap: 0.5rem; padding: 1rem 0 4rem",
    tip_on(actionButton("cut", "Cut"), "Moves the selected rows to the clipboard"),
    tip_on(actionButton("copy", "Copy"), "Copies the selected rows"),
    tip_on(actionButton("paste", "Paste"), "Adds the rows from the clipboard below the selection")
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
