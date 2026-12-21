library(shiny)
library(hovercraft)

# In pixels: the space from the button to its tip, the widest a hint grows and the widest a pinned tip grows
roomy <- tip_style(gap = 20, max_width = 220, pin_width = 480)

note <- paste(
  "Compares every visit with the last value before the first dose,",
  "then lists each subject whose change is larger than the limit in the plan."
)

demo <- tagList(
  use_hovercraft(style = roomy),
  div(
    style = "margin-bottom: 110px",
    tip_on(actionButton("hint", "Rest on me"), note, placement = "right")
  ),
  div(
    style = "margin-bottom: 110px",
    tip_on(actionButton("pinned", "Pin me"), note, placement = "right", pin = TRUE)
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
