library(shiny)
library(hovercraft)

site <- function(id, name, visits) {
  tip_on(actionButton(id, name), paste0("**", name, "**: ", visits, " visits this week"), id = id, pin = TRUE)
}

demo <- div(
  style = "display: flex; gap: 6rem; padding-bottom: 5rem",
  use_hovercraft(max_pins = 3, keys = c(more = FALSE)),
  site("north", "North", 26),
  site("south", "South", 17),
  site("east", "East", 21)
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
