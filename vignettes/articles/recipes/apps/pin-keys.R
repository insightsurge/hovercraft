library(shiny)
library(hovercraft)

site <- function(id, name, visits) {
  tip_on(
    actionButton(id, name),
    paste0("**", name, "**: ", visits, " visits this week"),
    pin = TRUE,
    placement = "right"
  )
}

demo <- tagList(
  # Up to three tips stay open together, and the P key is left to the app: only the pin button pins
  use_hovercraft(max_pins = 3, keys = c(pin = FALSE)),
  div(
    class = "d-flex flex-column align-items-start",
    style = "gap: 2.5rem; width: 8rem; padding-top: 1rem",
    site("north", "North", 26),
    site("south", "South", 17),
    site("east", "East", 21)
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
