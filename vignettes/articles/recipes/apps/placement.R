library(shiny)
library(hovercraft)

# Where each tip opens, and the words it says
sides <- c(top = "Opens above", bottom = "Opens below", left = "Opens left", right = "Opens right")

side <- function(where, column, row) {
  div(
    style = sprintf("grid-column: %d; grid-row: %d", column, row),
    tip_on(actionButton(paste0("to_", where), where), sides[[where]], placement = where, pin = TRUE)
  )
}

demo <- tagList(
  # Room for four pinned tips, so that all four sides show together
  use_hovercraft(max_pins = 4),
  div(
    style = paste(
      "display: grid; grid-template-columns: repeat(3, auto); justify-content: center;",
      "gap: 3.5rem 3rem; padding: 4rem 0"
    ),
    side("top", 2, 1),
    side("left", 1, 2),
    side("right", 3, 2),
    side("bottom", 2, 3)
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
