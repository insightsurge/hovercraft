library(shiny)
library(hovercraft)

side <- function(where) {
  tip_on(actionButton(paste0("to_", where), where), paste("Opens to the", where), placement = where)
}

demo <- div(style = "display: flex; gap: 1rem; padding: 3rem 0", lapply(c("top", "bottom", "left", "right"), side))

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
