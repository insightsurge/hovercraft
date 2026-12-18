library(shiny)
library(hovercraft)

joined <- function(how) {
  tip_on(actionButton(paste0("join_", how), how), paste("Joined by", how), style = tip_style(join = how))
}

demo <- div(
  style = "display: flex; gap: 1rem; flex-wrap: wrap; padding-bottom: 4rem",
  lapply(c("arrow", "line", "curve", "highlight"), joined)
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
