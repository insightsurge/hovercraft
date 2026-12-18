library(shiny)
library(hovercraft)

demo <- tagList(
  p(
    "The ",
    tip_on(span("baseline", tabindex = "0"), "The first **screening** value", marker = "underline"),
    " is compared with the ",
    tip_on(
      span("last visit", tabindex = "0"),
      "The visit closest to week 12",
      marker = tip_marker("underline", line = "dashed")
    ),
    "."
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
