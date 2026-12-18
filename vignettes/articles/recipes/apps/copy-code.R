library(shiny)
library(hovercraft)

demo <- tagList(
  tip_define(cmd = tip_template(tip_title("{{ name }}"), tip_code("call", language = "r", copy = TRUE))),
  tip_on(
    actionButton("rerun", "How to rerun"),
    template = "cmd",
    record = list(name = "Rerun the import", call = "import_all(since = \"2026-12-01\")"),
    id = "rerun",
    pin = TRUE
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
