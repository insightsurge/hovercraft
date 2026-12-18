library(shiny)
library(hovercraft)

demo <- tagList(
  tip_define(
    status = tip_template(
      tip_title("{{ label }}"),
      tip_badge("{{ status }}", status = "{{ tone }}"),
      tip_fields(Records = "{{ records | number:0 }}", Differences = "{{ differences | number:0 }}")
    )
  ),
  tip_on(
    actionButton("adae", "ADAE"),
    template = "status",
    record = list(label = "ADAE", status = "Check", tone = "warning", records = 5304, differences = 3)
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
