library(shiny)
library(hovercraft)

demo <- tagList(
  # The page's words: a word left out keeps its built-in one
  use_hovercraft(labels = c(copy = "Copy command", copied = "Command copied", close = "Dismiss", more = "Read on")),
  tip_define(
    backup = tip_template(
      tip_title("{{ job }}"),
      tip_text("Run it again from the server's shell."),
      tip_code("command", language = "bash", copy = TRUE)
    )
  ),
  tip_on(
    actionButton("backup", "Nightly backup"),
    template = "backup",
    record = list(job = "Nightly backup", command = "backup --target clinic-7 --keep 14"),
    id = "backup",
    pin = TRUE,
    more = "Keeps the last 14 copies and removes the older ones."
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
