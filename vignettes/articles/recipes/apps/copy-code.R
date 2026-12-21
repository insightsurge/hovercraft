library(shiny)
library(hovercraft)

demo <- tagList(
  tip_define(
    rerun = tip_template(
      tip_title("{{ name }}"),
      # copy = TRUE puts a Copy button under the code
      tip_code("call", language = "r", copy = TRUE)
    )
  ),
  div(
    style = "padding-top: 1rem",
    tip_on(
      actionButton("rerun", "How to rerun"),
      template = "rerun",
      record = list(name = "Rerun the import", call = "import_visits(since = \"2026-12-01\")"),
      # The Copy button lives in a tip that stays open, so the tag needs pin = TRUE; id names the inputs
      id = "rerun_tip",
      pin = TRUE,
      # Ask for an input each time Copy is pressed
      events = "copy"
    )
  ),
  # Under the open tip, which would cover it
  div(style = "margin-top: 11rem", textOutput("copied"))
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {
  output$copied <- renderText({
    req(input$rerun_tip_copy)
    if (isTRUE(input$rerun_tip_copy$ok)) "Copied the code" else "The browser did not copy the code"
  })
}

shinyApp(ui, server)
