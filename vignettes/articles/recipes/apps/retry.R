library(shiny)
library(hovercraft)

ui <- bslib::page_fluid(
  tip_define(report = tip_template(tip_title("{{ label }}"), tip_output("report_text"))),
  textOutput("report_text"),
  tip_on(actionButton("run", "Report"), template = "report", record = list(label = "Report"), id = "run", pin = TRUE)
)

server <- function(input, output, session) {
  tries <- 0
  output$report_text <- renderText({
    # Read the retry input, so a click on Retry runs this again
    input$report_text_retry
    tries <<- tries + 1
    if (tries == 1) {
      stop("The first try fails")
    }
    "The report is ready"
  })
}

shinyApp(ui, server)
