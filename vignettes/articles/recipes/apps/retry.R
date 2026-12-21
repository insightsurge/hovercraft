library(shiny)
library(hovercraft)

ui <- bslib::page_fluid(
  tip_define(
    report = tip_template(
      tip_title("{{ job }}"),
      tip_output("report_text")
    )
  ),
  # The output sits in the page; hovercraft moves it into the tip while the tip is open
  textOutput("report_text"),
  tip_on(
    actionButton("report", "Weekly report"),
    template = "report",
    record = list(job = "Weekly report"),
    id = "report",
    pin = TRUE
  )
)

server <- function(input, output, session) {
  state <- new.env()
  state$tries <- 0
  output$report_text <- renderText({
    # Retry sets this input; reading it makes Shiny run the render again
    input$report_text_retry
    state$tries <- state$tries + 1
    # A source that does not answer the first time
    if (state$tries == 1) {
      stop("The clinic server did not answer")
    }
    "Weekly report: 128 visits at 7 clinics"
  })
}

shinyApp(ui, server)
