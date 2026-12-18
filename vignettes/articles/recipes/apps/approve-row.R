library(shiny)
library(hovercraft)

requests <- data.frame(
  request = c("R-101", "R-102", "R-103", "R-104"),
  team = c("Owls", "Foxes", "Hares", "Wrens"),
  amount = c(1200, 450, 3800, 760)
)

ui <- bslib::page_fluid(
  uiOutput("decision_form"),
  textOutput("decided"),
  DT::DTOutput("queue")
)

server <- function(input, output, session) {
  output$queue <- DT::renderDT(
    DT::datatable(requests, rownames = FALSE, options = list(dom = "t")) |>
      tip_table(
        rows = tip_spec(
          tip_template(tip_title("{{ request }}: {{ team }}"), tip_output("decision_form")),
          pin = TRUE,
          events = "pin",
          # The pinned tip opens as a card under its row
          to = "in_place"
        ),
        id = "requests",
        # One row at a time: the form is one Shiny output, and one output sits in one place
        max_pins = 1
      )
  )
  # The pinned row, from the table's pin input
  row <- reactiveVal(NULL)
  observeEvent(input$requests_pin, {
    if (input$requests_pin$state == "pinned") row(input$requests_pin$row)
  })
  output$decision_form <- renderUI({
    req(row())
    tagList(
      radioButtons("verdict", NULL, c("Approve", "Reject"), inline = TRUE),
      actionButton("decide", "Save")
    )
  })
  output$decided <- renderText({
    req(input$decide)
    isolate(paste0(requests$request[[row()]], ": ", tolower(input$verdict), "d"))
  })
}

shinyApp(ui, server)
