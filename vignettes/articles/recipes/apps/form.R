library(shiny)
library(hovercraft)

ui <- bslib::page_fluid(
  # The template holds a Shiny output: the form is drawn by the server, inside the tip
  tip_define(review = tip_template(tip_title("{{ name }}"), tip_output("review_form"))),
  uiOutput("review_form"),
  textOutput("result"),
  tip_on(
    actionButton("open", "Review request 14"),
    template = "review",
    record = list(name = "Request 14"),
    id = "open",
    pin = TRUE
  )
)

server <- function(input, output, session) {
  output$review_form <- renderUI(tagList(
    selectInput("verdict", "Verdict", c("Approve", "Send back"), selectize = FALSE),
    actionButton("save", "Save")
  ))
  output$result <- renderText({
    req(input$save)
    paste("Saved:", isolate(input$verdict))
  })
}

shinyApp(ui, server)
