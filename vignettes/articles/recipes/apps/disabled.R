library(shiny)
library(hovercraft)

demo <- tagList(
  selectInput("dataset", "Dataset", c("Pick one" = "", "Visits", "Labs"), selectize = FALSE),
  tip_on(
    actionButton("run", "Run the check", disabled = TRUE),
    "Checks every column of the dataset",
    when_disabled = "pick a dataset first."
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {
  # Switch the button on once a dataset is picked: the reason goes, the button's own tip comes back
  observeEvent(input$dataset, {
    updateActionButton(session, "run", disabled = !nzchar(input$dataset))
  })
}

shinyApp(ui, server)
