library(shiny)
library(hovercraft)

scores <- data.frame(team = c("Owls", "Foxes", "Hares"), wins = c(7, 5, 4))

ui <- bslib::page_fluid(
  actionButton("leader", "Show the leader"),
  DT::DTOutput("table")
)

server <- function(input, output, session) {
  output$table <- DT::renderDT(
    DT::datatable(scores, rownames = FALSE, options = list(dom = "t")) |>
      tip_table(rows = "**{{ team }}**: {{ wins }} wins", id = "scores")
  )
  observeEvent(input$leader, tip_show("scores", row = which.max(scores$wins)))
}

shinyApp(ui, server)
