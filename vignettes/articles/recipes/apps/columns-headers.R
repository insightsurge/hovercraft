library(shiny)
library(hovercraft)

scores <- data.frame(team = c("Owls", "Foxes", "Hares"), wins = c(7, 5, 4), note = c("Top", "Late", "New"))

demo <- tagList(
  tip_table(
    DT::datatable(scores, rownames = FALSE, options = list(dom = "t")),
    cells = list(note = tip_spec("**{{ team }}**: {{ note }} of the league", placement = "right")),
    headers = c(wins = "Games won this season"),
    marker = "corner"
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
