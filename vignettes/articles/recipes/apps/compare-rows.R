library(shiny)
library(hovercraft)

scores <- data.frame(
  team = c("Owls", "Foxes", "Hares"),
  wins = c(7, 5, 4),
  coach = c("Ada", "Ben", "Cy"),
  home = c("North", "South", "East")
)

demo <- tagList(
  tip_table(
    DT::datatable(scores, rownames = FALSE, options = list(dom = "t")),
    rows = tip_spec(
      "**{{ team }}**: {{ wins }} wins, coached by {{ coach }}, plays at {{ home }}",
      pin = TRUE,
      to = "in_place"
    ),
    id = "teams",
    max_pins = 2
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
