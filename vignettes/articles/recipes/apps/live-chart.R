library(shiny)
library(hovercraft)

visits <- data.frame(
  week = 1:8,
  north = c(12, 15, 14, 18, 21, 19, 24, 26),
  south = c(9, 8, 11, 10, 13, 15, 14, 17)
)

ui <- bslib::page_fluid(
  # keep_alive = FALSE: the plot is drawn when the tip opens and thrown away when it closes
  tip_define(
    trend = tip_template(tip_title("{{ site }}: visits a week"), tip_output("trend_plot", keep_alive = FALSE))
  ),
  plotOutput("trend_plot", width = "280px", height = "160px"),
  tip_on(
    actionButton("north", "North clinic"),
    template = "trend",
    record = list(site = "North"),
    id = "north",
    events = "hint",
    pin = FALSE
  ),
  tip_on(
    actionButton("south", "South clinic"),
    template = "trend",
    record = list(site = "South"),
    id = "south",
    events = "hint",
    pin = FALSE
  )
)

server <- function(input, output, session) {
  # One plot for both buttons: the hint inputs say which tip is open
  site <- reactiveVal("north")
  observeEvent(input$north_hint, if (input$north_hint$state == "shown") site("north"))
  observeEvent(input$south_hint, if (input$south_hint$state == "shown") site("south"))
  output$trend_plot <- renderPlot(
    {
      par(mar = c(4, 4, 1, 1))
      plot(visits$week, visits[[site()]], type = "b", pch = 19, col = "#C2255C", xlab = "Week", ylab = "Visits")
    },
    res = 96
  )
}

shinyApp(ui, server)
