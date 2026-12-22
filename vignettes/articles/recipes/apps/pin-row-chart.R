library(shiny)
library(hovercraft)

clinics <- data.frame(
  clinic = c("North", "South", "Old Mill", "Riverside"),
  lead = c("Dr Shah", "Dr Okafor", "Dr Lind", "Dr Evans"),
  visits = c(26, 10, 15, 26)
)
# Visits in each of the last eight weeks, one line per clinic, in the table's order
weekly <- rbind(
  c(12, 15, 14, 18, 21, 19, 24, 26),
  c(19, 18, 16, 17, 13, 14, 11, 10),
  c(8, 9, 9, 12, 11, 14, 13, 15),
  c(22, 21, 24, 23, 25, 24, 27, 26)
)
# What the table has no room for, kept in columns it hides and shown in the pinned row's card
clinics$change <- sprintf("%+d", weekly[, 8] - weekly[, 7])
clinics$busiest <- apply(weekly, 1, max)

ui <- bslib::page_fluid(
  bslib::layout_columns(
    DT::DTOutput("table"),
    div(textOutput("chart_title", container = h5), plotOutput("chart", height = "240px"))
  )
)

server <- function(input, output, session) {
  output$table <- DT::renderDT(
    DT::datatable(
      clinics,
      rownames = FALSE,
      selection = "none",
      # Hide `change` and `busiest`, the fourth and fifth columns (counted from 0)
      options = list(dom = "t", columnDefs = list(list(visible = FALSE, targets = 3:4)))
    ) |>
      tip_table(
        rows = tip_spec(
          tip_template(
            tip_title("{{ clinic }}"),
            tip_fields("Change on last week" = "{{ change }}", "Busiest of eight weeks" = "{{ busiest }} visits")
          ),
          pin = TRUE,
          # Tell the server when a row is pinned or closed
          events = "pin",
          # The pinned tip sits under its row, so a click on the chart does not close it
          to = "in_place"
        ),
        # The inputs are named after it: input$clinics_pin and input$clinics_pinned
        id = "clinics"
      )
  )

  # The pinned row's number in `clinics`, or NULL when nothing is pinned
  pinned_row <- reactive({
    pinned <- input$clinics_pinned
    if (length(pinned)) pinned[[length(pinned)]]$row
  })
  output$chart_title <- renderText({
    if (is.null(pinned_row())) {
      "Pin a row to chart its visits"
    } else {
      paste0(clinics$clinic[pinned_row()], ": visits a week")
    }
  })
  output$chart <- renderPlot(
    {
      req(pinned_row())
      par(mar = c(4, 4, 1, 1))
      plot(
        weekly[pinned_row(), ],
        type = "b",
        pch = 19,
        col = "#C2255C",
        xlab = "Week",
        ylab = "Visits",
        ylim = range(0, weekly)
      )
    },
    res = 96
  )
}

shinyApp(ui, server)
