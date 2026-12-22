library(shiny)
library(hovercraft)

clinics <- data.frame(
  clinic = c("Northside", "Riverbend", "Hillcrest", "Old Mill"),
  patients = c(412, 268, 530, 305),
  wait_days = c(6, 14, 9, 21)
)

ui <- bslib::page_fluid(
  actionButton("longest", "Show the longest wait"),
  DT::DTOutput("clinics")
)

server <- function(input, output, session) {
  output$clinics <- DT::renderDT(
    DT::datatable(clinics, rownames = FALSE, options = list(dom = "t")) |>
      # The table needs an id, so the server can name it
      tip_table(
        rows = "**{{ clinic }}**: {{ wait_days }} days to the next free slot",
        id = "clinics",
        # Below the row, so the tip leaves the row's numbers in view
        placement = "bottom"
      )
  )
  observeEvent(input$longest, {
    # row is the row's place in the data, counted from 1, not its place on the screen
    tip_show("clinics", row = which.max(clinics$wait_days))
  })
}

shinyApp(ui, server)
