library(shiny)
library(hovercraft)

ui <- bslib::page_fluid(
  textOutput("status"),
  tip_on(
    actionButton("export", "Export"),
    "Saves the table as a CSV file",
    id = "export_tip",
    pin = TRUE
  ),
  actionButton("upload", "Upload a file")
)

server <- function(input, output, session) {
  # When the upload is done, open the Export tip and say what changed
  observeEvent(input$upload, {
    tip_update("export_tip", text = "Your file is in. **Export** saves the new rows too.")
    tip_show("export_tip")
  })
  output$status <- renderText({
    req(input$upload)
    "Upload done: 120 new rows"
  })
}

shinyApp(ui, server)
