library(shiny)
library(hovercraft)

# Who has looked at the new button's tip, one name on each line. The file is in R's temporary folder, so it lasts
# until R stops. A real app keeps this in its own users store
seen_file <- file.path(tempdir(), "seen-compare.txt")

read_seen <- function() {
  if (file.exists(seen_file)) readLines(seen_file) else character()
}

ui <- bslib::page_fluid(
  use_hovercraft(style = tip_style(pulse = "ring")),
  div(
    # A short menu, one button under another
    style = "display: flex; flex-direction: column; align-items: flex-start; gap: 0.5rem; padding: 1rem 0",
    tip_on(actionButton("refresh", "Refresh"), "Reads the data again"),
    tip_on(actionButton("export", "Export"), "Saves the table as a CSV file"),
    uiOutput("new_button", inline = TRUE)
  )
)

server <- function(input, output, session) {
  # session$user is NULL unless the app runs behind a login
  user <- if (is.null(session$user)) "reader" else session$user
  # Read once, as the page opens, so that the button is not drawn again while the reader is on it
  seen <- user %in% read_seen()

  output$new_button <- renderUI({
    tip_on(
      actionButton("compare", "Compare with last month"),
      "**New:** puts last month's figures beside this month's",
      pulse = !seen,
      events = "hint"
    )
  })

  # The tip has shown: remember it, and the next visit draws the button without the pulse
  observeEvent(input$compare_hint, {
    if (input$compare_hint$state == "shown") {
      writeLines(union(read_seen(), user), seen_file)
    }
  })
}

shinyApp(ui, server)
