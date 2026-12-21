library(shiny)
library(hovercraft)

demo <- div(
  style = "display: flex; gap: 0.5rem; padding: 1rem 0 7rem",
  # A short tip, and a More button that opens the rest in the same tip
  tip_on(
    actionButton("export", "Export"),
    "Saves the table as a CSV file",
    more = paste(
      "One row for each visit in the current filter.",
      "Dates are written year-month-day, and the columns follow the order on screen."
    )
  ),
  # tip_more() chooses when the rest shows, and what the control says
  tip_on(
    actionButton("print", "Print"),
    "Prints the table",
    more = tip_more(
      "Sets the page to landscape and leaves out the filter box.",
      label = c(more = "Details", less = "Fewer details"),
      as = "link"
    )
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
