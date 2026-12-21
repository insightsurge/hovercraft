library(shiny)
library(hovercraft)

demo <- div(
  class = "d-flex align-items-start gap-4",
  style = "padding-top: 8rem",
  # A button holds a click of its own, so its tip is pinned by the pin button or the P key
  tip_on(
    actionButton("run", "Run the checks"),
    "Runs three checks:\n\n- Dates are in order\n- No visit is twice\n- Every subject has a site",
    pin = TRUE,
    placement = "top"
  ),
  # A plain tag has nothing else to click, so a click can pin it too
  tip_on(
    div("Clinic 7: 41 visits", class = "border rounded px-3 py-2", tabindex = "0"),
    "**Clinic 7**: 6 more visits than last week.",
    id = "clinic",
    pin = "click",
    placement = "bottom"
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
