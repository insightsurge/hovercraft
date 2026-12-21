library(shiny)
library(hovercraft)

sites <- c(north = "North", south = "South", east = "East")
visits <- c(
  north = "26 visits this week, 22 last week",
  south = "17 this week, 19 last week",
  east = "21 this week, 21 last week"
)

# events = "pin" makes the tip send input$<id>_pin; the id is the button's own
site <- function(id) {
  tip_on(
    actionButton(id, sites[[id]]),
    paste0("**", sites[[id]], "**: ", visits[[id]]),
    pin = TRUE,
    events = "pin",
    placement = "right"
  )
}

ui <- bslib::page_fluid(
  use_hovercraft(max_pins = 3),
  div(
    class = "d-flex flex-column align-items-start",
    style = "gap: 2.5rem; width: 8rem; padding-top: 1rem",
    lapply(names(sites), site)
  ),
  div(class = "mt-4", textOutput("now"), textOutput("last"))
)

server <- function(input, output, session) {
  # input$north_pinned is TRUE while North's tip is pinned and FALSE after
  output$now <- renderText({
    open <- vapply(names(sites), function(id) isTRUE(input[[paste0(id, "_pinned")]]), logical(1))
    if (any(open)) paste("Pinned now:", paste(sites[open], collapse = ", ")) else "Nothing is pinned"
  })

  # input$north_pin says what happened last: state, and by whom
  last <- reactiveVal("No pin yet")
  lapply(names(sites), function(id) {
    observeEvent(input[[paste0(id, "_pin")]], {
      event <- input[[paste0(id, "_pin")]]
      last(paste0("Last event: ", sites[[id]], " ", event$state, " (by the ", event$by, ")"))
    })
  })
  output$last <- renderText(last())
}

shinyApp(ui, server)
