library(shiny)
library(hovercraft)

# tabindex = "0" lets the keyboard reach a tip on plain words
word <- function(text, tip, marker) {
  tip_on(span(text, tabindex = "0"), tip, marker = marker)
}

demo <- tagList(
  p(
    "Change from",
    word("baseline", "The last value before the first dose", "underline"),
    "is shown for each",
    word("responder", "A subject whose score fell by half or more", tip_marker("underline", line = "wavy")),
    br(),
    "in the",
    word("safety set", "Everyone who took at least one dose", "icon")
  ),
  # A corner suits a box or a table cell better than a word
  tip_on(
    div("Open queries: 14", class = "card card-body d-inline-block", tabindex = "0"),
    "3 are older than a week",
    marker = "corner"
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
