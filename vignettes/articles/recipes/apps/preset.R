library(shiny)
library(hovercraft)

# One name sets the look of every tip on the page: change it and run the app again
look <- "modern"

demo <- tagList(
  use_hovercraft(style = look),
  # The names that the hovercraft you have installed knows
  p("Presets:", paste(tip_presets()$name, collapse = ", "), style = "max-width: 22rem"),
  tip_define(
    study = tip_template(
      tip_title("{{ name }}"),
      tip_fields(Subjects = "{{ subjects | number:0 }}", Sites = "{{ sites | number:0 }}")
    )
  ),
  tip_on(
    actionButton("study", "Study A"),
    template = "study",
    record = list(name = "Study A", subjects = 240, sites = 12)
  ),
  tip_on(actionButton("refresh", "Refresh"), "Reads the data **again**")
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
