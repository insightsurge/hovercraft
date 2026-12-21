library(shiny)
library(hovercraft)

# One helper for each part of a tip to change; a part left out keeps its usual look
parts <- tip_theme(
  # The whole tip, and the quieter colour that labels and the foot share
  base = tip_base(radius = 14, muted = c(light = "#5b4b8a", dark = "#c4b5fd")),
  # The title's line as a band across the top
  heading = tip_box(
    fill = c(light = "#4c1d95", dark = "#5b21b6"),
    colour = "#ffffff",
    padding = 10,
    bleed = TRUE
  ),
  # The pin and Close buttons, which sit on the band
  buttons = tip_box(fill = "#ffffff", colour = "#4c1d95"),
  title = tip_font(weight = 700, case = "upper", tracking = 0.05),
  label = tip_font(case = "upper", size = "0.8em"),
  value = tip_font(family = "Menlo, monospace", weight = 600),
  code = tip_box(
    fill = c(light = "#f5f3ff", dark = "#1e1b4b"),
    colour = c(light = "#1e1b4b", dark = "#ede9fe"),
    radius = 4,
    font = tip_font(family = "Menlo, monospace", size = "0.85em")
  )
)

demo <- tagList(
  use_hovercraft(style = parts),
  tip_define(
    job = tip_template(
      head = tip_title("{{ name }}"),
      body = list(
        tip_fields(Owner = "{{ owner }}", Rows = "{{ rows | number:0 }}"),
        tip_code("query", language = "sql")
      ),
      foot = tip_text("Last run {{ last_run }}")
    )
  ),
  tip_on(
    actionButton("job", "Nightly load"),
    template = "job",
    record = list(
      name = "Nightly load",
      owner = "R. Okafor",
      rows = 18250,
      query = "SELECT * FROM visits",
      last_run = "Monday, 02:00"
    ),
    # The hint gets a pin button, and Close once it is pinned
    pin = TRUE
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
