library(shiny)
library(hovercraft)

look <- tip_theme(
  base = tip_base(radius = 10),
  title = tip_font(weight = 700, case = "upper", tracking = 0.04, size = 12),
  code = tip_rect(fill = c("#f1f5f9", dark = "#0f172a"), radius = 6)
)

demo <- tagList(
  tip_define(
    job = tip_template(tip_title("{{ name }}"), tip_text("Runs every night at {{ when }}"), tip_code("command"))
  ),
  tip_on(
    actionButton("job", "Nightly import"),
    template = "job",
    record = list(name = "Nightly import", when = "02:00", command = "Rscript import.R --all"),
    style = look
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
