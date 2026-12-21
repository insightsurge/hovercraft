library(shiny)
library(hovercraft)

jobs <- data.frame(
  job = c("Nightly load", "Weekly report", "Backup"),
  owner = c("Ana", "Ben", "Cy"),
  minutes = c(42, 18, 95),
  failures = c(0, 2, 1)
)

demo <- tagList(
  # style = "bootstrap5" makes a table outside a Shiny render follow the page's light and dark mode
  DT::datatable(jobs, rownames = FALSE, options = list(dom = "t"), style = "bootstrap5") |>
    tip_table(
      rows = tip_spec(
        tip_template(
          tip_title("{{ job }}"),
          tip_fields(Owner = "{{ owner }}", Minutes = "{{ minutes }}", Failures = "{{ failures }}")
        ),
        # A pinned row opens as a card under its row, and the row stays where it is
        pin = TRUE,
        to = "in_place"
      ),
      # The table's own count of pinned rows, outside the page's; it needs the id
      id = "jobs",
      max_pins = 2
    )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
