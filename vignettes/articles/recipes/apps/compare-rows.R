library(shiny)
library(hovercraft)

# The first four columns show in the table. The rest are only for the card
jobs <- data.frame(
  job = c("Nightly load", "Weekly report", "Backup"),
  owner = c("Ana", "Ben", "Cy"),
  minutes = c(42, 18, 95),
  failures = c(0, 2, 1),
  status = c("Healthy", "Failing", "Recovered"),
  tone = c("success", "danger", "warning"),
  last_error = c("None this month", "Mail server refused the login", "Disk full at 23:40 on Sunday"),
  recent_runs = c("ok, ok, ok, ok, ok", "failed, ok, failed, ok, ok", "ok, ok, failed, ok, ok")
)
hidden <- match(c("status", "tone", "last_error", "recent_runs"), names(jobs)) - 1

# A coloured band behind the card's title, and Close in white on it
card <- tip_theme(
  heading = tip_box(fill = c(light = "#1e3a8a", dark = "#1e40af"), colour = "#ffffff", padding = 2, bleed = TRUE),
  buttons = tip_box(fill = "#ffffff", colour = "#1e3a8a")
)

demo <- tagList(
  # style = "bootstrap5" makes a table outside a Shiny render follow the page's light and dark mode
  DT::datatable(
    jobs,
    rownames = FALSE,
    style = "bootstrap5",
    # Short rows, so two open cards fit on one screen
    class = "table-sm table-striped table-hover",
    # No sorting, so no arrows crowd the short header
    options = list(dom = "t", ordering = FALSE, columnDefs = list(list(visible = FALSE, targets = hidden)))
  ) |>
    tip_table(
      rows = tip_spec(
        tip_template(
          tip_title("{{ job }}"),
          # The record says the badge's words and, with `tone`, its colour
          tip_badge("{{ status }}", status = "{{ tone }}"),
          tip_fields("Last error" = "{{ last_error }}", "Last runs, newest first" = "{{ recent_runs }}")
        ),
        style = card,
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
