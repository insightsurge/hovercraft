library(shiny)
library(hovercraft)

# The glossary: one row for each measure. A real app might read it from a file the study team keeps
glossary <- data.frame(
  id = c("screen_failure", "dropout"),
  term = c("Screen failure rate", "Dropout rate"),
  value = c("18%", "6%"),
  short = c("Screened patients who did not join the study", "Patients who left the study early"),
  rule = c("screen failures divided by patients screened", "patients who left divided by patients who joined"),
  leaves_out = c(
    "patients still in screening. A patient screened twice counts once",
    "patients who moved to another site of the study"
  ),
  source = c("screening log, study protocol section 5.2", "end of study form, study protocol section 7.1")
)

# The long form, the same for every measure. It is filled from the measure's row
full <- "- **Rule:** {{ rule }}
- **Leaves out:** {{ leaves_out }}
- **Source:** {{ source }}"

# A measure on the dashboard: its value, and under it its name, which holds the definition. The tip opens below
measure <- function(i) {
  entry <- as.list(glossary[i, ])
  div(
    div(class = "h2 mb-0", entry$value),
    tip_on(
      tags$button(type = "button", class = "btn btn-link p-0", entry$term),
      "{{ short }}",
      record = entry,
      # pin = TRUE in both places: More also pins the tip, so the long form stays while it is read
      more = tip_more(full, pin = TRUE),
      id = entry$id,
      pin = TRUE
    )
  )
}

demo <- div(
  class = "d-flex flex-wrap gap-5",
  style = "padding: 1rem 0 14rem",
  lapply(seq_len(nrow(glossary)), measure)
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
