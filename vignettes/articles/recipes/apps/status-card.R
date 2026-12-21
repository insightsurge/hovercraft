library(shiny)
library(hovercraft)

sites <- data.frame(
  site = c("Site 04", "Site 11", "Site 17"),
  status = c("On track", "Behind plan", "Stopped"),
  tone = c("success", "warning", "danger"),
  enrolled = c(48, 19, 7),
  target = c(60, 40, 30),
  last_visit = c("14 Dec", "9 Dec", "2 Nov")
)

demo <- tagList(
  tip_define(
    site = tip_template(
      # The badge takes its colour from the record's tone, and says the same in words
      head = list(tip_title("{{ site }}"), tip_badge("{{ status }}", status = "{{ tone }}")),
      body = tip_fields(
        Enrolled = "{{ enrolled | number:0 }} of {{ target | number:0 }}",
        `Last visit` = "{{ last_visit }}"
      )
    )
  ),
  div(
    style = "padding-top: 1rem",
    lapply(seq_len(nrow(sites)), function(i) {
      tip_on(actionButton(paste0("site_", i), sites$site[[i]]), template = "site", record = sites[i, ])
    })
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
