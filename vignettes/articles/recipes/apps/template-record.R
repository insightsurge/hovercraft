library(shiny)
library(hovercraft)

clinics <- data.frame(
  clinic = c("North clinic", "Harbour clinic", "Hill clinic"),
  region = c("North", "Coast", "Uplands"),
  visits = c(1240, 860, 2310),
  missed = c(96, 41, 252)
)
clinics$rate <- clinics$missed / clinics$visits

demo <- tagList(
  # The template is written once, with a {{ field }} wherever a value goes
  tip_define(
    attendance = tip_template(
      tip_title("{{ clinic }}"),
      tip_text("{{ missed | number:0 }} of {{ visits | number:0 }} visits missed ({{ rate | percent:1 }})")
    )
  ),
  # Each button names the template and gives its own row
  div(
    style = "padding-top: 1rem",
    lapply(seq_len(nrow(clinics)), function(i) {
      tip_on(
        actionButton(paste0("clinic_", i), clinics$clinic[[i]]),
        template = "attendance",
        record = clinics[i, ]
      )
    })
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
