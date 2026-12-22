library(shiny)
library(hovercraft)

visits <- data.frame(
  clinic = c("North", "South", "Old Mill", "Riverside"),
  booked = c(610, 480, 330, 420),
  missed = c(58, 61, 32, 50)
)

# The two columns the figure divides, named once: the line, the counts and their words all come from these
part <- "missed"
whole <- "booked"
# The figure's line of code. It is run for the number on the page and shown in the tip, so the two cannot differ
line <- bquote(round(100 * sum(visits[[.(part)]]) / sum(visits[[.(whole)]]), 1))
missed_percent <- eval(line)

demo <- tagList(
  tags$p(class = "mb-1", "Booked visits missed in November"),
  tip_on(
    # A plain box takes pin = "click". tabindex lets the keyboard reach it, role and label tell a screen reader
    tags$div(
      class = "display-4 fw-bold d-inline-block",
      tabindex = "0",
      role = "group",
      `aria-label` = paste0(missed_percent, "%, how this figure was made"),
      paste0(missed_percent, "%")
    ),
    template = tip_template(
      tip_title("How this figure was made"),
      tip_text("{{ top | number:0 }} {{ part }} ÷ {{ bottom | number:0 }} {{ whole }} = **{{ share | percent:1 }}**"),
      tip_fields(Source = "{{ source }}", Clinics = "{{ clinics | number:0 }}"),
      tip_code("code", language = "r", copy = TRUE)
    ),
    record = list(
      top = sum(visits[[part]]),
      part = part,
      bottom = sum(visits[[whole]]),
      whole = whole,
      share = missed_percent / 100,
      source = "visits, 1 to 30 November",
      clinics = nrow(visits),
      code = deparse1(line)
    ),
    # A dotted line says the number has something behind it
    marker = "underline",
    pin = "click",
    # Room for the whole line of code in the pinned tip
    style = tip_style(pin_width = 580),
    id = "missed"
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
