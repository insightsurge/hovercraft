library(shiny)
library(hovercraft)

datasets <- data.frame(
  label = c("ADSL", "ADAE", "ADLB"),
  records = c(254, 5304, 48120),
  differences = c(0, 3, 12)
)

demo <- tagList(
  tip_define(
    diff = tip_template(
      tip_title("{{ label }}"),
      tip_text("{{ differences | number:0 }} differences in {{ records | number:0 }} records")
    )
  ),
  lapply(seq_len(nrow(datasets)), function(i) {
    tip_on(actionButton(paste0("ds_", i), datasets$label[[i]]), template = "diff", record = datasets[i, ])
  })
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
