library(shiny)
library(hovercraft)

sites <- data.frame(
  site = c("Leeds", "Bristol", "Oxford", "Cardiff"),
  enrolled = c(48, 62, 35, 27),
  dropped = c(3, 9, 2, 5),
  lead = c("Dr Shah", "Dr Okafor", "Dr Lind", "Dr Evans")
)

demo <- tagList(
  # style = "bootstrap5" makes a table outside a Shiny render follow the page's light and dark mode
  # (inside renderDT() DT picks it from the page's bslib theme)
  DT::datatable(sites, rownames = FALSE, options = list(dom = "t"), style = "bootstrap5", width = "34rem") |>
    tip_table(
      # One entry per column; a column with no entry has no cell tip
      cells = list(
        site = "{{ lead }} leads **{{ site }}**",
        dropped = tip_spec(
          "**{{ site }}**: {{ dropped }} of {{ enrolled }} left before the last visit",
          placement = "bottom"
        )
      ),
      # A header has no row to read from, so its tip is plain words
      headers = c(
        enrolled = "People who gave consent and came to a first visit",
        dropped = "People who left the study before the last visit"
      ),
      # A small triangle in each cell and header that has a tip
      marker = "corner"
    )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
