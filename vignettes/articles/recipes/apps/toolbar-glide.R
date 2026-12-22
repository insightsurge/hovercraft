library(shiny)
library(hovercraft)

# A button of the toolbar: an icon and no words, so its tip is the only label it has
tool <- function(id, icon_name, label) {
  tip_on(actionButton(id, NULL, icon = icon(icon_name), class = "btn-outline-primary btn-sm"), label)
}

demo <- tagList(
  # The first tip waits half a second and rises in. From then on one tip travels from button to button, and it
  # fades out when the pointer leaves the row
  use_hovercraft(style = tip_motion(enter = "rise", exit = "fade", across = "glide", delay = 500)),
  div(
    class = "btn-group",
    role = "group",
    `aria-label` = "Table tools",
    style = "margin: 1rem 0 4rem",
    tool("filter", "filter", "Filter the rows"),
    tool("sort", "arrow-down-a-z", "Sort by visit date"),
    tool("columns", "table-columns", "Choose columns"),
    tool("download", "download", "Download as CSV"),
    tool("reload", "rotate", "Reload the data")
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
