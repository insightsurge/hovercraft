library(shiny)
library(hovercraft)

# The same tip on five buttons, each joined to its button in another way
joined <- function(id, join, text) {
  tip_on(actionButton(id, id), text, style = tip_style(join = join, gap = 18), placement = "bottom")
}

demo <- div(
  style = "display: flex; gap: 0.75rem; flex-wrap: wrap; padding: 1rem 0 6rem",
  joined("arrow", "arrow", "A small arrow, as every tip has unless you say otherwise"),
  joined("line", "line", "A straight line from the tip to its button"),
  joined("leader", "leader", "An elbow that ends in a dot on the button"),
  joined("curve", "curve", "A soft S between the tip and its button"),
  # tip_join() adds a size, where along the button the join lands and its colour
  joined(
    "tuned",
    tip_join("curve", size = 3, anchor = "start", colour = c(light = "#b45309", dark = "#fcd34d")),
    "The same curve, thicker, near the start of the button and in amber"
  )
)

ui <- bslib::page_fluid(demo)

server <- function(input, output, session) {}

shinyApp(ui, server)
