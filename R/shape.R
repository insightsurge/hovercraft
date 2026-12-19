# The shape of the tip box: a plain word of `tip_style(shape = )`. It is the engine's preset key `shape`, which the
# engine also reads as a page and tag setting (`--<prefix>-tip-shape`); R writes it the way it writes `gap`, and the
# engine decides which value wins. The words come from the engine's page contract (tip.json), never typed here.

tip_shape_names <- function() unlist(tip_size_field("shape")$values)

# `shape =`: NULL, or one of the shapes the engine draws.
tip_style_shape <- function(x, arg, call) {
  if (is.null(x)) {
    return(NULL)
  }
  tip_arg_string(x, arg, call = call)
  known <- tip_shape_names()
  if (!x %in% known) {
    tip_style_abort(
      c(
        "{.arg {arg}} is {.val {x}}, which is not a shape.",
        i = paste0("The choices are ", paste0("{.val ", known, "}", collapse = ", "), ".", tip_near(x, known))
      ),
      class = "hovercraft_error_style_shape",
      call = call
    )
  }
  x
}

# The engine's page and tag setting for a style's shape, as the value of its CSS variable, named by the engine's own
# setting name (the preset field's `maps_to`).
tip_shape_values <- function(style) {
  if (is.null(style$shape)) {
    return(list())
  }
  stats::setNames(list(style$shape), tip_size_field("shape")$maps_to)
}
