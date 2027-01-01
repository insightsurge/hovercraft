# The engine's names inside the text a test sends to a page. A test never types an attribute name or spells out which
# tip is on show: it writes a marker, and this fills in the name the engine under test uses, so a selector or a script
# follows the contract. Every function of a page (`local_page()`) does it by itself. `text` may be a vector.
#   <attr:id>   the attribute with this key in tip.json's `attributes`: "tr[<attr:id>]", "getAttribute('<attr:open>')"
#   <tip>       a tip on show, a hint or a pin: "<tip> .hc-tip-title"
#   <hint>      the hint on show
#   <pin>       a pinned tip on show
with_attrs <- function(text) {
  keys <- unique(unlist(regmatches(text, gregexpr("<attr:[a-z_]+>", text)), use.names = FALSE))
  for (marker in keys) {
    text <- gsub(marker, engine_attribute(substr(marker, 7L, nchar(marker) - 1L)), text, fixed = TRUE)
  }
  shown <- c(
    "<tip>" = ".%1$s:not([hidden])",
    "<hint>" = ".%1$s:not(.%1$s-pin):not([hidden])",
    "<pin>" = ".%1$s-pin:not([hidden])"
  )
  for (marker in names(shown)[vapply(names(shown), function(x) any(grepl(x, text, fixed = TRUE)), NA)]) {
    text <- gsub(marker, sprintf(shown[[marker]], engine_names()$css), text, fixed = TRUE)
  }
  text
}

# Tag attributes named by the engine's keys, for `tags$div(!!!attr_args(preset = "sober"))`: the names of the list
# are the contract's, so a test never types an attribute name.
attr_args <- function(...) {
  args <- list(...)
  stats::setNames(args, vapply(names(args), engine_attribute, ""))
}
