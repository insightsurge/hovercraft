# The pulse: a glow around an item whose tip is worth seeing, drawn by hovercraft's own layer (inst/pulse/) on the
# engine's attributes and events; it never changes the engine. `pulse = TRUE` on tip_on() and tip_spec() marks the item.

tip_pulse_attribute <- function() paste0("data-", tip_names()$prefix, "-pulse")

tip_pulse_dependency <- function() {
  config <- list(pulse = tip_pulse_attribute(), id = tip_attribute("id"))
  # The names are data in a <meta>, which inst/pulse/pulse.js reads when it loads; no inline script starts it.
  htmltools::htmlDependency(
    name = "hovercraft-pulse",
    version = tip_package_version(),
    src = "pulse",
    package = "hovercraft",
    script = "pulse.js",
    stylesheet = "pulse.css",
    meta = list("hovercraft-pulse-config" = tip_meta_value(config)),
    all_files = FALSE
  )
}
