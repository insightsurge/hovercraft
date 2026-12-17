# The pulse: a glow around an item whose tip is worth seeing, drawn by hovercraft's own layer (inst/pulse/) on the
# engine's attributes and events; it never changes the engine. `pulse = TRUE` on tip_on() and tip_spec() marks the item.

tip_pulse_attribute <- function() paste0("data-", tip_names()$prefix, "-pulse")

# The accent colour of each preset that has one, light and dark, as the private variables inst/pulse/pulse.css reads
# (inst/pulse/presets.css, which test-pulse.R holds to this function). The engine writes a preset's accent
# on the tip's box,
# not on the item, so the glow reads it from here.
tip_pulse_css <- function() {
  preset <- tip_attribute("preset")
  pulse <- tip_pulse_attribute()
  rules <- lapply(tip_preset_names(), function(name) {
    file <- tip_preset_file(name)
    light <- tolower(file$light$accent)
    if (is.null(light)) {
      return(NULL)
    }
    dark <- tolower(file$dark$accent %||% light)
    scope <- sprintf("[%s=\"%s\"]", preset, name)
    sprintf(
      "%s [%s],\n%s[%s] {\n  --hc-pulse-light: %s;\n  --hc-pulse-dark: %s;\n}\n",
      scope,
      pulse,
      scope,
      pulse,
      light,
      dark
    )
  })
  paste(unlist(rules), collapse = "")
}

tip_pulse_dependency <- function() {
  contract <- tip_contract()
  config <- list(
    pulse = tip_pulse_attribute(),
    id = tip_attribute("id"),
    template = tip_attribute("template"),
    record = tip_attribute("record"),
    disabled = tip_disabled_class(),
    events = list(hint = contract$events$hint$name, tip = contract$events$tip$name)
  )
  # The names are data in a <meta>, which inst/pulse/pulse.js reads when it loads; no inline script starts it.
  htmltools::htmlDependency(
    name = "hovercraft-pulse",
    version = tip_package_version(),
    src = "pulse",
    package = "hovercraft",
    script = "pulse.js",
    stylesheet = c("pulse.css", "presets.css"),
    meta = list("hovercraft-pulse-config" = tip_meta_value(config)),
    all_files = FALSE
  )
}
