# The pulse: a glow around an item whose tip is worth seeing, drawn by hovercraft's own layer (inst/pulse/) on the
# engine's attributes and events; it never changes the engine. `pulse = TRUE` on tip_on() and tip_spec() marks the item.

tip_pulse_attribute <- function() paste0("data-", tip_names()$prefix, "-pulse")

tip_pulse_look_attribute <- function() paste0(tip_pulse_attribute(), "-look")

# The speed word of a style, `tip_motion(speed = )`, as the layer reads it, walking up from the item like the look.
tip_pulse_speed_attribute <- function() paste0(tip_pulse_attribute(), "-speed")

# What each speed word multiplies the pulse's durations by: the hovercraft tip engine's own multipliers for the same
# words (its motion speeds, `parts$motion$speeds` in its page contract), so one setting slows or quickens a tip and a
# pulse alike. `normal` is today's durations.
tip_pulse_speeds <- function() unlist(tip_contract()$parts$motion$speeds)

# The looks of the pulse, the first being the default: the words of the engine's preset field `pulse`. hovercraft's own
# layer draws them (inst/pulse/pulse.css); the engine only carries a preset's choice.
tip_pulse_looks <- function() unlist(tip_size_field("pulse")$values)

# `pulse` of tip_on() and tip_spec(): TRUE or FALSE, or one look, which also turns the pulse on. NULL, or the look.
tip_check_pulse <- function(x, arg = "pulse", call = rlang::caller_env()) {
  if (isTRUE(checkmate::check_flag(x))) {
    return(invisible(NULL))
  }
  if (!isTRUE(checkmate::check_choice(x, tip_pulse_looks()))) {
    tip_abort(
      c(
        "{.arg {arg}} must be {.code TRUE}, {.code FALSE} or one of the looks {.val {tip_pulse_looks()}}.",
        i = "A look turns the pulse on and says how it is drawn."
      ),
      class = "hovercraft_error_argument",
      call = call
    )
  }
  x
}

# What the layer writes on an item whose glow has stopped. The pulse attribute itself is R's and the table
# layer's, and is
# never overwritten.
tip_pulse_seen_attribute <- function() paste0(tip_pulse_attribute(), "-seen")

# The accent colour of each preset that has one, light and dark, as the private variables inst/pulse/pulse.css reads
# (inst/pulse/presets.css, which test-pulse.R holds to this function). The engine writes a preset's accent
# on the tip's box,
# not on the item, so the glow reads it from here.
tip_pulse_css <- function() {
  preset <- tip_attribute("preset")
  rules <- lapply(tip_preset_names(), function(name) {
    file <- tip_preset_file(name)
    light <- file$light$accent
    if (is.null(light)) {
      return(NULL)
    }
    dark <- tolower(file$dark$accent %||% light)
    sprintf("[%s=\"%s\"] {\n  --hc-pulse-light: %s;\n  --hc-pulse-dark: %s;\n}\n", preset, name, tolower(light), dark)
  })
  # The nearest preset wins by inheritance, and a preset with no accent, or none, gives the default back.
  clear <- sprintf("[%s] {\n  --hc-pulse-light: initial;\n  --hc-pulse-dark: initial;\n}\n", preset)
  paste(c(clear, unlist(rules)), collapse = "")
}

# The look each preset carries, by the preset's name: the `pulse` key of its file, where it has one of the
# five looks. No
# preset of the engine carries one yet. The layer takes it from here, since the engine does not draw the pulse.
tip_pulse_preset_looks <- function() {
  looks <- lapply(stats::setNames(nm = tip_preset_names()), function(name) tip_preset_file(name)[["pulse"]])
  Filter(function(look) isTRUE(checkmate::check_choice(look, tip_pulse_looks())), looks)
}

# The speed each preset carries, by the preset's name: the `speed` of the `motion` key of its file, where it has one.
# The engine reads it in its own code, so the layer takes it from here, as it takes a preset's look.
tip_pulse_preset_speeds <- function() {
  speeds <- lapply(stats::setNames(nm = tip_preset_names()), function(name) {
    motion <- tip_preset_file(name)$motion
    if (is.list(motion)) motion$speed
  })
  Filter(function(speed) isTRUE(checkmate::check_choice(speed, names(tip_pulse_speeds()))), speeds)
}

tip_pulse_dependency <- function() {
  contract <- tip_contract()
  config <- list(
    pulse = tip_pulse_attribute(),
    seen = tip_pulse_seen_attribute(),
    look = tip_pulse_look_attribute(),
    looks = tip_pulse_looks(),
    preset = tip_attribute("preset"),
    presetLooks = tip_pulse_preset_looks(),
    speed = tip_pulse_speed_attribute(),
    speeds = as.list(tip_pulse_speeds()),
    presetSpeeds = tip_pulse_preset_speeds(),
    shape = paste0(tip_pulse_attribute(), "-shape"),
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
