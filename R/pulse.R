# The pulse: a glow around an item whose tip is worth seeing, drawn by hovercraft's own layer (inst/pulse/) on the
# engine's attributes and events; it never changes the engine. `pulse = TRUE` on tip_on() and tip_spec() marks the item.

# The attribute that asks for a pulse.
pulse_attribute <- function() layer_name("pulse", "attribute")

# The attribute that holds a pulse's look.
pulse_look_attribute <- function() layer_name("pulse", "look")

# The speed word of a style, `tip_motion(speed = )`, as the layer reads it, walking up from the item like the look.
pulse_speed_attribute <- function() layer_name("pulse", "speed")

# What each speed word multiplies the pulse's durations by: the hovercraft tip engine's own multipliers for the same
# words (its motion speeds, `parts$motion$speeds` in its page contract), so one setting slows or quickens a tip and a
# pulse alike. `normal` is today's durations.
pulse_speeds <- function() unlist(engine_contract()$parts$motion$speeds)

# The looks of the pulse, the first being the default: the words of the engine's preset field `pulse`. hovercraft's own
# layer draws them (inst/pulse/pulse.css); the engine only carries a preset's choice.
pulse_looks <- function() unlist(size_field("pulse")$values)

# `pulse` of tip_on() and tip_spec(): TRUE or FALSE, or one look, which also turns the pulse on. NULL, or the look.
check_pulse <- function(x, arg = "pulse", call = rlang::caller_env()) {
  if (isTRUE(checkmate::check_flag(x))) {
    return(invisible(NULL))
  }
  if (!isTRUE(checkmate::check_choice(x, pulse_looks()))) {
    hc_abort(
      c(
        "{.arg {arg}} must be {.code TRUE}, {.code FALSE} or one of the looks {.val {pulse_looks()}}.",
        i = "A look turns the pulse on and says how it is drawn."
      ),
      class = "hc_error_argument",
      call = call
    )
  }
  x
}

# What the layer writes on an item whose glow has stopped. The pulse attribute itself is R's and the table
# layer's, and is
# never overwritten.
pulse_seen_attribute <- function() layer_name("pulse", "seen")

# The accent colour of each preset that has one, light and dark, as the private variables inst/pulse/pulse.css reads
# (inst/pulse/presets.css, which test-pulse.R holds to this function). The engine writes a preset's accent
# on the tip's box,
# not on the item, so the glow reads it from here.
pulse_css <- function() {
  preset <- engine_attribute("preset")
  colours <- c(layer_name("pulse", "light"), layer_name("pulse", "dark"))
  rules <- lapply(preset_names(), function(name) {
    file <- preset_file(name)
    light <- file$light$accent
    if (is.null(light)) {
      return(NULL)
    }
    dark <- tolower(file$dark$accent %||% light)
    sprintf(
      "[%s=\"%s\"] {\n  %s: %s;\n  %s: %s;\n}\n",
      preset,
      name,
      colours[[1L]],
      tolower(light),
      colours[[2L]],
      dark
    )
  })
  # The nearest preset wins by inheritance, and a preset with no accent, or none, gives the default back.
  clear <- sprintf("[%s] {\n  %s: initial;\n  %s: initial;\n}\n", preset, colours[[1L]], colours[[2L]])
  paste(c(clear, unlist(rules)), collapse = "")
}

# The look each preset carries, by the preset's name: the `pulse` key of its file, where it has one of the
# five looks. No
# preset of the engine carries one yet. The layer takes it from here, since the engine does not draw the pulse.
pulse_preset_looks <- function() {
  looks <- lapply(stats::setNames(nm = preset_names()), function(name) preset_file(name)[["pulse"]])
  Filter(function(look) isTRUE(checkmate::check_choice(look, pulse_looks())), looks)
}

# The speed each preset carries, by the preset's name: the `speed` of the `motion` key of its file, where it has one.
# The engine reads it in its own code, so the layer takes it from here, as it takes a preset's look.
pulse_preset_speeds <- function() {
  speeds <- lapply(stats::setNames(nm = preset_names()), function(name) {
    motion <- preset_file(name)$motion
    if (is.list(motion)) motion$speed
  })
  Filter(function(speed) isTRUE(checkmate::check_choice(speed, names(pulse_speeds()))), speeds)
}

# The pulse layer's script and style sheet, with the names they read.
pulse_dependency <- function() {
  contract <- engine_contract()
  config <- list(
    pulse = pulse_attribute(),
    seen = pulse_seen_attribute(),
    look = pulse_look_attribute(),
    looks = pulse_looks(),
    preset = engine_attribute("preset"),
    presetLooks = pulse_preset_looks(),
    speed = pulse_speed_attribute(),
    speeds = as.list(pulse_speeds()),
    presetSpeeds = pulse_preset_speeds(),
    shape = paste0(pulse_attribute(), "-shape"),
    id = engine_attribute("id"),
    template = engine_attribute("template"),
    record = engine_attribute("record"),
    disabled = disabled_class(),
    events = list(hint = contract$events$hint$name, tip = contract$events$tip$name)
  )
  # The names are data in a <meta>, which inst/pulse/pulse.js reads when it loads; no inline script starts it.
  htmltools::htmlDependency(
    name = "hc-pulse",
    version = hovercraft_version(),
    src = "pulse",
    package = "hovercraft",
    script = "pulse.js",
    stylesheet = c("pulse.css", "presets.css"),
    meta = list("hc-pulse-config" = meta_value(config)),
    all_files = FALSE
  )
}
