# The checksum: R's own tools::sha256sum() from R 4.5, else the shell's (shasum or sha256sum) for R 4.4; a machine
# with neither skips the test. On Windows the shell's shasum is Strawberry Perl's shasum.bat (#102's CI).
sha256 <- function(path) {
  if (exists("sha256sum", envir = asNamespace("tools"))) {
    return(unname(get("sha256sum", envir = asNamespace("tools"))(path)))
  }
  tool <- Sys.which(c("shasum", "sha256sum"))
  tool <- tool[nzchar(tool)][1L]
  skip_if(is.na(tool), "neither shasum nor sha256sum is on the PATH")
  args <- c(if (startsWith(basename(tool), "shasum")) c("-a", "256"), shQuote(path))
  strsplit(system2(tool, args, stdout = TRUE), " ", fixed = TRUE)[[1]][[1]]
}

describe("the vendored engine", {
  it("has the files engine.json lists, with the checksums it records", {
    engine <- engine_info()
    presets <- file.path(
      "presets",
      c("bubble", "contrast", "dense", "editorial", "hud", "lively", "modern", "sober", "swiss", "terminal")
    )
    expect_setequal(
      unlist(engine$files),
      c("placeholders.json", "tip.json", "www/tip.css", "www/tip.js", paste0(presets, ".json"))
    )
    for (file in unlist(engine$files)) {
      path <- engine_path(file)
      expect_true(file.exists(path), info = file)
      # A file that was edited by hand, or copied from somewhere else, no longer matches what engine.json recorded.
      expect_identical(sha256(path), engine$sha256[[file]], info = file)
    }
  })

  it("ships the engine's page contract under this package's names", {
    contract <- jsonlite::read_json(engine_path("tip.json"))
    names <- engine_names()
    expect_identical(contract$global, names$global)
    expect_identical(contract$attributes$tip, engine_info()$names$attribute)
    expect_identical(contract$events$tip$name, paste0(names$prefix, ":tip"))
    expect_true("auto" %in% unlist(contract$placement$values))
    # It is the data beside the engine, never served to a page.
    expect_false(file.exists(engine_path("www", "tip.json")))
  })

  it("records the engine's version, commit, names and rules", {
    engine <- engine_info()
    expect_match(engine$engine, "^[0-9]+\\.[0-9]+\\.[0-9]+$")
    expect_match(engine$commit, "^[0-9a-f]{40}$")
    expect_named(engine$names, c("attribute", "css", "global", "prefix", "product"), ignore.order = TRUE)
    expect_true(all(c("placeholder", "filters", "blocks", "blocks_later", "engine_fields") %in% names(engine_rules())))
    expect_identical(engine_version(), engine$engine)
  })

  it("keeps only the record of the copy: the rules are read from tip.json", {
    expect_named(
      engine_info(),
      c("engine", "commit", "branch", "files", "sha256", "core_inputs", "names"),
      ignore.order = TRUE
    )
    expect_identical(engine_rules(), engine_contract())
  })
})

# The check that runs after every copy of the engine: every name the package relies on is still there. A new copy that
# renames or drops one fails here, naming it, instead of a page quietly losing its theme or its tips. The package styles
# one engine class, the badge, by its `data-tone` attribute (R/status.R), so both are checked too.
describe("the vendored engine, after a copy", {
  css <- paste(readLines(engine_path("www", "tip.css"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  js <- paste(readLines(engine_path("www", "tip.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  names <- engine_names()

  it("still has the CSS variable of every theme role, which tip_theme() writes", {
    # Not `pulse`: the pulse layer of hovercraft draws it, the engine does not.
    for (role in setdiff(names(role_variables), "pulse")) {
      variable <- paste0("--", names$prefix, "-", role_variables[[role]])
      expect_true(grepl(variable, css, fixed = TRUE) || grepl(variable, js, fixed = TRUE), info = variable)
    }
  })

  it("still has the attributes tip_on() writes", {
    contract <- jsonlite::read_json(engine_path("tip.json"))
    for (attribute in written_attributes()) {
      expect_true(attribute %in% unlist(contract$attributes), info = attribute)
    }
  })

  it("still has the class and the global the package's tests and pages reach the engine by", {
    expect_true(grepl(paste0(".", names$css), css, fixed = TRUE), info = names$css)
    expect_true(grepl(paste0("window.", names$global), js, fixed = TRUE), info = names$global)
    # The methods the package calls on it: use_hovercraft() attaches, tip_define() defines.
    for (method in c("attach", "define")) {
      expect_true(grepl(paste0("\\b", method, "\\s*[(:]"), js), info = paste0(names$global, ".", method))
    }
    expect_true(grepl(names$attribute, js, fixed = TRUE), info = names$attribute)
  })

  it("still has the badge's class and its tone, which the status colours in R/status.R style", {
    expect_true(grepl(paste0(".", names$css, "-badge"), css, fixed = TRUE), info = paste0(names$css, "-badge"))
    expect_true(grepl("dataset.tone", js, fixed = TRUE), info = "the badge's data-tone attribute")
    # The engine's own list of what a badge takes: R's `status` is written into its `tone`.
    expect_true("tone" %in% names(engine_rules()$blocks$badge$fields), info = "badge field tone")
  })

  it("has the names the engine added in 0.52.0 (a part mark, a pin by hand, a reason line, who pinned and how)", {
    contract <- jsonlite::read_json(engine_path("tip.json"))
    expect_identical(contract$attributes$part, paste0(sub("-tip$", "", contract$attributes$tip), "-part"))
    expect_true(grepl(paste0("[${ATTR_PREFIX}-part]"), js, fixed = TRUE), info = "the part mark")
    expect_true(grepl("=== 'manual'", js, fixed = TRUE), info = "the pin value manual")
    expect_true(grepl("${CSS}-reason", js, fixed = TRUE), info = paste0(names$css, "-reason"))
    expect_true(grepl("const { by = 'host', via = 'command' }", js, fixed = TRUE), info = "pin(el, { by, via })")
  })

  it("has the names the engine added in 0.53.0 (pin(el, { into }), a pinned tip drawn in place)", {
    expect_true(grepl("pin(el, { into })", js, fixed = TRUE), info = "the into option's message")
    expect_true(grepl("dataset.side = 'in'", js, fixed = TRUE), info = "the side value in")
    expect_true(
      grepl(paste0(".", names$css, ".", names$css, "-pin[data-side=\"in\"]"), css, fixed = TRUE),
      info = "the in-place pin rule"
    )
  })

  it("has the names the engine added in 0.55.0 (several pinned tips at once, a page cap of 10)", {
    contract <- jsonlite::read_json(engine_path("tip.json"))
    expect_identical(contract$attributes$pins, paste0(sub("-tip$", "", contract$attributes$tip), "-pins"))
    expect_true(grepl(paste0("`${ATTR_PREFIX}-pins`"), js, fixed = TRUE), info = "the page attribute that sets the cap")
    # The engine publishes its cap in tip.json (`parts$pins`) and reads it from there.
    expect_identical(contract$parts$pins$max, 10L)
    expect_true(grepl("Math.min(n, PIN_LIMIT.max)", js, fixed = TRUE), info = "the cap of ten")
    expect_true(grepl("close: (el) => {", js, fixed = TRUE), info = "close(el) closes one chosen pin")
  })

  it("has the names the engine added in 0.58.0 (a hover tip that keeps its place, a pin that closes when hidden)", {
    expect_true(grepl("function keepSpot(", js, fixed = TRUE), info = "the hover tip drawn again keeps its side")
    expect_true(grepl("box.dataset.cap = 'true'", js, fixed = TRUE), info = "the height cap of a tall hover tip")
    expect_true(grepl("const vanished = (a) =>", js, fixed = TRUE), info = "a pin whose item took no room")
    expect_true(grepl("shut({ reason: 'gone', by: 'data', via: null })", js, fixed = TRUE), info = "the close as gone")
    expect_true(grepl("attributeOldValue: true", js, fixed = TRUE), info = "the reason observer skips an equal write")
  })

  it("still has the open values the page scripts read, in their order, and the classes and variables they style", {
    # `inst/pin/pin.js` and `inst/more/more.js` read the open attribute: "hint" while a hint shows, "pin" while pinned.
    expect_identical(unlist(engine_rules()$open$values), c("hint", "pin"))
    # The part classes of a tip box that the scripts' CSS and the page scripts reach by name (the engine's own class prefix).
    for (part in c("buttons", "scroll", "cue", "more", "group")) {
      class <- paste0(".", names$css, "-", part)
      expect_true(grepl(class, css, fixed = TRUE), info = class)
    }
    # The custom properties the status, more, marker and table CSS read from the engine's tip box: its private ones,
    # spelled apart from the page's own `--<prefix>-tip-*` names.
    for (variable in c("ink", "quiet", "edge")) {
      property <- paste0("--", names$prefix, "-i-tip-", variable)
      expect_true(grepl(property, css, fixed = TRUE), info = property)
    }
  })

  it("still reads the page's bslib colours and its dark mode, which the assumed colours follow", {
    expect_true(grepl("--bs-tertiary-bg", css, fixed = TRUE))
    expect_true(grepl("--bs-body-color", css, fixed = TRUE))
    expect_true(grepl("data-bs-theme", js, fixed = TRUE))
  })
})

describe("use_hovercraft()", {
  deps <- use_hovercraft()
  dep <- deps[[1]]
  runtime <- deps[[length(deps)]]

  it("is a tag list of dependencies, which a knitted page takes without printing it", {
    expect_s3_class(deps, "shiny.tag.list")
    expect_true(all(vapply(deps, inherits, NA, what = "html_dependency")))
    rendered <- htmltools::renderTags(use_hovercraft(style = "modern", max_pins = 2))
    expect_identical(as.character(rendered$html), "")
    expect_true("hc-style" %in% vapply(rendered$dependencies, function(d) d$name, ""))
    # knitr asks a value how to print itself: htmltools answers for a tag list with no text, only the dependencies.
    skip_if_not_installed("knitr")
    printed <- htmltools::knit_print.shiny.tag.list(deps)
    expect_identical(as.character(printed), "")
    expect_length(attr(printed, "knit_meta"), length(deps))
  })

  it("is versioned with the engine, not the package", {
    expect_s3_class(dep, "html_dependency")
    expect_identical(dep$version, engine_version())
    expect_false(identical(dep$version, as.character(utils::packageVersion("hovercraft"))))
  })

  it("serves the engine's script and stylesheet from the vendored folder", {
    expect_identical(dep$script, "tip.js")
    expect_identical(dep$stylesheet, "tip.css")
    expect_identical(dep$package, "hovercraft")
    expect_true(file.exists(engine_path("www", "tip.js")))
    expect_true(file.exists(engine_path("www", "tip.css")))
  })

  it("puts nothing else on a page: the record of where the engine came from stays in the package", {
    skip_if_not_installed("withr")
    dir <- withr::local_tempdir()
    htmltools::save_html(tip_on(htmltools::tags$button("Run"), "Runs"), file.path(dir, "page.html"))
    copied <- list.files(dir, recursive = TRUE)
    # The engine's two files, and the runtime's: the start script, the Shiny layer and the badge colours.
    expect_setequal(
      basename(copied[grepl("(^|/)(hovercraft|hc-)", copied)]),
      c("tip.js", "tip.css", "runtime.js", "shiny.js", "shiny.css", "status.css")
    )
    expect_false(any(grepl("engine.json|placeholders.json|tip.sha256", copied)))
  })

  it("starts the engine from a file of the runtime dependency, under the engine's own name, with nothing inline", {
    expect_identical(runtime$name, "hc-runtime")
    expect_identical(runtime$script, c("shiny.js", "runtime.js"))
    expect_identical(dep_config(runtime)$global, engine_names()$global)
    script <- paste(readLines(system.file("runtime", "runtime.js", package = "hovercraft")), collapse = "\n")
    expect_match(script, ".attach(document)", fixed = TRUE)
    expect_false(any(vapply(deps, function(d) !is.null(d$head), NA)))
  })
})

describe("reset_templates()", {
  it("forgets the templates defined in this session", {
    skip_if_not_installed("withr")
    # Templates are process state: another file run earlier in this process may have left some (#175).
    reset_templates()
    withr::defer(reset_templates())
    tip_define(demo = tip_template(tip_text("x")))
    expect_named(known_templates(), "demo")
    reset_templates()
    expect_identical(known_templates(), list())
  })

  it("forgets the templates of the running Shiny session as well as the process's own", {
    skip_if_not_installed("shiny")
    skip_if_not_installed("withr")
    withr::defer(reset_templates())
    reset_templates()
    tip_define(page_wide = tip_template(tip_text("{{ x }}")))
    session <- shiny::MockShinySession$new()
    shiny::withReactiveDomain(session, {
      tip_define(own = tip_template(tip_text("{{ y }}")))
      expect_setequal(names(known_templates()), c("page_wide", "own"))
      reset_templates()
      expect_identical(known_templates(), list())
    })
    expect_identical(known_templates(), list())
  })
})

describe("use_hovercraft(max_pins =, keys =)", {
  named <- function(deps) vapply(deps, function(dep) dep$name, "")

  it("adds nothing for the defaults, one pin and every key on", {
    expect_identical(named(use_hovercraft()), c("hovercraft", "hc-runtime"))
  })

  it("sends a value that is written, even the default one, so a later different one can be seen", {
    expect_identical(
      named(use_hovercraft(max_pins = 1)),
      c("hovercraft", "hc-max-pins-1", "hc-runtime")
    )
    expect_identical(
      named(use_hovercraft(keys = TRUE)),
      c("hovercraft", "hc-keys-none", "hc-runtime")
    )
    expect_identical(
      named(use_hovercraft(max_pins = 1, keys = c(pin = TRUE))),
      c("hovercraft", "hc-max-pins-1", "hc-keys-none", "hc-runtime")
    )
  })

  it("sends a number of pins in a dependency of its own, named by the number", {
    deps <- use_hovercraft(max_pins = 3)
    expect_true("hc-max-pins-3" %in% named(deps))
    expect_identical(
      ops_of(deps[[which(named(deps) == "hc-max-pins-3")]])[[1]],
      list(op = "maxPins", value = 3L)
    )
    # Two values are two dependencies, so htmltools keeps both and the page's script can see they differ.
    both <- htmltools::resolveDependencies(c(use_hovercraft(max_pins = 3), use_hovercraft(max_pins = 5)))
    expect_true(all(c("hc-max-pins-3", "hc-max-pins-5") %in% named(both)))
  })

  it("takes a whole number from 1 to 10", {
    for (bad in list(0, 11, 2.5, NA, "3", c(2, 3), NULL, -1)) {
      expect_error(use_hovercraft(max_pins = bad), class = "hc_error_argument")
    }
    # Written out on purpose, not read from the contract: the help page states it, so an engine copy that changes it must
    # fail here and bring the help page along.
    expect_no_error(use_hovercraft(max_pins = 10))
    expect_error(use_hovercraft(max_pins = 11), "10")
  })

  it("switches the letter keys off as a whole or one by one, and leaves a key out on", {
    off <- function(keys) {
      deps <- use_hovercraft(keys = keys)
      dep <- deps[named(deps) == "hc-keys-pin" | grepl("^hc-keys", named(deps))][[1]]
      unlist(ops_of(dep)[[1]]$off)
    }
    expect_setequal(off(FALSE), c("pin", "more"))
    expect_identical(off(c(pin = FALSE)), "pin")
    expect_identical(off(c(more = FALSE)), "more")
    expect_identical(off(c(pin = FALSE, more = TRUE)), "pin")
  })

  it("refuses a key that is not one, a switch that is not TRUE or FALSE, and an unnamed vector", {
    expect_error(use_hovercraft(keys = c(pin = FALSE, tab = FALSE)), class = "hc_error_argument")
    expect_error(use_hovercraft(keys = c(pin = NA)), class = "hc_error_argument")
    expect_error(use_hovercraft(keys = c(FALSE, TRUE)), class = "hc_error_argument")
    expect_error(use_hovercraft(keys = "pin"), class = "hc_error_argument")
    expect_error(use_hovercraft(keys = c(pin = FALSE, pin = TRUE)), class = "hc_error_argument")
    expect_error(use_hovercraft(keys = c(tab = FALSE)), "pin")
  })

  it("tells the runtime the names it needs to set the engine's page attribute and to count pins", {
    config <- jsonlite::fromJSON(jsonlite::toJSON(runtime_config(), auto_unbox = TRUE), simplifyVector = FALSE)
    expect_identical(config$attributes$pins, engine_contract()$attributes$pins)
    expect_identical(config$attributes$id, engine_attribute("id"))
    expect_identical(config$events$tip, engine_contract()$events$tip$name)
  })
})

# The engine's page contract is the only list of its words and numbers: R reads them and types none again. A list in R
# that holds every word of one of the contract's lists is a copy that would drift on the next engine copy.
describe("the engine's lists", {
  contract <- engine_contract()
  fields <- contract$presets_fields$fields
  speeds <- as.character(unlist(contract$parts$motion$speeds))
  lists <- list(
    presets = unlist(contract$presets),
    joins = unlist(contract$join$values),
    join_anchors = unlist(fields$join_anchor$values),
    shapes = unlist(fields$shape$values),
    pulse_looks = unlist(fields$pulse$values),
    placements = unlist(contract$placement$values),
    enter = unlist(contract$motion$keys$enter$values),
    exit = unlist(contract$motion$keys$exit$values),
    speed = unlist(contract$motion$keys$speed$values),
    motion_keys = names(contract$motion$keys),
    refused = setdiff(sub("[[:punct:]].*$", "", unlist(contract$refused)), ""),
    icons = unlist(contract$icons$keys),
    labels = names(contract$labels$defaults),
    theme_blocks = names(contract$theme$blocks),
    font_kind = unlist(contract$theme$kinds$font),
    style_words = unlist(contract$theme$props$style$words),
    weight_words = unlist(contract$theme$props$weight$words),
    size_units = unlist(contract$theme$props$size$units),
    case_words = unlist(contract$theme$props$case$words),
    text_sizes = unlist(contract$blocks$text$fields$size$values)
  )
  # The ranges of the theme's values, each a set of numbers that one object holding all of them retypes.
  props <- contract$theme$props
  numbers <- list(
    size = as.character(c(unlist(props$size$px), unlist(props$size$relative))),
    weight = as.character(c(props$weight$min, props$weight$max)),
    tracking = as.character(c(props$tracking$min, props$tracking$max))
  )
  # R's own names for contract keys, which a test holds to the contract: the map is R's, the keys the engine's.
  own <- list(motion_parts = "motion_keys", part_props = "font_kind", case_css = "case_words")
  # The names and words in a list, quoted as in code.
  words_of <- function(x) {
    if (!is.list(x)) {
      return(if (is.character(x)) x)
    }
    c(names(x), unlist(lapply(x, words_of)))
  }
  holds_number <- function(text, n) {
    grepl(paste0("(?<![0-9.])", gsub(".", "\\.", n, fixed = TRUE), "(?![0-9.])"), text, perl = TRUE)
  }

  it("are typed nowhere in R", {
    ns <- asNamespace("hovercraft")
    found <- character()
    for (name in ls(ns, all.names = TRUE)) {
      obj <- get(name, envir = ns)
      text <- if (is.function(obj)) {
        deparse(body(obj))
      } else if (is.list(obj)) {
        c(deparse(obj), paste0("\"", unique(words_of(obj)), "\""))
      } else if (is.atomic(obj)) {
        deparse(obj)
      }
      text <- paste(text, collapse = "\n")
      held <- names(Filter(
        function(words) all(vapply(paste0("\"", words, "\""), grepl, NA, x = text, fixed = TRUE)),
        lists
      ))
      if (all(vapply(setdiff(speeds, "1"), grepl, NA, x = text, fixed = TRUE))) {
        held <- c(held, "speeds")
      }
      held <- c(held, names(Filter(function(set) all(vapply(set, holds_number, NA, text = text)), numbers)))
      found <- c(found, paste(name, setdiff(held, own[[name]])))
    }
    expect_identical(found[!grepl(" $", found)], character())
  })

  it("keep R's own map of the theme's properties and case words in step with the contract", {
    suffixes <- vapply(part_props, function(prop) prop$suffix, "")
    expect_true(all(unlist(contract$theme$kinds) %in% suffixes))
    expect_setequal(unname(case_css), unlist(contract$theme$props$case$words))
  })

  it("keep R's own map of the motion keys in step with the contract", {
    expect_setequal(unname(motion_parts), names(contract$motion$keys))
  })
})

# Every look the engine draws can be set from R (#404). The test walks the page contract: each preset key, each shared
# role of the base, each block's properties in light and dark, and each icon. A key with no R route is listed below
# with the name it waits on, so a new key in a later engine copy cannot arrive without one.
describe("the engine's looks, from R", {
  contract <- engine_contract()
  prefix <- paste0("--", sub("^data-", "", engine_names()$attribute))
  span <- htmltools::tags$span("*")
  # The keys with no R argument, each with why it waits.
  # Each is named by its kind: `preset_`, `base_`, `icon_` or `mode_`, then the contract's key.
  ring <- "only the contrast preset needs a wider focus ring; an argument can come when someone asks"
  waiting <- c(
    preset_focus_width = ring,
    "base_focus-width" = ring,
    # `shadow` has a role in tip_theme(light = , dark = ); the inner shadow has only tip_base(), one value.
    mode_inset_shadow = "no value of its own for each mode yet: only through a CSS variable that turns with the page"
  )
  # Looks hovercraft's own stylesheets draw with no key in the contract also wait on one: the status colours
  # (inst/runtime/status.css) and the foot of a Shiny tip (inst/runtime/shiny.css).
  # Each preset key's R route, and what that route writes: an attribute, or a variable of the engine.
  routes <- suppressWarnings(list(
    radius = list(tip_theme(base = tip_base(radius = 4)), "radius"),
    font = list(tip_theme(base = tip_base(family = "serif")), "font"),
    # The multiplier gives way to the base's own size, which R sets.
    size = list(tip_theme(base = tip_base(size = 14)), "font-size"),
    delay = list(tip_motion(delay = 100), "delay"),
    light = list(tip_theme(light = list(bg = "#ffffff")), "bg"),
    dark = list(tip_theme(dark = list(bg = "#000000")), "bg"),
    # A preset's arrow switch is a join of "arrow" or none, which R sets.
    arrow = list(tip_style(join = "none"), engine_attribute("join")),
    join = list(tip_style(join = "line"), engine_attribute("join")),
    join_size = list(tip_join("line", size = 2), "join-size"),
    join_anchor = list(tip_join("line", anchor = "end"), "join-anchor"),
    pulse = list(tip_style(pulse = "ring"), pulse_look_attribute()),
    gap = list(tip_style(gap = 4), "gap"),
    max_width = list(tip_style(max_width = 300), "max-width"),
    pin_width = list(tip_style(pin_width = 400), "pin-width"),
    more_height = list(tip_style(more_height = 400), "more-max-height"),
    motion = list(tip_motion(enter = "rise"), motion_attribute_name()),
    buttons_offset = list(tip_toolbar(offset = 2), "buttons-offset"),
    buttons_chip = list(tip_toolbar(chip = TRUE), "buttons-chip"),
    buttons_shape = list(tip_toolbar(rounded = TRUE), "buttons-shape"),
    shape = list(tip_style(shape = "pill"), "shape"),
    shape_size = list(tip_shape("cut", intensity = 0.5), "shape-size"),
    icons = list(tip_toolbar(icons = list(pin = span)), icons_attribute()),
    font_size = list(tip_theme(base = tip_base(size = 14)), "font-size"),
    space = list(tip_theme(base = tip_base(padding = 8)), "space"),
    space_x = list(tip_theme(base = tip_base(padding_x = 12)), "space-x"),
    line_width = list(tip_theme(base = tip_base(border_width = 2)), "line-width"),
    blocks = list(tip_theme(text = tip_font(colour = "#111111")), "text-ink")
  ))
  written <- function(style) {
    tag <- suppressWarnings(tip_on(htmltools::tags$button("Run"), "x", style = style))
    deps <- htmltools::findDependencies(tag)
    paste(c(as.character(tag), vapply(deps, dep_css, "")), collapse = "\n")
  }
  name_of <- function(target) if (startsWith(target, "data-")) target else paste0(prefix, "-", target, ":")

  it("has an R route for every preset key", {
    keys <- setdiff(names(contract$presets_fields$fields), c("format", "name", "label", "about"))
    for (key in setdiff(keys, sub("^preset_", "", names(waiting)))) {
      route <- routes[[key]]
      expect_false(is.null(route), info = key)
      if (!is.null(route)) {
        expect_match(written(route[[1]]), name_of(route[[2]]), fixed = TRUE, info = key)
      }
    }
  })

  it("has an R route for every shared role of the base", {
    roles <- setdiff(unlist(contract$theme$base), sub("^base_", "", names(waiting)))
    all_set <- tip_base(
      fill = "#ffffff",
      colour = "#111111",
      border = "#cccccc",
      family = "serif",
      size = 14,
      radius = 4,
      shadow = "none",
      inset_shadow = "inset 0 0 0 1px #0f766e",
      border_width = 2,
      padding = 8,
      padding_x = 12,
      muted = "#555555",
      link = "#0645ad",
      accent = "#0645ad",
      focus = "#0645ad"
    )
    style <- suppressWarnings(tip_style(
      theme = tip_theme(base = all_set),
      shape = tip_shape(colour = "#0645ad"),
      join = tip_join(colour = "#0645ad")
    ))
    css <- theme_css(style_theme_for_css(style), "body")
    for (role in roles) {
      expect_match(css, paste0(prefix, "-", role, ":"), fixed = TRUE, info = role)
    }
  })

  it("has an R route for every property of every block, in light and dark", {
    pair <- c("#111111", dark = "#eeeeee")
    font <- tip_font(
      family = "serif",
      size = 14,
      weight = 700,
      colour = pair,
      style = "italic",
      case = "upper",
      tracking = 0.1,
      lineheight = 1.4
    )
    for (block in names(contract$theme$blocks)) {
      info <- contract$theme$blocks[[block]]
      part <- if (info$kind == "font") {
        font
      } else {
        # A rect's words: its font gives every property but the colour, which the rect gives itself.
        words <- unclass(font)
        words$colour <- NULL
        rect <- list(
          fill = pair,
          colour = pair,
          border = pair,
          radius = 4,
          padding = 6,
          font = do.call(tip_font, words)
        )
        if ("bleed" %in% unlist(info$extra)) {
          rect$bleed <- TRUE
        }
        do.call(tip_box, rect)
      }
      css <- theme_css(suppressWarnings(do.call(tip_theme, stats::setNames(list(part), block))), "body")
      for (prop in c(unlist(contract$theme$kinds[[info$kind]]), unlist(info$extra))) {
        variable <- paste0(prefix, "-", block, "-", prop, ":")
        times <- lengths(regmatches(css, gregexpr(variable, css, fixed = TRUE)))
        # A colour is written for light and again for dark; the other properties once.
        expected <- if (prop %in% unlist(contract$theme$colours)) 2L else 1L
        expect_gte(times, expected, label = paste(block, prop))
      }
    }
  })

  # The icons of the contract that neither tip_toolbar(icons = ) nor tip_title(icon = ) writes, and that are not waiting.
  unrouted_icons <- function(keys) {
    routed <- vapply(
      keys,
      function(key) {
        if (identical(key, "title")) {
          tag <- tip_on(htmltools::tags$button("Run"), template = tip_template(tip_title("x", icon = span)))
          return(grepl(paste0("&quot;", key, "&quot;"), as.character(tag), fixed = TRUE))
        }
        style <- tryCatch(tip_toolbar(icons = stats::setNames(list(span), key)), error = function(e) NULL)
        !is.null(style) && grepl(paste0("&quot;", key, "&quot;"), written(style), fixed = TRUE)
      },
      NA
    )
    setdiff(keys[!routed], sub("^icon_", "", names(waiting)))
  }

  # The colour roles of a preset's light and dark modes, each with the R that sets it in both modes.
  mode_routes <- list(
    bg = function(light, dark) tip_theme(light = list(bg = light), dark = list(bg = dark)),
    ink = function(light, dark) tip_theme(light = list(text = light), dark = list(text = dark)),
    line = function(light, dark) tip_theme(light = list(border = light), dark = list(border = dark)),
    code_bg = function(light, dark) tip_theme(light = list(code_bg = light), dark = list(code_bg = dark)),
    shadow = function(light, dark) tip_theme(light = list(shadow = "none"), dark = list(shadow = "0 1px 2px #000000")),
    muted = function(light, dark) tip_theme(base = tip_base(muted = c(light, dark = dark))),
    link = function(light, dark) tip_theme(base = tip_base(link = c(light, dark = dark))),
    accent = function(light, dark) tip_theme(base = tip_base(accent = c(light, dark = dark))),
    focus = function(light, dark) tip_theme(base = tip_base(focus = c(light, dark = dark))),
    shape_colour = function(light, dark) tip_style(shape = tip_shape(colour = c(light = light, dark = dark))),
    join_colour = function(light, dark) style_theme_for_css(as_style(tip_join(colour = c(light, dark = dark))))
  )
  # The mode keys that no R route writes in light and dark, and that are not waiting.
  unrouted_modes <- function(keys) {
    routed <- vapply(
      names(keys),
      function(key) {
        route <- mode_routes[[key]]
        if (is.null(route)) {
          return(FALSE)
        }
        got <- suppressWarnings(route("#111111", "#eeeeee"))
        theme <- if (inherits(got, "hc_style")) style_theme_for_css(got) else got
        css <- theme_css(theme, "body")
        variable <- paste0(prefix, "-", gsub("_", "-", keys[[key]]$maps_to), ":")
        lengths(regmatches(css, gregexpr(variable, css, fixed = TRUE))) >= 2L
      },
      NA
    )
    setdiff(names(keys)[!routed], sub("^mode_", "", names(waiting)))
  }

  it("has an R route for every colour role of a preset's modes, in light and dark", {
    expect_identical(unrouted_modes(contract$presets_fields$mode_keys), character())
  })

  it("finds a colour role the contract gains that R has no route for", {
    keys <- c(contract$presets_fields$mode_keys, list(glow = list(type = "colour", maps_to = "glow")))
    expect_identical(unrouted_modes(keys), "glow")
  })

  it("has an R route for every icon", {
    expect_identical(unrouted_icons(unlist(contract$icons$keys)), character())
  })

  it("finds an icon the contract gains that R has no route for", {
    grown <- contract
    grown$icons$keys <- c(contract$icons$keys, list("spark"))
    local_mocked_bindings(engine_contract = function() grown)
    expect_identical(unrouted_icons(unlist(grown$icons$keys)), "spark")
  })

  it("lists only keys the contract still has as waiting", {
    fields <- names(contract$presets_fields$fields)
    known <- c(
      paste0("preset_", fields),
      paste0("base_", unlist(contract$theme$base)),
      paste0("icon_", unlist(contract$icons$keys)),
      paste0("mode_", names(contract$presets_fields$mode_keys))
    )
    expect_identical(as.character(setdiff(names(waiting), known)), character())
  })
})

describe("the hc rename guard", {
  # Names kept on purpose outside the hc prefix; each entry is a regex matched against the hit line.
  keep <- c(
    # Package help file name and pkgdown entry
    "hovercraft-package",
    # Help topic of the package's R options, and its links
    "hovercraft-options",
    # Firebase preview deploy package name and site id
    "hovercraft-preview-deploy",
    # GitHub workflow HTML comment marker for preview deploys
    "hovercraft-preview",
    # Firebase hosting site id for docs previews
    "hovercraft-docs-preview",
    # Temporary Chrome profile directory prefix in browser helper and figure script
    "hovercraft-chrome-",
    # Package option names
    "hovercraft\\.(style|contrast_warnings)",
    # Shiny output pin frequency id kept in R/output.R
    "hovercraft_output_pin_",
    # Package name, exported helpers that carry it, and Rproj file
    "use_hovercraft|hovercraft_book|hovercraft\\.Rproj",
    # The engine's JS global
    "Hovercraft"
  )
  skip_paths <- c("dev/", "docs/", "inst/engine/", "NEWS.md")

  tracked_cache <- new.env(parent = emptyenv())
  tracked_files <- function(root) {
    skip_if(!file.exists(file.path(root, ".git")), "not running inside a git checkout")
    skip_if(!nzchar(Sys.which("git")), "git is not installed")
    # Cache per checkout so git ls-files runs once while skips still fire inside each test.
    if (!exists(root, envir = tracked_cache, inherits = FALSE)) {
      files <- system2("git", c("-C", root, "ls-files"), stdout = TRUE)
      tracked_cache[[root]] <- files[!vapply(files, function(f) any(startsWith(f, skip_paths)), logical(1))]
    }
    tracked_cache[[root]]
  }

  read_lines_utf8 <- function(path) {
    tryCatch(readLines(path, warn = FALSE, encoding = "UTF-8"), error = function(e) character())
  }

  it("keeps no old hovercraft condition, attribute, variable or class name in tracked files", {
    root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
    files <- tracked_files(root)
    old_patterns <- c(
      cond_error = paste0("hovercraft", "_error"),
      cond_warning = paste0("hovercraft", "_warning"),
      cond_contrast = paste0("hovercraft", "_contrast"),
      data_attr = paste0("data-", "hovercraft", "-"),
      css_var = paste0("--", "hovercraft", "-"),
      css_class = paste0(
        "(\\.",
        "hovercraft",
        "-|class(Name)?\\s*=\\s*[\"'][^\"']*",
        "hovercraft",
        "-|classList\\.[a-z]+\\([^)]*",
        "hovercraft",
        "-)"
      )
    )
    keep_re <- paste(keep, collapse = "|")
    hits <- character()
    for (rel in files) {
      lines <- read_lines_utf8(file.path(root, rel))
      if (!length(lines) || !all(validUTF8(lines))) {
        next
      }
      # Strip kept tokens before matching so a kept name on the same line never hides an old one.
      cleaned <- gsub(keep_re, "", lines, perl = TRUE)
      for (name in names(old_patterns)) {
        found <- grep(old_patterns[[name]], cleaned, perl = TRUE)
        if (length(found)) {
          hits <- c(hits, sprintf("%s:%d [%s] %s", rel, found, name, trimws(lines[found])))
        }
      }
    }
    expect_identical(hits, character())
  })

  it("never selects an attribute by the bare hc attribute prefix (Highcharts writes data-hc-time*)", {
    root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
    files <- tracked_files(root)
    code_files <- files[grepl("\\.(R|r|js|css)$", files)]
    bare_re <- paste0(
      "(data-",
      "hc",
      "-(?![a-z])|(startsWith|indexOf|grepl)\\([^)]*[\"']\\^?",
      "data-",
      "hc",
      "-[\"'])"
    )
    hits <- character()
    for (rel in code_files) {
      lines <- read_lines_utf8(file.path(root, rel))
      if (!length(lines) || !all(validUTF8(lines))) {
        next
      }
      bad <- grep(bare_re, lines, perl = TRUE)
      if (length(bad)) {
        hits <- c(hits, sprintf("%s:%d %s", rel, bad, trimws(lines[bad])))
      }
    }
    expect_identical(hits, character())
  })

  # What this guard looks for is built from pieces, so this file does not hold the spellings it forbids.
  retired_hits <- function(pattern, only = "") {
    root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
    files <- tracked_files(root)
    files <- files[
      grepl("\\.(R|r|js|css|md|Rmd|qmd|Rd|html|csv|json|yml|yaml|txt)$", files) & grepl(only, files, perl = TRUE)
    ]
    hits <- character()
    for (rel in files) {
      lines <- read_lines_utf8(file.path(root, rel))
      if (!length(lines) || !all(validUTF8(lines))) {
        next
      }
      found <- grep(pattern, lines, perl = TRUE)
      if (length(found)) {
        hits <- c(hits, sprintf("%s:%d %s", rel, found, trimws(lines[found])))
      }
    }
    hits
  }

  it("keeps no long attribute name of the engine (the ones with tip- after the prefix, and their dataset form)", {
    # The style's own `-themed` attribute is named from the CSS word, not from the attribute prefix, and stays.
    # This matches literal spellings only: a name built with paste0() or string concatenation is not caught, so a pass
    # here is not proof that no old name is in use.
    old_attribute <- paste0("(data-", "hc-", "tip-(?!themed(?![A-Za-z0-9_-]))|\\bhc", "Tip(?!Themed\\b)[A-Z])")
    expect_identical(retired_hits(old_attribute), character())
  })

  it("keeps no old global of a layer (Hovercraft<X>), also built from a template literal", {
    layers <- c("Table", "Pin", "More", "Pulse", "Shiny", "Runtime", "Disabled")
    old_global <- paste0(
      "(\\bHovercraft(",
      paste(layers, collapse = "|"),
      ")\\b|",
      "(?i:\\$\\{[^}]*global[^}]*\\}|global\\s*\\+\\s*|global\\s*,\\s*)[\"'`]?(",
      paste(layers, collapse = "|"),
      ")\\b)"
    )
    expect_identical(retired_hits(old_global), character())
  })

  it("types no attribute of the engine's contract in R, JavaScript or a test: names come from tip.json", {
    names <- unique(c(unlist(engine_contract()$attributes), engine_contract()$host$attribute))
    expect_gt(length(names), 20L)
    names <- names[order(-nchar(names))]
    # A name, or a name with a hyphen that the code adds a word to; a longer name of hovercraft's own is no hit.
    typed <- paste0("(?<![A-Za-z0-9_-])(", paste(names, collapse = "|"), ")(?![A-Za-z0-9_]|-[A-Za-z0-9])")
    expect_identical(
      retired_hits(typed, only = "^(R/.*\\.R|tools/.*\\.R|inst/(?!engine/).*\\.(R|js)|tests/.*\\.(R|js))$"),
      character()
    )
  })
})

describe("the names inside the package", {
  # `tip_` is what a user types, so it means "exported". `new_tip_*()` start with `new_` and are not caught.
  it("start no internal function or constant with the exports' prefix", {
    ns <- asNamespace("hovercraft")
    internal <- setdiff(ls(ns, all.names = TRUE), getNamespaceExports(ns))
    expect_identical(grep("^tip_", internal, value = TRUE), character())
  })
})

describe("the README's list of what is public on the page", {
  readme <- function() {
    path <- testthat::test_path("..", "..", "README.md")
    skip_if_not(file.exists(path), "the README is not here")
    lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
    start <- grep("^## What is public on the page", lines)
    expect_length(start, 1L)
    section <- lines[start:length(lines)]
    section[seq_len(which(grepl("^## ", section))[2] - 1L)]
  }
  words <- function(line) gsub("`", "", regmatches(line, gregexpr("`[^`]+`", line))[[1]], fixed = TRUE)

  it("names every attribute of the engine's contract, and none that is not", {
    bullet <- grep("^- the engine's attributes", readme(), value = TRUE)
    expect_length(bullet, 1L)
    prefix <- sub("tip$", "", engine_contract()$attributes$tip)
    short <- sub(paste0("^", prefix), "", unlist(engine_contract()$attributes))
    # `tip` is the tip's own attribute and `set` is internal: the README says so by name, outside the list.
    listed <- setdiff(unname(short), c("tip", "set"))
    expect_setequal(
      words(bullet),
      c(engine_contract()$attributes$tip, prefix, listed, paste0(prefix, "tip-themed"), paste0(prefix, "set"))
    )
  })

  it("names the members of the Hovercraft global that the engine and the layers' scripts add", {
    bullet <- grep("^- the `Hovercraft` global", readme(), value = TRUE)
    expect_length(bullet, 1L)
    root <- normalizePath(testthat::test_path("..", "..", "inst"), mustWork = FALSE)
    skip_if_not(dir.exists(root), "the package's inst/ folder is not here")
    engine <- readLines(file.path(root, "engine", "www", "tip.js"), warn = FALSE)
    start <- grep("for \\(const \\[name, value\\] of Object.entries\\(\\{", engine)
    expect_length(start, 1L)
    block <- engine[(start + 1L):(start + which(grepl("^\\s*\\}\\)\\) \\{", engine[-seq_len(start)]))[1])]
    members <- trimws(sub(":.*$|,$", "", block[grepl("^\\s+\\w+(:|,)", block)]))
    scripts <- list.files(root, "\\.js$", recursive = TRUE, full.names = TRUE)
    scripts <- scripts[!grepl("/(engine|book)/", scripts)]
    layers <- unlist(lapply(scripts, function(file) {
      text <- paste(readLines(file, warn = FALSE), collapse = " ")
      regmatches(text, gregexpr("Hovercraft\\.register\\(\\s*'[a-z]+'", text))[[1]]
    }))
    layers <- sub(".*'([a-z]+)'$", "\\1", layers)
    expect_length(layers, 7L)
    expect_setequal(words(bullet), c("Hovercraft", members, layers))
  })
})

describe("hovercraft's own style sheets", {
  it("never define a custom property in terms of itself", {
    # `--x: var(--x, ...)` on one element is invalid, so the value is dropped: with one prefix for the engine's page
    # settings and hovercraft's own names, a rename can make two different names the same.
    root <- normalizePath(testthat::test_path("..", "..", "inst"), mustWork = FALSE)
    skip_if_not(dir.exists(root), "the package's inst/ folder is not here")
    files <- list.files(root, pattern = "\\.css$", recursive = TRUE, full.names = TRUE)
    files <- files[!grepl("/engine/", files, fixed = TRUE)]
    expect_gt(length(files), 0L)
    cycles <- character()
    for (file in files) {
      text <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
      declared <- regmatches(text, gregexpr("--[A-Za-z0-9_-]+\\s*:[^;{}]*", text, perl = TRUE))[[1]]
      for (declaration in declared) {
        name <- sub("\\s*:.*$", "", declaration)
        value <- sub("^[^:]*:", "", declaration)
        if (grepl(paste0("var\\(\\s*", name, "\\s*[,)]"), value, perl = TRUE)) {
          cycles <- c(cycles, paste0(basename(file), ": ", trimws(declaration)))
        }
      }
    }
    expect_identical(cycles, character())
  })
})

describe("the layers' scripts", {
  # Each layer's script adds itself to the engine's global with `register()`, so the engine's script must come before
  # every one of them on any page the package writes.
  scripts_after_engine <- function(x) {
    deps <- htmltools::resolveDependencies(htmltools::findDependencies(x))
    named <- vapply(deps, function(dep) dep$name, "")
    scripted <- named[vapply(deps, function(dep) length(dep$script) > 0L, NA)]
    engine_at <- match("hovercraft", scripted)
    expect_false(is.na(engine_at))
    layers <- which(startsWith(scripted, "hc-"))
    expect_gt(length(layers), 0L)
    expect_true(all(layers > engine_at), info = paste(scripted, collapse = ", "))
  }

  it("come after the engine's script on a page, a tag and a table", {
    scripts_after_engine(use_hovercraft())
    scripts_after_engine(use_hovercraft(max_pins = 3, keys = FALSE))
    scripts_after_engine(
      tip_on(
        htmltools::tags$button(id = "run", "Run"),
        "Short",
        more = tip_more("Long"),
        pin = TRUE,
        pulse = TRUE,
        when_disabled = "Not now"
      )
    )
    skip_if_not_installed("DT")
    scripts_after_engine(tip_table(
      DT::datatable(data.frame(a = 1:2)),
      id = "t",
      rows = tip_spec("{{ a }}", pin = TRUE, pulse = TRUE, more = "Long")
    ))
  })

  it("register under their own member name and define no other global", {
    root <- normalizePath(testthat::test_path("..", "..", "inst"), mustWork = FALSE)
    skip_if_not(dir.exists(root), "the package's inst/ folder is not here")
    members <- c(
      disabled = "disabled/disabled.js",
      more = "more/more.js",
      pins = "pin/pin.js",
      pulse = "pulse/pulse.js",
      runtime = "runtime/runtime.js",
      shiny = "runtime/shiny.js",
      table = "table/table.js"
    )
    for (member in names(members)) {
      text <- paste(readLines(file.path(root, members[[member]]), warn = FALSE), collapse = "\n")
      expect_match(text, sprintf("%s.register\\(\\s*'%s'", engine_names()$global, member), info = member)
      expect_no_match(text, "window\\.[A-Za-z]+ = ", info = member)
    }
  })
})
