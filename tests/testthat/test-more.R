describe("the long form's layer files", {
  css <- paste(readLines(system.file("more", "more.css", package = "hovercraft")), collapse = "\n")
  js <- paste(readLines(system.file("more", "more.js", package = "hovercraft")), collapse = "\n")

  it("spell the button's class and the engine's hint box, which the room for the button is reserved on", {
    expect_true(grepl(".hc-more-strip", css, fixed = TRUE))
    expect_true(grepl(paste0(".", engine_names()$css, "[data-hc-more-room]"), css, fixed = TRUE))
    expect_true(grepl("hc-more-strip", js, fixed = TRUE))
  })

  it("get every name of the engine from R, and write none of the engine's own", {
    expect_false(grepl(engine_names()$attribute, js, fixed = TRUE))
    expect_false(any(vapply(unlist(engine_contract()$attributes), grepl, NA, x = js, fixed = TRUE)))
    dependency <- more_dependency()
    expect_null(dependency$head)
    config <- jsonlite::fromJSON(
      rawToChar(jsonlite::base64_dec(dependency$meta[["hc-more-config"]])),
      simplifyVector = TRUE
    )
    expect_identical(config$attributes$more, engine_attribute("more"))
    expect_identical(config$attributes$more_template, engine_attribute("more_template"))
    expect_identical(config$attributes$more_on, engine_attribute("more_on"))
    expect_identical(config$attributes$part, engine_contract()$attributes$part)
    expect_identical(config$attributes$held, more_attribute("held"))
    expect_identical(config$attributes$held_template, more_attribute("held-template"))
    expect_identical(config$attributes$label, more_attribute("label"))
    expect_identical(config$events$hint, engine_contract()$events$hint$name)
    expect_identical(config$events$tip, engine_contract()$events$tip$name)
    expect_identical(config$css, engine_names()$css)
    expect_identical(config$key, "m")
    expect_identical(config$labels$more, "More")
    expect_identical(config$labels$less, "Less")
    # The theme's variables the button copies from its box: the `more` block's, from the theme's own table, and the
    # accent; the heading's bleed is not the button's.
    expect_identical(config$look, more_look())
    expect_true(all(
      c(part_var("more", "colour"), part_var("more", "size"), part_var(NULL, "accent")) %in%
        config$look
    ))
    expect_false(part_var("more", "bleed") %in% config$look)
    # The width of the focus ring, which the contrast preset sets on the box (#505), under the engine's own name.
    width <- paste0("--", engine_names()$prefix, "-tip-", engine_contract()$presets_fields$fields$focus_width$maps_to)
    expect_true(width %in% config$look)
  })

  it("rely on the engine's `more` attributes, which it watches and draws again", {
    engine <- paste(readLines(system.file("engine", "www", "tip.js", package = "hovercraft")), collapse = "\n")
    expect_true(grepl("function keepSpot(", engine, fixed = TRUE))
    expect_true(grepl("more_on", paste(names(engine_contract()$attributes), collapse = " "), fixed = TRUE))
  })
})

describe("the long form's attributes", {
  it("are named after the engine's prefix", {
    expect_identical(more_attribute("held"), paste0("data-", engine_names()$prefix, "-more-held"))
    expect_identical(more_key(), "m")
    expect_identical(aria_keyshortcuts(TRUE, TRUE), "P M")
    expect_identical(aria_keyshortcuts(FALSE, TRUE), "M")
    expect_identical(aria_keyshortcuts(TRUE, FALSE), "P")
    expect_null(aria_keyshortcuts(FALSE, FALSE))
  })

  it("write the marks of a click and of a button that pins, for the script to read", {
    click <- more_values("click", text = "Long")
    expect_named(click, c(more_attribute("held"), more_attribute("click")))
    pinned <- more_values("button", text = "Long", pin = TRUE)
    expect_named(pinned, c(more_attribute("held"), more_attribute("pin")))
    # They are read by name from the dependency's config, not typed in the script.
    config <- jsonlite::fromJSON(
      rawToChar(jsonlite::base64_dec(more_dependency()$meta[["hc-more-config"]])),
      simplifyVector = TRUE
    )
    expect_identical(config$attributes$click, more_attribute("click"))
    expect_identical(config$attributes$pin_too, more_attribute("pin"))
    expect_identical(config$attributes$as, more_attribute("as"))
    expect_identical(config$attributes$where, more_attribute("where"))
    look <- more_values("button", text = "Long", as = "link", where = "start")
    expect_named(look, c(more_attribute("held"), more_attribute("as"), more_attribute("where")))
  })

  it("hold the template of a long form behind the button, or the engine's attributes for the other moments", {
    behind <- more_values("button", template = "more_abc", label = c(more = "Details"))
    expect_named(behind, c(more_attribute("held-template"), more_attribute("label")))
    hover <- more_values("hover", text = "Long")
    expect_identical(hover[[engine_attribute("more")]], "Long")
    expect_identical(hover[[engine_attribute("more_on")]], "hover")
    expect_identical(more_values("pin", template = "more_abc")[[engine_attribute("more_template")]], "more_abc")
  })

  it("are all taken off a tag that is tipped again", {
    tag <- tip_on(htmltools::tags$button("Run"), "Short", more = tip_more("Long", label = "Details"))
    again <- tip_on(tag, "Short only")
    expect_false(any(grepl("-more", names(again$attribs), fixed = TRUE)))
    state <- htmltools::tagAppendAttributes(tag, !!more_attribute("state") := "long")
    expect_false(more_attribute("state") %in% names(tip_on(state, "Short only")$attribs))
  })
})

# The default `tip_more(pin = NULL)`: More pins a tip whose long form holds a Shiny output, when the tip can pin,
# since a hint closes on a click in it (#258).
describe("tip_more(pin = NULL), the default", {
  pins_too <- function(tag) more_attribute("pin") %in% names(tag$attribs)
  item <- function() htmltools::tags$button("Item", id = "item")
  output_form <- function() tip_template(tip_output("chart"))

  it("pins on More when the long form holds an output and the tip can pin", {
    expect_true(pins_too(tip_on(item(), "Short", id = "item", pin = TRUE, more = output_form())))
    expect_true(pins_too(tip_on(item(), "Short", id = "item", pin = TRUE, more = tip_more(output_form()))))
  })

  it("does not pin for words alone, for a tip that cannot pin, with pin = FALSE, or with another moment", {
    expect_false(pins_too(tip_on(item(), "Short", id = "item", pin = TRUE, more = "Long words")))
    withr::local_options(rlib_warning_verbosity = "verbose")
    expect_warning(
      no_pin <- tip_on(item(), "Short", more = output_form()),
      class = "hc_warning_output_pin"
    )
    expect_false(pins_too(no_pin))
    expect_false(pins_too(tip_on(
      item(),
      "Short",
      id = "item",
      pin = TRUE,
      more = tip_more(output_form(), pin = FALSE)
    )))
    expect_false(pins_too(tip_on(
      item(),
      "Short",
      id = "item",
      pin = TRUE,
      more = tip_more(output_form(), on = "hover")
    )))
  })

  it("decides per row in tip_table(): a row that pins and holds an output pins on More", {
    scores <- data.frame(team = c("Owls", "Foxes"), wins = c(7, 5))
    marks <- function(rows) {
      got <- tip_table(DT::datatable(scores), rows = rows, id = "scores")
      paste(as.character(got$x$options$createdRow), collapse = "")
    }
    skip_if_not_installed("DT")
    pinning <- marks(tip_spec("{{ team }}", pin = TRUE, more = output_form()))
    expect_match(pinning, more_attribute("pin"), fixed = TRUE)
    words <- marks(tip_spec("{{ team }}", pin = TRUE, more = "Long {{ team }}"))
    expect_no_match(words, more_attribute("pin"), fixed = TRUE)
    withr::local_options(rlib_warning_verbosity = "verbose")
    expect_warning(
      no_pin <- marks(tip_spec("{{ team }}", more = output_form())),
      class = "hc_warning_output_pin"
    )
    expect_no_match(no_pin, more_attribute("pin"), fixed = TRUE)
  })
})

# A tip that holds a Shiny output but cannot pin warns: a click in a tip that is not pinned closes it (#258).
describe("a tip that holds an output and cannot pin", {
  item <- function() htmltools::tags$button("Item", id = "item")
  live <- function() tip_template(tip_output("chart"))
  warns <- function(x) expect_warning(x, class = "hc_warning_output_pin")
  withr::local_options(rlib_warning_verbosity = "verbose")

  it("warns in tip_on(), for the short form, the long form or a template defined by name", {
    reset_templates()
    withr::defer(reset_templates())
    warns(tip_on(item(), template = live()))
    warns(tip_on(item(), "Short", more = live()))
    tip_define(live_chart = live())
    warns(tip_on(item(), template = "live_chart"))
  })

  it("is quiet with pin = TRUE, with pin = FALSE, or with no output", {
    expect_no_warning(tip_on(item(), template = live(), id = "item", pin = TRUE))
    expect_no_warning(tip_on(item(), template = live(), pin = FALSE))
    expect_no_warning(tip_on(item(), "Short", more = "Long words"))
  })

  it("names the fix for rows, and for cells, which cannot pin", {
    skip_if_not_installed("DT")
    scores <- data.frame(team = c("Owls", "Foxes"), wins = c(7, 5))
    rows <- expect_warning(
      tip_table(DT::datatable(scores), rows = live()),
      class = "hc_warning_output_pin"
    )
    expect_snapshot(warning(rows))
    cells <- expect_warning(
      tip_table(DT::datatable(scores), cells = list(wins = live())),
      class = "hc_warning_output_pin"
    )
    expect_match(conditionMessage(cells), "Only the tips of rows can pin", fixed = TRUE)
    expect_no_warning(tip_table(DT::datatable(scores), rows = tip_spec(live(), pin = FALSE)))
    expect_no_warning(tip_table(DT::datatable(scores), cells = list(wins = tip_spec(live(), pin = FALSE))))
    expect_no_warning(tip_table(DT::datatable(scores), rows = tip_spec(live(), pin = TRUE), id = "scores"))
  })

  it("is given once per output in an R session", {
    withr::local_options(rlib_warning_verbosity = NULL)
    once <- tip_template(tip_output(paste0("once_", substr(rlang::hash(Sys.time()), 1L, 8L))))
    expect_warning(tip_on(item(), template = once), class = "hc_warning_output_pin")
    expect_no_warning(tip_on(item(), template = once))
  })
})

describe("tip_more(where = \"top\")", {
  it("is a place of its own, which the tag carries", {
    tag <- tip_on(htmltools::tags$button("Run"), "Runs.", more = tip_more("Long.", where = "top"))
    expect_true(grepl("data-hc-more-where=\"top\"", as.character(tag), fixed = TRUE))
  })

  it("holds no link", {
    expect_error(tip_more("Long.", as = "link", where = "top"), class = "hc_error_argument")
    expect_snapshot(error = TRUE, tip_more("Long.", as = "link", where = "top"))
  })
})

describe("tip_more(cue = )", {
  cue <- engine_attribute("more_cue")
  words <- engine_contract()$more$cue
  run <- function(...) tip_on(htmltools::tags$button("Run"), "Runs.", id = "run", pin = TRUE, more = tip_more(...))

  it("writes the engine's words for no cue and for the usual one, whenever the long form shows (#432)", {
    expect_true("none" %in% unlist(words$values))
    for (on in c("button", "hover", "pin")) {
      expect_null(htmltools::tagGetAttribute(run("Long.", on = on), cue), info = on)
      expect_identical(htmltools::tagGetAttribute(run("Long.", on = on, cue = FALSE), cue), "none", info = on)
      # Written out, since the engine reads the nearest one above: a tag in one without a cue can have its own.
      expect_identical(htmltools::tagGetAttribute(run("Long.", on = on, cue = TRUE), cue), words$default, info = on)
    }
  })

  it("goes with the tip when the tag is tipped again", {
    again <- tip_on(run("Long.", on = "pin", cue = FALSE), "Runs.", id = "run", pin = TRUE)
    expect_null(htmltools::tagGetAttribute(again, cue))
  })

  it("reaches the rows of a table", {
    skip_if_not_installed("reactable")
    rows <- function(...) {
      spec <- tip_spec("{{ a }}", more = tip_more("Long.", on = "pin", ...), pin = TRUE)
      got <- tip_table(reactable::reactable(data.frame(a = 1)), rows = spec, id = "t")
      got$jsHooks$render[[1]]$data$rows$attrs[[cue]]
    }
    expect_identical(rows(cue = FALSE), "none")
    expect_null(rows())
  })

  it("is TRUE, FALSE or NULL, and needs a long form", {
    for (bad in list("none", NA, c(TRUE, FALSE), 0)) {
      expect_error(tip_more("Long.", cue = bad), "cue", class = "hc_error_argument")
    }
    expect_error(tip_more(NA, cue = FALSE), "cue", class = "hc_error_argument")
  })
})
