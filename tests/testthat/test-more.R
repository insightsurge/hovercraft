describe("the long form's layer files", {
  css <- paste(readLines(system.file("more", "more.css", package = "hovercraft")), collapse = "\n")
  js <- paste(readLines(system.file("more", "more.js", package = "hovercraft")), collapse = "\n")

  it("spell the button's class and the engine's hint box, which the room for the button is reserved on", {
    expect_true(grepl(".hovercraft-more-strip", css, fixed = TRUE))
    expect_true(grepl(paste0(".", tip_names()$css, "[data-hovercraft-more-room]"), css, fixed = TRUE))
    expect_true(grepl("hovercraft-more-strip", js, fixed = TRUE))
  })

  it("get every name of the engine from R, and write none of the engine's own", {
    expect_false(grepl(tip_names()$attribute, js, fixed = TRUE))
    dependency <- tip_more_dependency()
    expect_null(dependency$head)
    config <- jsonlite::fromJSON(
      rawToChar(jsonlite::base64_dec(dependency$meta[["hovercraft-more-config"]])),
      simplifyVector = TRUE
    )
    expect_identical(config$attributes$more, tip_attribute("more"))
    expect_identical(config$attributes$more_template, tip_attribute("more_template"))
    expect_identical(config$attributes$more_on, tip_attribute("more_on"))
    expect_identical(config$attributes$part, tip_contract()$attributes$part)
    expect_identical(config$attributes$held, tip_more_attribute("held"))
    expect_identical(config$attributes$held_template, tip_more_attribute("held-template"))
    expect_identical(config$attributes$label, tip_more_attribute("label"))
    expect_identical(config$events$hint, tip_contract()$events$hint$name)
    expect_identical(config$events$tip, tip_contract()$events$tip$name)
    expect_identical(config$css, tip_names()$css)
    expect_identical(config$key, "m")
    expect_identical(config$labels$more, "More")
    expect_identical(config$labels$less, "Less")
    # The theme's variables the button copies from its box: the `more` block's, from the theme's own table, and the
    # accent; the heading's bleed is not the button's.
    expect_identical(config$look, tip_more_look())
    expect_true(all(
      c(tip_part_var("more", "colour"), tip_part_var("more", "size"), tip_part_var(NULL, "accent")) %in%
        config$look
    ))
    expect_false(tip_part_var("more", "bleed") %in% config$look)
  })

  it("rely on the engine's `more` attributes, which it watches and draws again", {
    engine <- paste(readLines(system.file("engine", "www", "tip.js", package = "hovercraft")), collapse = "\n")
    expect_true(grepl("function keepSpot(", engine, fixed = TRUE))
    expect_true(grepl("more_on", paste(names(tip_contract()$attributes), collapse = " "), fixed = TRUE))
  })
})

describe("the long form's attributes", {
  it("are named after the engine's prefix", {
    expect_identical(tip_more_attribute("held"), paste0("data-", tip_names()$prefix, "-more-held"))
    expect_identical(tip_more_key(), "m")
    expect_identical(tip_keyshortcuts(TRUE, TRUE), "P M")
    expect_identical(tip_keyshortcuts(FALSE, TRUE), "M")
    expect_identical(tip_keyshortcuts(TRUE, FALSE), "P")
    expect_null(tip_keyshortcuts(FALSE, FALSE))
  })

  it("write the marks of a click and of a button that pins, for the script to read", {
    click <- tip_more_values("click", text = "Long")
    expect_named(click, c(tip_more_attribute("held"), tip_more_attribute("click")))
    pinned <- tip_more_values("button", text = "Long", pin = TRUE)
    expect_named(pinned, c(tip_more_attribute("held"), tip_more_attribute("pin")))
    # They are read by name from the dependency's config, not typed in the script.
    config <- jsonlite::fromJSON(
      rawToChar(jsonlite::base64_dec(tip_more_dependency()$meta[["hovercraft-more-config"]])),
      simplifyVector = TRUE
    )
    expect_identical(config$attributes$click, tip_more_attribute("click"))
    expect_identical(config$attributes$pin_too, tip_more_attribute("pin"))
    expect_identical(config$attributes$as, tip_more_attribute("as"))
    expect_identical(config$attributes$where, tip_more_attribute("where"))
    look <- tip_more_values("button", text = "Long", as = "link", where = "start")
    expect_named(look, c(tip_more_attribute("held"), tip_more_attribute("as"), tip_more_attribute("where")))
  })

  it("hold the template of a long form behind the button, or the engine's attributes for the other moments", {
    behind <- tip_more_values("button", template = "more_abc", label = c(more = "Details"))
    expect_named(behind, c(tip_more_attribute("held-template"), tip_more_attribute("label")))
    hover <- tip_more_values("hover", text = "Long")
    expect_identical(hover[[tip_attribute("more")]], "Long")
    expect_identical(hover[[tip_attribute("more_on")]], "hover")
    expect_identical(tip_more_values("pin", template = "more_abc")[[tip_attribute("more_template")]], "more_abc")
  })

  it("are all taken off a tag that is tipped again", {
    tag <- tip_on(htmltools::tags$button("Run"), "Short", more = tip_more("Long", label = "Details"))
    again <- tip_on(tag, "Short only")
    expect_false(any(grepl("-more", names(again$attribs), fixed = TRUE)))
    state <- htmltools::tagAppendAttributes(tag, !!tip_more_attribute("state") := "long")
    expect_false(tip_more_attribute("state") %in% names(tip_on(state, "Short only")$attribs))
  })
})

# The default `tip_more(pin = NULL)`: More pins a tip whose long form holds a Shiny output, when the tip can pin,
# since a hint closes on a click in it (#258).
describe("tip_more(pin = NULL), the default", {
  pins_too <- function(tag) tip_more_attribute("pin") %in% names(tag$attribs)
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
      class = "hovercraft_warning_output_pin"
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
    expect_match(pinning, tip_more_attribute("pin"), fixed = TRUE)
    words <- marks(tip_spec("{{ team }}", pin = TRUE, more = "Long {{ team }}"))
    expect_no_match(words, tip_more_attribute("pin"), fixed = TRUE)
    withr::local_options(rlib_warning_verbosity = "verbose")
    expect_warning(
      no_pin <- marks(tip_spec("{{ team }}", more = output_form())),
      class = "hovercraft_warning_output_pin"
    )
    expect_no_match(no_pin, tip_more_attribute("pin"), fixed = TRUE)
  })
})

# A tip that holds a Shiny output but cannot pin warns: a click in a tip that is not pinned closes it (#258).
describe("a tip that holds an output and cannot pin", {
  item <- function() htmltools::tags$button("Item", id = "item")
  live <- function() tip_template(tip_output("chart"))
  warns <- function(x) expect_warning(x, class = "hovercraft_warning_output_pin")
  withr::local_options(rlib_warning_verbosity = "verbose")

  it("warns in tip_on(), for the short form, the long form or a template defined by name", {
    tip_reset()
    withr::defer(tip_reset())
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
      class = "hovercraft_warning_output_pin"
    )
    expect_snapshot(warning(rows))
    cells <- expect_warning(
      tip_table(DT::datatable(scores), cells = list(wins = live())),
      class = "hovercraft_warning_output_pin"
    )
    expect_match(conditionMessage(cells), "Only the tips of rows can pin", fixed = TRUE)
    expect_no_warning(tip_table(DT::datatable(scores), rows = tip_spec(live(), pin = FALSE)))
    expect_no_warning(tip_table(DT::datatable(scores), cells = list(wins = tip_spec(live(), pin = FALSE))))
    expect_no_warning(tip_table(DT::datatable(scores), rows = tip_spec(live(), pin = TRUE), id = "scores"))
  })

  it("is given once per output in an R session", {
    withr::local_options(rlib_warning_verbosity = NULL)
    once <- tip_template(tip_output(paste0("once_", substr(rlang::hash(Sys.time()), 1L, 8L))))
    expect_warning(tip_on(item(), template = once), class = "hovercraft_warning_output_pin")
    expect_no_warning(tip_on(item(), template = once))
  })
})

describe("tip_more(where = \"top\")", {
  it("is a place of its own, which the tag carries", {
    tag <- tip_on(htmltools::tags$button("Run"), "Runs.", more = tip_more("Long.", where = "top"))
    expect_true(grepl("data-hovercraft-more-where=\"top\"", as.character(tag), fixed = TRUE))
  })

  it("holds no link", {
    expect_error(tip_more("Long.", as = "link", where = "top"), class = "hovercraft_error_argument")
    expect_snapshot(error = TRUE, tip_more("Long.", as = "link", where = "top"))
  })
})
