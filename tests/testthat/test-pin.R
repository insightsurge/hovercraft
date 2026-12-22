skip_if_not_installed("withr")

button <- function() htmltools::tags$button("Run", id = "run")
attrs <- function(tag) unlist(tag$attribs)

describe("tip_on(pin = )", {
  withr::defer(reset_templates())
  reset_templates()

  it("writes the engine's pin value manual for TRUE, and the classic pin for \"click\"", {
    manual <- tip_on(button(), "Runs", id = "run_tip", pin = TRUE)
    expect_identical(attrs(manual)[[engine_attribute("pin")]], "manual")
    classic <- tip_on(htmltools::tags$span("Runs", tabindex = "0"), "Runs", id = "run_tip", pin = "click")
    expect_identical(attrs(classic)[[engine_attribute("pin")]], "true")
    expect_false(engine_attribute("pin") %in% names(tip_on(button(), "Runs", id = "run_tip")$attribs))
    expect_false(engine_attribute("pin") %in% names(tip_on(button(), "Runs", id = "run_tip", pin = FALSE)$attribs))
  })

  it("takes the id of the tag when there is no id argument, and needs one", {
    expect_identical(attrs(tip_on(button(), "Runs", pin = TRUE))[[engine_attribute("pin")]], "manual")
    expect_error(tip_on(htmltools::tags$div("Row"), "Runs", pin = TRUE), class = "hc_error_pin")
    expect_error(tip_on(htmltools::tags$div("Row"), "Runs", pin = TRUE), "id")
  })

  it("refuses a value that is not NULL, FALSE, TRUE or \"click\"", {
    for (bad in list("manual", "yes", 1, NA, c(TRUE, FALSE))) {
      expect_error(tip_on(button(), "Runs", id = "r", pin = bad), class = "hc_error_argument")
    }
  })

  it("refuses a tag the engine does not pin, because its own click does something else", {
    expect_error(tip_on(htmltools::tags$a("Go", href = "#", id = "a"), "x", pin = TRUE), class = "hc_error_pin")
    expect_error(tip_on(htmltools::tags$button("Go", id = "a", type = "submit"), "x", pin = TRUE), "cannot pin")
    expect_error(tip_on(htmltools::tags$input(id = "a"), "x", pin = "click"), class = "hc_error_pin")
    expect_error(tip_on(htmltools::tags$div(id = "a", contenteditable = "true"), "x", pin = TRUE), "cannot pin")
    expect_no_error(suppressWarnings(tip_on(htmltools::tags$a("Go", id = "a"), "x", pin = TRUE)))
    expect_no_error(tip_on(htmltools::tags$div(id = "a", contenteditable = "false"), "x", pin = TRUE))
    expect_no_error(tip_on(htmltools::tags$button("Go", id = "a", type = "button"), "x", pin = TRUE))
  })

  it("reads the refused tags from the engine's contract, one selector at a time", {
    tag <- function(name, ...) htmltools::tag(name, list(...))
    for (name in c("input", "select", "textarea", "summary", "label")) {
      expect_true(pin_refused(tag(name)), info = name)
    }
    expect_true(pin_refused(tag("button", type = "RESET")))
    expect_true(pin_refused(tag("a", href = "#")))
    # An editable tag is refused whatever its name, as the engine refuses it.
    expect_true(pin_refused(tag("a", contenteditable = NA)))
    expect_false(pin_refused(tag("button")))
    expect_false(pin_refused(tag("span", contenteditable = "False")))
  })

  it("stops on a refused selector it cannot read, so a new form in the engine is not missed", {
    local_mocked_bindings(engine_contract = function() list(refused = list("div > a")))
    expect_error(pin_refused(htmltools::tags$div()), class = "hc_error_pin")
  })

  it("attaches the pin layer only for a tag that can pin, and replaces an earlier pin", {
    names_of <- function(tag) vapply(htmltools::findDependencies(tag), function(x) x$name, "")
    expect_true("hc-pin" %in% names_of(tip_on(button(), "Runs", pin = TRUE)))
    expect_false("hc-pin" %in% names_of(tip_on(button(), "Runs")))
    again <- tip_on(
      tip_on(htmltools::tags$span("Go", tabindex = "0"), "One", id = "go", pin = TRUE),
      "Two",
      id = "go",
      pin = "click"
    )
    expect_identical(sum(names(again$attribs) == engine_attribute("pin")), 1L)
    expect_identical(attrs(again)[[engine_attribute("pin")]], "true")
  })

  it("makes the tagged item announce the pin key, and takes it away with the pin", {
    got <- tip_on(button(), "Runs", id = "run_tip", pin = TRUE)
    expect_identical(attrs(got)[["aria-keyshortcuts"]], toupper(pin_key()))
    expect_identical(
      attrs(tip_on(htmltools::tags$span("Runs", tabindex = "0"), "Runs", id = "run_tip", pin = "click"))[[
        "aria-keyshortcuts"
      ]],
      "P"
    )
    expect_false("aria-keyshortcuts" %in% names(tip_on(button(), "Runs")$attribs))
    off <- tip_on(got, "Runs", pin = FALSE)
    expect_false("aria-keyshortcuts" %in% names(off$attribs))
    # A key shortcut the page wrote itself stays.
    own <- tip_on(htmltools::tags$button("Run", id = "r", `aria-keyshortcuts` = "Alt+R"), "Runs", pin = FALSE)
    expect_identical(attrs(own)[["aria-keyshortcuts"]], "Alt+R")
  })

  it("adds only its own key tokens to the page's, once, and takes only those off", {
    keys <- function(tag) htmltools::tagGetAttribute(tag, "aria-keyshortcuts")
    own <- function() htmltools::tags$button("Run", id = "r", `aria-keyshortcuts` = "Alt+R")
    pinned <- tip_on(own(), "Runs", pin = TRUE)
    expect_identical(keys(pinned), "Alt+R P")
    # Tipped again, the tag has the page's tokens and one of each of ours: never "P P".
    # Tipping a tag again warns once a session (tested in "replaces a pin ... and says so once"); here only the keys count.
    retip <- function(tag, ...) suppressWarnings(tip_on(tag, ...), classes = "hc_warning_retip")
    again <- retip(pinned, "Runs again", pin = TRUE)
    expect_identical(keys(again), "Alt+R P")
    expect_identical(keys(retip(tip_on(button(), "A", pin = TRUE), "B", pin = TRUE)), "P")
    # Without the pin, the page's own token stays and ours goes.
    expect_identical(keys(retip(pinned, "Runs", pin = FALSE)), "Alt+R")
    expect_null(keys(retip(tip_on(button(), "A", pin = TRUE), "B")))
    # A long form that has its button adds M as well, and a page token that is already one of ours is not doubled.
    both <- tip_on(own(), "Runs", pin = TRUE, more = "Long")
    expect_identical(keys(both), "Alt+R P M")
    expect_identical(keys(retip(both, "Runs", pin = TRUE)), "Alt+R P")
    twice <- tip_on(htmltools::tags$button("Run", id = "r", `aria-keyshortcuts` = "P"), "Runs", pin = TRUE)
    expect_identical(keys(twice), "P")
  })

  it("takes NULL, the default, as no pin, and FALSE as never", {
    expect_identical(check_pin(NULL), NULL)
    expect_false(engine_attribute("pin") %in% names(tip_on(button(), "Runs", pin = NULL)$attribs))
    expect_false(engine_attribute("pin") %in% names(tip_on(button(), "Runs", pin = FALSE)$attribs))
    expect_error(tip_on(button(), "Runs", pin = NA), class = "hc_error_argument")
    expect_identical(formals(tip_on)$pin, NULL)
  })

  it("replaces a pin, its id and its events when the tag is tipped again, and says so once", {
    first <- tip_on(button(), "One", id = "run_tip", pin = TRUE, events = "pin")
    rlang::reset_warning_verbosity("hc-retip")
    expect_warning(again <- tip_on(first, "Two"), class = "hc_warning_retip")
    expect_warning(tip_on(first, "Three"), regexp = NA)
    expect_identical(attrs(again)[[engine_names()$attribute]], "Two")
    for (name in c("pin", "id")) {
      expect_false(engine_attribute(name) %in% names(again$attribs))
    }
    expect_false(shiny_attribute() %in% names(again$attribs))
    expect_false("aria-keyshortcuts" %in% names(again$attribs))
    # A call that names an id, events or a pin again does not warn, and neither does pin = FALSE.
    expect_no_warning(tip_on(first, "Two", id = "other_tip", pin = TRUE))
    expect_no_warning(tip_on(first, "Two", pin = FALSE))
    expect_no_warning(tip_on(first, "Two", events = "hint"))
    # A tag whose tip had no id, events or pin has nothing to lose.
    expect_no_warning(tip_on(tip_on(button(), "One"), "Two"))
  })

  it("lets tip_more(on = \"pin\") follow the pin argument", {
    expect_no_error(tip_on(button(), "Short", more = tip_more("Long", on = "pin"), pin = TRUE))
    expect_error(tip_on(button(), "Short", more = tip_more("Long", on = "pin")), class = "hc_error_pin")
  })

  it("warns nothing and writes no pin for a tag with no pin", {
    expect_no_warning(tip_on(button(), "Runs"))
  })
})

describe("the pin layer's files", {
  css <- paste(readLines(system.file("pin", "pin.css", package = "hovercraft")), collapse = "\n")
  js <- paste(readLines(system.file("pin", "pin.js", package = "hovercraft")), collapse = "\n")
  engine <- paste(readLines(system.file("engine", "www", "tip.js", package = "hovercraft")), collapse = "\n")

  it("spell the engine's hint box, which the stacking is written on, and leave the pin button to the engine", {
    expect_true(grepl(paste0(".", engine_names()$css, ":not(.", engine_names()$css, "-pin)"), css, fixed = TRUE))
    expect_true(grepl("-handle`", js, fixed = TRUE))
    expect_true(grepl("${CSS}-handle`", engine, fixed = TRUE))
  })

  it("test for a field with the same selector as the M key's script", {
    field <- function(file) {
      text <- paste(readLines(system.file(file, package = "hovercraft")), collapse = " ")
      regmatches(text, gregexpr("const FIELD =\\s*'[^']*'", text))[[1]]
    }
    pin_field <- field("pin/pin.js")
    expect_length(pin_field, 1L)
    expect_identical(pin_field, field("more/more.js"))
    # A box, a radio and a button take no letters; a text input does.
    expect_match(pin_field, "input:not([type=\"checkbox\"])", fixed = TRUE)
  })

  it("get every name of the engine from R, and write none of the engine's own", {
    expect_false(grepl(engine_names()$attribute, js, fixed = TRUE))
    expect_false(any(vapply(unlist(engine_contract()$attributes), grepl, NA, x = js, fixed = TRUE)))
    dependency <- pin_dependency()
    expect_null(dependency$head)
    config <- jsonlite::fromJSON(
      rawToChar(jsonlite::base64_dec(dependency$meta[["hc-pin-config"]])),
      simplifyVector = TRUE
    )
    expect_identical(config$attributes$pin, engine_attribute("pin"))
    expect_identical(config$attributes$open, engine_contract()$attributes$open)
    expect_identical(config$attributes$part, engine_contract()$attributes$part)
    expect_identical(config$events$hint, engine_contract()$events$hint$name)
    expect_identical(config$events$tip, engine_contract()$events$tip$name)
    expect_identical(config$css, engine_names()$css)
    expect_identical(config$key, "p")
  })

  it("rely on the hint box, the pinned box, the Copy and close buttons and the door the engine still has", {
    # After an engine copy: the layer finds the hint by the engine's class and draws over it; these names must remain.
    expect_true(grepl("const pin = el(doc, 'div', `${CSS} ${CSS}-pin`)", engine, fixed = TRUE))
    expect_true(grepl("hint.setAttribute('role', 'tooltip')", engine, fixed = TRUE))
    expect_true(grepl("`${CSS}-copy`", engine, fixed = TRUE))
    expect_true(grepl("${CSS}-close`", engine, fixed = TRUE))
    expect_true(grepl("pin: (el, opts) =>", engine, fixed = TRUE) || grepl("pin: (el", engine, fixed = TRUE))
  })
})
