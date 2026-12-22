describe("the argument checks", {
  it("pass a good value without a sound", {
    expect_no_error(arg_string("a", "x"))
    expect_no_error(arg_string(NULL, "x", null_ok = TRUE))
    expect_no_error(arg_string(NA_character_, "x", na_ok = TRUE, min_chars = 0L))
    expect_no_error(arg_flag(TRUE, "x"))
    expect_no_error(arg_list(list(a = 1), "x"))
    expect_no_error(arg_chars("a", "x", null_ok = TRUE))
    expect_no_error(arg_chars(NULL, "x", null_ok = TRUE))
    expect_no_error(arg_data(data.frame(a = 1), "x"))
  })

  it("stop with a classed error that names the argument, what is wrong and the fix", {
    err <- expect_error(arg_string(1, "text"), class = "hc_error_argument")
    expect_match(conditionMessage(err), "text", fixed = TRUE)
    expect_match(conditionMessage(err), "Give one non-empty string", fixed = TRUE)
    expect_error(arg_string(NULL, "x"), class = "hc_error_argument")
    expect_match(conditionMessage(expect_error(arg_string(1, "x", null_ok = TRUE))), "NULL")
    expect_error(arg_flag("yes", "x"), class = "hc_error_argument")
    expect_error(arg_list(list(1), "x"), class = "hc_error_argument")
    expect_error(arg_chars(1, "x"), class = "hc_error_argument")
    expect_error(arg_chars(character(), "x"), class = "hc_error_argument")
    expect_error(arg_data(list(), "x"), class = "hc_error_argument")
  })

  it("take the words of a tip as markdown or as HTML the author marks (#192)", {
    for (x in list(htmltools::tags$b("x"), htmltools::tagList(htmltools::tags$b("x")), htmltools::HTML("<b>x</b>"))) {
      expect_no_error(arg_text(x))
    }
    expect_no_error(arg_text("**x**"))
    expect_no_error(arg_text(NULL))
    expect_no_error(arg_text(NA))
    expect_match(conditionMessage(expect_error(arg_text(1))), "Give one string", fixed = TRUE)
  })

  it("keep braces in the problem as they are", {
    err <- expect_error(check_argument("{oops}", "x", "Fix it."), class = "hc_error_argument")
    expect_match(conditionMessage(err), "{oops}", fixed = TRUE)
  })
})

describe("check_value()", {
  call <- rlang::current_env()
  check <- function(rule, x, ...) check_value(rule, x, "x", call, ...)

  it("gives NULL for NULL, whatever the rule", {
    expect_null(check(list(type = "enum", values = list("a")), NULL))
    expect_null(check(list(type = "integer", min = 0, max = 1), NULL))
  })

  it("takes both ends of each number setting's range and refuses one step beyond, as a whole number", {
    for (name in c("gap", "max_width", "pin_width", "buttons_offset", "delay")) {
      rule <- size_field(name)
      expect_identical(check(rule, rule$min), as.integer(rule$min), info = name)
      expect_identical(check(rule, rule$max), as.integer(rule$max), info = name)
      expect_error(check(rule, rule$min - 1), class = "hc_error_style_range", info = name)
      expect_error(check(rule, rule$max + 1), class = "hc_error_style_range", info = name)
      expect_error(check(rule, rule$min + 0.5), class = "hc_error_style_range", info = name)
      expect_error(check(rule, "1"), class = "hc_error_argument", info = name)
    }
  })

  it("takes each word of an enum setting and refuses another, with the error's own class", {
    for (name in c("join", "join_anchor", "shape", "buttons_shape")) {
      rule <- size_field(name)
      for (word in unlist(rule$values)) {
        expect_identical(check(rule, word, what = "a word"), word, info = name)
      }
      expect_error(check(rule, "nope", what = "a word", class = "my_class"), class = "my_class", info = name)
      expect_error(check(rule, 1, what = "a word"), class = "hc_error_argument", info = name)
    }
  })

  it("takes TRUE or FALSE for a boolean setting", {
    rule <- size_field("buttons_chip")
    expect_true(check(rule, TRUE))
    expect_false(check(rule, FALSE))
    expect_error(check(rule, "yes"), class = "hc_error_argument")
  })

  it("ranges a number by the setting it depends on, and warns where that value takes none", {
    rule <- engine_contract()$settings$join_size
    # The caller names the classes; the rule's own words never form them.
    check <- function(rule, x, ...) {
      check_value(
        rule,
        x,
        "x",
        call,
        what = "a join",
        class = "hc_error_style_join_size",
        warning_class = "hc_warning_join_size",
        ...
      )
    }
    for (type in names(rule$by_join)) {
      part <- rule$by_join[[type]]
      expect_equal(check(rule, part$min, on = type), part$min, info = type)
      expect_equal(check(rule, part$max, on = type), part$max, info = type)
      expect_error(check(rule, part$max + 1, on = type), class = "hc_error_style_join_size", info = type)
    }
    expect_identical(check(rule, 9, on = "arrow"), 9L)
    expect_error(check(rule, 9.5, on = "arrow"), class = "hc_error_style_range")
    expect_identical(check(rule, 2.5, on = "curve"), 2.5)
    expect_warning(expect_null(check(rule, 3, on = "none")), class = "hc_warning_join_size")
    expect_error(check(rule, "3", on = "line"), class = "hc_error_argument")
  })
})

# Valid values for what each export must be given, so that one wrong argument at a time is what it meets.
export_calls <- function() {
  session <- list(sendCustomMessage = function(...) NULL, ns = identity, onFlushed = function(...) NULL)
  tag <- htmltools::div(id = "plot", tabindex = "0")
  calls <- list(
    hovercraft_book = list(run = FALSE),
    tip_badge = list(text = "x"),
    tip_code = list(field = "a"),
    tip_hide = list(id = "a", session = session),
    tip_marker = list(type = "underline"),
    tip_more = list(content = "x"),
    tip_on = list(tag = tag, text = "x"),
    tip_output = list(output = tag),
    tip_show = list(id = "a", session = session),
    tip_spec = list(content = "x"),
    tip_text = list(text = "x"),
    tip_title = list(text = "x"),
    tip_update = list(id = "a", text = "x", session = session)
  )
  if (requireNamespace("reactable", quietly = TRUE)) {
    calls$tip_table <- list(widget = reactable::reactable(data.frame(a = 1)), cells = list(a = "x"))
  }
  calls
}

# The error of a call that is not one of the package's own, as "function(argument = value): message", or NULL.
foreign_error <- function(fn, args, arg, shown) {
  err <- tryCatch(
    {
      suppressWarnings(do.call(fn, args))
      NULL
    },
    error = function(e) e
  )
  if (!is.null(err) && !inherits(err, "hc_error")) {
    paste0(fn, "(", arg, " = ", shown, "): ", conditionMessage(err))
  }
}

describe("every argument of every export", {
  it("is refused with an hc_error when it is wrong, never with an error of base R (#498)", {
    wrong <- list(
      "a function" = function() NULL,
      "an environment" = new.env(),
      "a number" = -1.5,
      "NA" = NA,
      "a word" = "a",
      "an empty string" = "",
      "two words" = c("a", "b"),
      "a list" = list(1),
      "no words" = character()
    )
    calls <- export_calls()
    found <- character()
    for (fn in getNamespaceExports("hovercraft")) {
      if (fn == "tip_table" && is.null(calls$tip_table)) {
        next
      }
      for (arg in setdiff(names(formals(get(fn, asNamespace("hovercraft")))), "...")) {
        for (shown in names(wrong)) {
          args <- if (is.null(calls[[fn]])) list() else calls[[fn]]
          args[arg] <- wrong[shown]
          found <- c(found, foreign_error(fn, args, arg, shown))
        }
      }
    }
    expect_identical(found, character())
  })

  it("names no internal function in the message of a shared check (#498)", {
    err <- expect_error(tip_template(list(type = "html", html = "x", tone = "info")), class = "hc_error_argument")
    expect_identical(as.character(conditionCall(err)[[1]]), "tip_template")
    skip_if_not_installed("withr")
    withr::local_options(hovercraft.contrast_warnings = "no")
    rlang::reset_warning_verbosity("hc-contrast-option")
    warning <- expect_warning(tip_join("line", colour = "#000000"), class = "hc_warning_option")
    expect_identical(as.character(conditionCall(warning)[[1]]), "tip_join")
  })
})
