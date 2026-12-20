describe("the argument checks", {
  it("pass a good value without a sound", {
    expect_no_error(tip_arg_string("a", "x"))
    expect_no_error(tip_arg_string(NULL, "x", null_ok = TRUE))
    expect_no_error(tip_arg_string(NA_character_, "x", na_ok = TRUE, min_chars = 0L))
    expect_no_error(tip_arg_flag(TRUE, "x"))
    expect_no_error(tip_arg_list(list(a = 1), "x"))
    expect_no_error(tip_arg_chars("a", "x", null_ok = TRUE))
    expect_no_error(tip_arg_chars(NULL, "x", null_ok = TRUE))
    expect_no_error(tip_arg_data(data.frame(a = 1), "x"))
  })

  it("stop with a classed error that names the argument, what is wrong and the fix", {
    err <- expect_error(tip_arg_string(1, "text"), class = "hovercraft_error_argument")
    expect_match(conditionMessage(err), "text", fixed = TRUE)
    expect_match(conditionMessage(err), "Give one non-empty string", fixed = TRUE)
    expect_error(tip_arg_string(NULL, "x"), class = "hovercraft_error_argument")
    expect_match(conditionMessage(expect_error(tip_arg_string(1, "x", null_ok = TRUE))), "NULL")
    expect_error(tip_arg_flag("yes", "x"), class = "hovercraft_error_argument")
    expect_error(tip_arg_list(list(1), "x"), class = "hovercraft_error_argument")
    expect_error(tip_arg_chars(1, "x"), class = "hovercraft_error_argument")
    expect_error(tip_arg_chars(character(), "x"), class = "hovercraft_error_argument")
    expect_error(tip_arg_data(list(), "x"), class = "hovercraft_error_argument")
  })

  it("take the words of a tip as markdown or as HTML the author marks (#192)", {
    for (x in list(htmltools::tags$b("x"), htmltools::tagList(htmltools::tags$b("x")), htmltools::HTML("<b>x</b>"))) {
      expect_no_error(tip_arg_text(x))
    }
    expect_no_error(tip_arg_text("**x**"))
    expect_no_error(tip_arg_text(NULL))
    expect_no_error(tip_arg_text(NA))
    expect_match(conditionMessage(expect_error(tip_arg_text(1))), "Give one string", fixed = TRUE)
  })

  it("keep braces in the problem as they are", {
    err <- expect_error(tip_arg("{oops}", "x", "Fix it."), class = "hovercraft_error_argument")
    expect_match(conditionMessage(err), "{oops}", fixed = TRUE)
  })
})

describe("tip_check_value()", {
  call <- rlang::current_env()
  check <- function(rule, x, ...) tip_check_value(rule, x, "x", call, ...)

  it("gives NULL for NULL, whatever the rule", {
    expect_null(check(list(type = "enum", values = list("a")), NULL))
    expect_null(check(list(type = "integer", min = 0, max = 1), NULL))
  })

  it("takes both ends of each number setting's range and refuses one step beyond, as a whole number", {
    for (name in c("gap", "max_width", "pin_width", "buttons_offset", "delay")) {
      rule <- tip_size_field(name)
      expect_identical(check(rule, rule$min), as.integer(rule$min), info = name)
      expect_identical(check(rule, rule$max), as.integer(rule$max), info = name)
      expect_error(check(rule, rule$min - 1), class = "hovercraft_error_style_range", info = name)
      expect_error(check(rule, rule$max + 1), class = "hovercraft_error_style_range", info = name)
      expect_error(check(rule, rule$min + 0.5), class = "hovercraft_error_style_range", info = name)
      expect_error(check(rule, "1"), class = "hovercraft_error_argument", info = name)
    }
  })

  it("takes each word of an enum setting and refuses another, with the error's own class", {
    for (name in c("join", "join_anchor", "shape", "buttons_shape")) {
      rule <- tip_size_field(name)
      for (word in unlist(rule$values)) {
        expect_identical(check(rule, word, what = "a word"), word, info = name)
      }
      expect_error(check(rule, "nope", what = "a word", class = "my_class"), class = "my_class", info = name)
      expect_error(check(rule, 1, what = "a word"), class = "hovercraft_error_argument", info = name)
    }
  })

  it("takes TRUE or FALSE for a boolean setting", {
    rule <- tip_size_field("buttons_chip")
    expect_true(check(rule, TRUE))
    expect_false(check(rule, FALSE))
    expect_error(check(rule, "yes"), class = "hovercraft_error_argument")
  })

  it("ranges a number by the setting it depends on, and warns where that value takes none", {
    rule <- tip_contract()$settings$join_size
    # The caller names the classes; the rule's own words never form them.
    check <- function(rule, x, ...) {
      tip_check_value(
        rule,
        x,
        "x",
        call,
        what = "a join",
        class = "hovercraft_error_style_join_size",
        warning_class = "hovercraft_warning_join_size",
        ...
      )
    }
    for (type in names(rule$by_join)) {
      part <- rule$by_join[[type]]
      expect_equal(check(rule, part$min, on = type), part$min, info = type)
      expect_equal(check(rule, part$max, on = type), part$max, info = type)
      expect_error(check(rule, part$max + 1, on = type), class = "hovercraft_error_style_join_size", info = type)
    }
    expect_identical(check(rule, 9, on = "arrow"), 9L)
    expect_error(check(rule, 9.5, on = "arrow"), class = "hovercraft_error_style_range")
    expect_identical(check(rule, 2.5, on = "curve"), 2.5)
    expect_warning(expect_null(check(rule, 3, on = "none")), class = "hovercraft_warning_join_size")
    expect_error(check(rule, "3", on = "line"), class = "hovercraft_error_argument")
  })
})
