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

  it("say the words are markdown when given a tag, and point to templates", {
    for (x in list(htmltools::tags$b("x"), htmltools::tagList(htmltools::tags$b("x")), htmltools::HTML("<b>x</b>"))) {
      err <- expect_error(tip_arg_text(x), class = "hovercraft_error_argument")
      expect_match(conditionMessage(err), "markdown", fixed = TRUE)
      expect_match(conditionMessage(err), "**bold**", fixed = TRUE)
      expect_match(conditionMessage(err), "HTML tags are not taken", fixed = TRUE)
      expect_match(conditionMessage(err), "tip_template()", fixed = TRUE)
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
