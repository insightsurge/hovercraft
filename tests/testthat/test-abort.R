describe("problem_bullets()", {
  it("marks every problem and says how many more there were", {
    expect_named(problem_bullets(c("a", "b")), c("x", "x"))
    many <- problem_bullets(paste("problem", 1:12))
    expect_length(many, 11L)
    expect_identical(unname(many[["i"]]), "... and 2 more.")
  })
})

describe("did_you_mean()", {
  it("suggests a close name, and says nothing for a far one", {
    expect_match(did_you_mean("dif", c("diff", "other")), "Did you mean \"diff\"")
    expect_identical(did_you_mean("zzzzzz", c("diff", "other")), "")
  })
})

describe("escape_braces()", {
  it("doubles braces so cli prints them as written", {
    expect_identical(escape_braces("{{ a }}"), "{{{{ a }}}}")
    expect_identical(cli::format_inline(escape_braces("{{ a }}")), "{{ a }}")
  })
})

describe("hc_abort() and hc_warn()", {
  it("add the package's class to the one given", {
    expect_error(hc_abort("x", class = "hc_error_demo"), class = "hc_error")
    expect_error(hc_abort("x", class = "hc_error_demo"), class = "hc_error_demo")
    expect_warning(hc_warn("x", class = "hc_warning_demo"), class = "hc_warning")
  })
  it("format a once-per-session warning only when it is shown, and show it again after a reset", {
    skip_if_not_installed("withr")
    id <- "hc-demo-once"
    rlang::reset_warning_verbosity(id)
    withr::defer(rlang::reset_warning_verbosity(id))
    formatted <- 0L
    real <- cli::format_warning
    local_mocked_bindings(
      format_warning = function(...) {
        formatted <<- formatted + 1L
        real(...)
      },
      .package = "cli"
    )
    warn <- function() {
      hc_warn("Demo {.val {1}}.", class = "hc_warning_demo", .frequency = "once", .frequency_id = id)
    }
    expect_warning(warn(), "Demo 1", class = "hc_warning_demo")
    shown <- formatted
    expect_gt(shown, 0L)
    expect_no_warning(warn())
    expect_identical(formatted, shown)
    rlang::reset_warning_verbosity(id)
    expect_warning(warn(), "Demo 1", class = "hc_warning_demo")
    expect_gt(formatted, shown)
  })
})

describe("abort_as()", {
  it("adds its family to the class it is given", {
    abort <- abort_as("hc_error_demo_family")
    expect_error(abort("x", class = "hc_error_demo", call = NULL), class = "hc_error_demo_family")
    expect_error(abort("x", class = "hc_error_demo", call = NULL), class = "hc_error_demo")
  })
})

describe("said()", {
  it("gives cli a vector that carries attributes as it is, and names the class of what is no vector", {
    expect_error(tip_marker(I("undrline")), "undrline", class = "hc_error_marker_type")
    expect_identical(said(mean), "function")
  })
})
