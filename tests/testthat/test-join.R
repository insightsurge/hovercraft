tag_html <- function(style) as.character(tip_on(htmltools::tags$button("Run"), "Words", style = style))
# The CSS that dependencies write into the page, read from their operations.
# The ops that dependencies carry for the page, decoded.
ops_of <- function(deps) {
  unlist(
    lapply(Filter(function(dep) !is.null(dep$meta[["hc-ops"]]), deps), function(dep) {
      jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(dep$meta[["hc-ops"]])), simplifyVector = FALSE)
    }),
    recursive = FALSE
  )
}
css_of <- function(deps) {
  ops <- unlist(
    lapply(Filter(function(dep) !is.null(dep$meta[["hc-ops"]]), deps), function(dep) {
      jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(dep$meta[["hc-ops"]])), simplifyVector = FALSE)
    }),
    recursive = FALSE
  )
  paste(vapply(Filter(function(op) identical(op$op, "css"), ops), function(op) op$text, ""), collapse = "\n")
}
join_attribute <- function() tip_attribute("join")
variable <- function(name) paste0("--", sub("^data-", "", tip_names()$attribute), "-", name)

describe("tip_join()", {
  it("takes the engine's types, sizes and anchors, and leaves the size and the anchor to be inherited", {
    got <- tip_join("curve", size = 2.5, anchor = "auto")
    expect_s3_class(got, "hc_join")
    expect_identical(unclass(got), list(type = "curve", size = 2.5, anchor = "auto"))
    expect_identical(unclass(tip_join("arrow")), list(type = "arrow"))
    expect_identical(unclass(tip_join()), list())
    expect_identical(tip_join("arrow", size = 12)$size, 12L)
    expect_identical(tip_join("line", size = 1)$size, 1)
  })

  it("reads its types and anchors from the engine's contract", {
    for (type in unlist(tip_contract()$join$values)) {
      expect_identical(tip_join(type)$type, type)
    }
    for (anchor in tip_join_anchors()) {
      expect_identical(tip_join(anchor = anchor)$anchor, anchor)
    }
  })

  it("leaves type out to keep the preset's join, and checks size against the contract ranges", {
    got <- tip_join(colour = c(light = "#1D4ED8", dark = "#93C5FD"))
    expect_null(got$type)
    expect_identical(got$colour, c(light = "#1d4ed8", dark = "#93c5fd"))
    expect_identical(tip_join(NULL)$type, NULL)
    expect_identical(tip_join(size = 10)$size, 10L)
    expect_identical(tip_join(size = 2.5)$size, 2.5)
    expect_error(tip_join(size = 6), "8 to 12", class = "hc_error_style_join_size")
    expect_error(tip_join(size = 9.5), class = "hc_error_style_range")
    expect_error(tip_join(size = "10"), class = "hc_error_argument")
  })

  it("reads single colours, light/dark pairs and CSS variables, and refuses invalid colours", {
    expect_identical(tip_join(colour = "#0F766E")$colour, c(light = "#0f766e")) |>
      suppressWarnings()
    expect_identical(
      tip_join(colour = c(light = "#1D4ED8", dark = "#93C5FD"))$colour,
      c(light = "#1d4ed8", dark = "#93c5fd")
    )
    expect_identical(tip_join(colour = c(dark = "#93C5FD"))$colour, c(dark = "#93c5fd"))
    expect_identical(tip_join(colour = c(15, 118, 110))$colour, c(light = "#0f766e")) |>
      suppressWarnings()
    expect_identical(tip_join(colour = "--brand-blue")$colour, c(light = "var(--brand-blue)"))
    expect_error(tip_join(colour = "not-a-colour"), class = "hc_error_style_join_colour")
    expect_error(tip_join(colour = c("#111111", "#222222")), class = "hc_error_style_join_colour")
    expect_error(tip_join(colour = 123), class = "hc_error_style_join_colour")
  })

  it("warns below the contract's 3:1 contrast target in light and dark, and keeps the colours", {
    expect_identical(tip_join_contrast_target(), 3L)
    expect_warning(
      got <- tip_join("line", colour = "#eeeeee"),
      "light mode.*1\\.09:1",
      class = "hc_warning_contrast"
    )
    expect_identical(got$colour, c(light = "#eeeeee"))
    expect_warning(
      tip_join("line", colour = "#1D4ED8"),
      "dark mode.*2\\.06:1",
      class = "hc_warning_contrast"
    )
    expect_warning(
      tip_join("line", colour = c(light = "#eeeeee", dark = "#93C5FD")),
      "light mode",
      class = "hc_warning_contrast"
    )
    expect_silent(tip_join("line", colour = c(light = "#1D4ED8", dark = "#93C5FD")))
    expect_silent(tip_join("line", colour = "--brand-blue"))
    expect_silent(tip_join("none", colour = "#eeeeee"))
    withr::local_options(hovercraft.contrast_warnings = FALSE)
    expect_silent(tip_join("line", colour = "#eeeeee"))
    withr::local_options(hovercraft.contrast_warnings = "yes")
    rlang::reset_warning_verbosity("hc-contrast-option")
    expect_warning(tip_join("line", colour = "#eeeeee"), class = "hc_warning_option") |>
      suppressWarnings()
  })

  it("refuses a size the join cannot take, naming the range", {
    arrow <- tip_join_size_rule("arrow")
    stroke <- tip_join_size_rule("curve")
    expect_error(tip_join("arrow", size = arrow$min - 1), "8 to 12", class = "hc_error_style_range")
    expect_error(tip_join("arrow", size = arrow$max + 1), "whole number", class = "hc_error_style_join_size")
    expect_error(tip_join("arrow", size = 9.5), "whole number", class = "hc_error_style_range")
    # The ends of each range are taken.
    expect_identical(c(tip_join("arrow", size = 8)$size, tip_join("arrow", size = 12)$size), c(8L, 12L))
    expect_identical(c(tip_join("line", size = 1)$size, tip_join("line", size = 4)$size), c(1, 4))
    for (type in c("line", "leader", "curve")) {
      expect_error(tip_join(type, size = 0.5), "1 to 4", class = "hc_error_style_range")
      expect_error(tip_join(type, size = stroke$max + 0.1), "decimals", class = "hc_error_style_range")
    }
    expect_error(tip_join("arrow", size = "10"), class = "hc_error_argument")
    expect_error(tip_join("arrow", size = c(8, 9)), class = "hc_error_argument")
    for (bad in list(NA_real_, Inf, "")) {
      expect_error(tip_join("line", size = bad), class = "hc_error_argument")
    }
  })

  it("warns when a join of none is given a size, and writes no size", {
    expect_warning(got <- tip_join("none", size = 3), "no size", class = "hc_warning_join_size")
    expect_null(got$size)
    expect_silent(tip_join("none"))
  })

  it("keeps the documented classes when the engine renames the word a size depends on", {
    grown <- tip_contract()
    sized <- grown$settings$join_size
    sized$depends_on <- "kind"
    sized$by_kind <- sized$by_join
    sized$by_join <- NULL
    grown$settings$join_size <- sized
    local_mocked_bindings(tip_contract = function() grown)
    expect_warning(got <- tip_join("none", size = 3), "no size", class = "hc_warning_join_size")
    expect_null(got$size)
    expect_error(tip_join("arrow", size = 13), "whole number", class = "hc_error_style_join_size")
    expect_error(tip_join("arrow", size = 13), class = "hc_error_style_range")
  })

  it("refuses a type, an anchor or an argument the engine does not have, with the choices", {
    expect_error(tip_join("stalk"), "leader", class = "hc_error_style_join")
    expect_error(tip_join("highlight"), "curve", class = "hc_error_style_join")
    expect_error(tip_join(1), class = "hc_error_argument")
    expect_error(tip_join(anchor = "middle"), "center", class = "hc_error_style_join_anchor")
    expect_error(tip_join(anchor = 1), class = "hc_error_argument")
    expect_error(tip_join("arrow", rounded = TRUE), "rounded", class = "hc_error_style")
    expect_error(tip_join("arrow", 10), "unnamed", class = "hc_error_style")
  })

  it("prints as the call that makes it", {
    expect_identical(
      format(tip_join("line", size = 2, anchor = "end")),
      "tip_join(\"line\", size = 2, anchor = \"end\")"
    )
    expect_identical(format(tip_join("arrow")), "tip_join(\"arrow\")")
    expect_identical(format(tip_join()), "tip_join()")
    # The printed call makes the same object again.
    join <- tip_join("leader", size = 2.5, anchor = "auto", colour = c(light = "#1D4ED8", dark = "#93C5FD"))
    expect_identical(eval(parse(text = format(join))), join)
    single <- suppressWarnings(tip_join(colour = "#0F766E"))
    expect_identical(format(single), "tip_join(colour = \"#0f766e\")")
    expect_identical(suppressWarnings(eval(parse(text = format(single)))), single)
  })
})

describe("tip_style(join = tip_join())", {
  it("keeps a word as it was, and a helper as the same word with a size and an anchor", {
    expect_null(tip_style(join = "curve")$join_size)
    expect_null(tip_style(join = "curve")$join_anchor)
    expect_identical(tip_style(join = "curve")$join, "curve")
    got <- tip_style(join = tip_join("curve", size = 3, anchor = "start"))
    expect_identical(got$join, "curve")
    expect_identical(got$join_size, 3)
    expect_identical(got$join_anchor, "start")
  })

  it("is the same as the helper alone given as the style", {
    helper <- tip_join("leader", size = 2, anchor = "end", colour = c(light = "#1D4ED8", dark = "#93C5FD"))
    expect_identical(tip_as_style(helper), tip_style(join = helper))
    expect_identical(tag_html(helper), tag_html(tip_style(join = helper)))
  })

  it("writes the join colour as light and dark CSS variables without forcing a join type", {
    style <- tip_style("swiss", join = tip_join(colour = c(light = "#1D4ED8", dark = "#93C5FD")))
    expect_null(style$join)
    expect_no_match(tag_html(style), join_attribute(), fixed = TRUE)
    page_css <- css_of(tip_style_page(style))
    expect_match(page_css, paste0(variable("join-colour"), ": #1d4ed8;"), fixed = TRUE)
    expect_match(
      page_css,
      paste0('\\[data-bs-theme="dark"\\] body[^{]*\\{[^}]*', variable("join-colour"), ": #93c5fd;")
    )
    tag <- tip_style_tag(style)
    expect_match(css_of(tag$deps), paste0(variable("join-colour"), ": #1d4ed8;"), fixed = TRUE)
    expect_match(css_of(tag$deps), paste0(variable("join-colour"), ": #93c5fd;"), fixed = TRUE)
    expect_match(tag$attribs[[tip_attribute("set")]], "join-colour", fixed = TRUE)
  })

  it("checks join colour contrast against the preset's or theme's fill in tip_style()", {
    expect_warning(
      tip_style("swiss", join = tip_join(colour = "#93C5FD")),
      "light mode.*1\\.80:1",
      class = "hc_warning_contrast"
    )
    expect_silent(tip_style("swiss", join = tip_join(colour = c(light = "#1D4ED8", dark = "#93C5FD"))))
    expect_warning(
      tip_style(theme = tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff")), join = tip_join(colour = "#1b3a6b")),
      "light and dark mode.*1\\.00:1",
      class = "hc_warning_contrast"
    )
    expect_silent(
      tip_style(
        theme = tip_theme(
          light = list(bg = "#1b3a6b", text = "#ffffff"),
          dark = list(bg = "#161616", text = "#ffffff")
        ),
        join = tip_join(colour = "#93C5FD")
      )
    )
    expect_silent(
      tip_style(
        "swiss",
        theme = tip_theme(
          base = tip_base(
            fill = "#1b3a6b",
            colour = "#ffffff",
            muted = "#dbeafe",
            link = "#dbeafe",
            accent = "#dbeafe",
            focus = "#dbeafe"
          )
        ),
        join = tip_join(colour = "#93C5FD")
      )
    )
  })

  it("merges join colour and theme join-colour token value by value, nearest winning", {
    far <- tip_style(join = tip_join("line", size = 2, colour = c(light = "#1D4ED8", dark = "#93C5FD")))
    dark_only <- tip_style_over(tip_style(join = tip_join(colour = c(dark = "#5EEAD4"))), far)
    expect_identical(dark_only$join, "line")
    expect_identical(dark_only$join_size, 2)
    expect_identical(dark_only$join_colour, c(light = "#1d4ed8", dark = "#5eead4"))
    single <- suppressWarnings(tip_style_over(tip_style(join = tip_join(colour = "#0F766E")), far))
    expect_identical(single$join_colour, c(light = "#0f766e"))
    kept <- tip_style_over(tip_style(join = "curve"), far)
    expect_identical(kept$join, "curve")
    expect_identical(kept$join_colour, c(light = "#1d4ed8", dark = "#93c5fd"))

    # A theme token and tip_join(colour = ) merge under the same nearest-wins rule.
    tok_name <- variable("join-colour")
    tok_style <- tip_style(theme = stats::setNames(list("#0F766E"), tok_name))
    near_join <- tip_style_over(tip_style(join = tip_join(colour = c(light = "#1D4ED8", dark = "#93C5FD"))), tok_style)
    expect_identical(near_join$join_colour, c(light = "#1d4ed8", dark = "#93c5fd"))
    expect_null(near_join$theme$tokens[[tok_name]])
    near_tok <- tip_style_over(tok_style, far)
    expect_null(near_tok$join_colour)
    expect_identical(near_tok$theme$tokens[[tok_name]], "#0f766e")
    both_same <- tip_style(
      theme = stats::setNames(list("#0F766E"), tok_name),
      join = tip_join(colour = c(light = "#1D4ED8", dark = "#93C5FD"))
    )
    expect_match(css_of(tip_style_page(both_same)), paste0(tok_name, ": #1d4ed8;"), fixed = TRUE)
    expect_no_match(css_of(tip_style_page(both_same)), "#0f766e", fixed = TRUE)
  })

  it("gives a dark-only join colour the light value of a farther token", {
    tok_name <- variable("join-colour")
    tok_style <- tip_style(theme = stats::setNames(list("#0F766E"), tok_name))
    dark_only <- tip_style(join = tip_join(colour = c(dark = "#5EEAD4")))
    got <- tip_style_over(dark_only, tok_style)
    expect_identical(got$join_colour, c(light = "#0f766e", dark = "#5eead4"))
    expect_null(got$theme$tokens[[tok_name]])
    css <- css_of(tip_style_page(got))
    expect_match(css, paste0(tok_name, ": #0f766e;"), fixed = TRUE)
    expect_match(css, paste0(tok_name, ": #5eead4;"), fixed = TRUE)
    # A full pair replaces the token.
    full <- tip_style_over(tip_style(join = tip_join(colour = c(light = "#1D4ED8", dark = "#5EEAD4"))), tok_style)
    expect_identical(full$join_colour, c(light = "#1d4ed8", dark = "#5eead4"))
    expect_null(full$theme$tokens[[tok_name]])
  })

  it("refuses the highlight join, which is gone, with the joins that exist", {
    expect_error(tip_style(join = "highlight"), "arrow", class = "hc_error_style_join")
    expect_error(tip_style(join = "highlight"), "not a join", class = "hc_error_style_join")
    expect_false("highlight" %in% tip_join_types())
  })

  it("writes the type as the engine's attribute and the size and anchor as its variables", {
    style <- tip_style(join = tip_join("line", size = 2.5, anchor = "auto"))
    expect_match(tag_html(style), paste0(join_attribute(), "=\"line\""), fixed = TRUE)
    css <- tip_size_css(style, "body")
    expect_match(css, paste0(variable("join-size"), ": 2.5px;"), fixed = TRUE)
    expect_match(css, paste0(variable("join-anchor"), ": auto;"), fixed = TRUE)
    # A tag carries them as its own scoped CSS, a page as the body's.
    tag_css <- css_of(tip_style_tag(style)$deps)
    expect_match(tag_css, paste0(variable("join-size"), ": 2.5px;"), fixed = TRUE)
    expect_match(css_of(tip_style_page(style)), paste0(variable("join-anchor"), ": auto;"), fixed = TRUE)
  })

  it("writes nothing for a plain word, as before", {
    expect_identical(tip_size_css(tip_style(join = "curve"), "body"), "")
    expect_no_match(tag_html(tip_style(join = "curve")), "theme", fixed = TRUE)
  })

  it("writes an arrow's size as a whole number of pixels", {
    expect_match(tip_size_css(tip_style(join = tip_join(size = 10)), "body"), "join-size: 10px;", fixed = TRUE)
  })

  it("merges size and anchor part by part, the nearer winning", {
    far <- tip_style(join = tip_join("line", size = 3, anchor = "start"))
    got <- tip_style_over(tip_style(join = tip_join("line", anchor = "end")), far)
    expect_identical(c(got$join, got$join_size, got$join_anchor), c("line", "3", "end"))
    got <- tip_style_over(tip_style(join = tip_join("line", size = 1.5)), far)
    expect_identical(c(got$join_size, got$join_anchor), c("1.5", "start"))
    # A helper with no anchor keeps the farther anchor, and a helper over a plain word wins with all it gives.
    got <- tip_style_over(tip_style(join = tip_join("line")), far)
    expect_identical(c(got$join_size, got$join_anchor), c("3", "start"))
    got <- tip_style_over(tip_as_style(tip_join("curve", size = 2, anchor = "end")), tip_style(join = "line"))
    expect_identical(c(got$join, got$join_size, got$join_anchor), c("curve", "2", "end"))
    expect_identical(tip_style_over(tip_style(join = "none"), far)$join, "none")
    # A style without a join leaves the far one alone.
    got <- tip_style_over(tip_style(gap = 8), far)
    expect_identical(c(got$join, got$join_size, got$join_anchor), c("line", "3", "start"))
  })

  it("drops a size farther out that the nearer join cannot take", {
    far <- tip_style(join = tip_join("arrow", size = 11))
    expect_null(tip_style_over(tip_style(join = "curve"), far)$join_size)
    expect_null(tip_style_over(tip_style(join = "none"), far)$join_size)
    expect_identical(tip_style_over(tip_style(join = "arrow"), far)$join_size, 11L)
    near_line <- tip_style_over(tip_style(join = "arrow"), tip_style(join = tip_join("line", size = 2.5)))
    expect_null(near_line$join_size)
    expect_identical(tip_style_over(tip_style(gap = 4), far)$join_size, 11L)
    # With no join known, a size is kept: the engine tells whether it fits.
    expect_identical(tip_join_size_over(NULL, 3, NULL), 3)
  })

  it("drops a size the join it merges with cannot take, and says so", {
    rlang::reset_warning_verbosity("hc-join-size-type")
    expect_warning(
      got <- tip_style_over(tip_style(join = tip_join(size = 4)), tip_style(join = "arrow")),
      class = "hc_warning_style_join"
    )
    expect_null(got$join_size)
    expect_identical(got$join, "arrow")
    # A size the merged type takes is kept, with no warning.
    expect_silent(kept <- tip_style_over(tip_style(join = tip_join(size = 10)), tip_style(join = "arrow")))
    expect_identical(kept$join_size, 10L)
  })

  it("does not check a join colour against a fill that is a CSS variable", {
    expect_silent(
      tip_style(
        theme = tip_theme(base = tip_base(fill = "var(--x)", colour = "#fff")),
        join = tip_join(colour = "#eee")
      )
    )
  })

  it("prints a join with a size, an anchor or a colour as the helper", {
    expect_identical(format(tip_style(join = "none")), "tip_style(join = \"none\")")
    expect_identical(
      format(tip_style("modern", join = tip_join("curve", size = 2, anchor = "start"))),
      "tip_style(\"modern\", join = tip_join(\"curve\", size = 2, anchor = \"start\"))"
    )
    expect_identical(
      format(tip_style("swiss", join = tip_join(colour = c(light = "#1D4ED8", dark = "#93C5FD")))),
      "tip_style(\"swiss\", join = tip_join(colour = c(light = \"#1d4ed8\", dark = \"#93c5fd\")))"
    )
  })
})

describe("tip_join() wherever style = goes", {
  it("reaches a table and a target, merged part by part", {
    skip_if_not_installed("DT")
    table <- tip_table(
      DT::datatable(data.frame(a = 1:2, b = 3:4)),
      style = tip_join("line", size = 2),
      cells = list(b = tip_spec("{{ b }}", style = tip_join("line", anchor = "end")))
    )
    # The cell's tips take the table's size and their own anchor.
    expect_match(css_of(htmltools::findDependencies(table)), "join-size: 2px;\n  [^}]*join-anchor: end;")
  })

  it("is written by options(hovercraft.style = ) for every page", {
    withr::local_options(hovercraft.style = tip_join("arrow", size = 10, anchor = "auto"))
    deps <- use_hovercraft()
    expect_match(css_of(deps), paste0(variable("join-size"), ": 10px;"), fixed = TRUE)
    page <- Filter(function(op) identical(op$op, "page"), ops_of(deps))[[1]]
    expect_identical(page$attributes[[join_attribute()]], "arrow")
  })

  it("gives way to a preset the page gives, as the option's pulse does", {
    # The page's own dependency, not the option's.
    own <- function(deps) Filter(function(dep) identical(dep$name, "hc-style"), deps)
    withr::local_options(
      hovercraft.style = tip_join("arrow", size = 10, anchor = "auto", colour = c(light = "#0F766E", dark = "#5EEAD4"))
    )
    deps <- use_hovercraft(style = "lively")
    page <- Filter(function(op) identical(op$op, "page"), ops_of(own(deps)))[[1]]
    expect_true(join_attribute() %in% unlist(page$clear))
    expect_match(css_of(own(deps)), paste0(variable("join-size"), ": initial;"), fixed = TRUE)
    expect_match(css_of(own(deps)), paste0(variable("join-anchor"), ": initial;"), fixed = TRUE)
    expect_match(css_of(own(deps)), paste0(variable("join-colour"), ": initial;"), fixed = TRUE)
    # What the page gives with its preset is kept; only the part it leaves out is cleared. Nothing is cleared without an
    # option.
    deps <- use_hovercraft(
      style = tip_style("lively", join = tip_join("line", size = 2, colour = c(light = "#1D4ED8", dark = "#93C5FD")))
    )
    expect_no_match(css_of(own(deps)), "join-size: initial", fixed = TRUE)
    expect_no_match(css_of(own(deps)), "join-colour: initial", fixed = TRUE)
    expect_match(css_of(own(deps)), "join-anchor: initial", fixed = TRUE)
    page <- Filter(function(op) identical(op$op, "page"), ops_of(own(deps)))[[1]]
    expect_false(join_attribute() %in% unlist(page$clear))
    withr::local_options(hovercraft.style = NULL)
    expect_no_match(css_of(use_hovercraft(style = "lively")), "initial", fixed = TRUE)
  })
})
