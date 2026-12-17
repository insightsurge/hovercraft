# icons = on use_hovercraft() and tip_on(): the icons of a tip's own buttons, checked and written as data.
describe("icons =", {
  star <- htmltools::tags$span("*", class = "star")
  button <- function() htmltools::tags$button("Run", id = "run")

  it("writes a tag's icons as HTML on the tag, keyed as the engine's icons are", {
    tag <- tip_on(button(), "Runs", icons = list(pin = star, close = htmltools::HTML("<b>x</b>")))
    words <- jsonlite::fromJSON(htmltools::tagGetAttribute(tag, tip_icons_attribute()))
    expect_identical(words, list(pin = "<span class=\"star\">*</span>", close = "<b>x</b>"))
    expect_identical(tip_icon_keys(), c("pin", "close", "more"))
  })

  it("writes the page's icons as an operation of their own", {
    deps <- use_hovercraft(icons = list(more = star))
    ops <- lapply(Filter(function(d) startsWith(d$name, "hovercraft-icons-"), deps), function(d) {
      jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(d$meta[["hovercraft-ops"]])), simplifyVector = FALSE)
    })
    expect_length(ops, 1L)
    expect_identical(ops[[1]][[1]]$op, "icons")
    expect_identical(ops[[1]][[1]]$icons$more, "<span class=\"star\">*</span>")
  })

  it("keeps the dependencies of the icon tags", {
    dep <- htmltools::htmlDependency("star-font", "1.0", src = c(href = "x"), stylesheet = "a.css")
    with_dep <- htmltools::tags$i(class = "f", dep)
    names_of <- function(x) vapply(htmltools::findDependencies(x), function(d) d$name, "")
    expect_true("star-font" %in% names_of(tip_on(button(), "Runs", icons = list(pin = with_dep))))
    expect_true("star-font" %in% names_of(htmltools::tagList(use_hovercraft(icons = list(pin = with_dep)))))
  })

  it("takes NULL, and leaves no attribute", {
    tag <- tip_on(button(), "Runs", icons = NULL)
    expect_null(htmltools::tagGetAttribute(tag, tip_icons_attribute()))
  })

  it("goes with a tip, and leaves with an earlier one", {
    expect_error(tip_on(button(), "", icons = list(pin = star)), class = "hovercraft_error_icons")
    tag <- tip_on(tip_on(button(), "Runs", icons = list(pin = star)), "Again")
    expect_null(htmltools::tagGetAttribute(tag, tip_icons_attribute()))
  })

  it("refuses what is not a named list of icon tags, and says what it takes", {
    bad <- list(star, "pin", list(star), list(pin = "info"), list(pim = star), list(pin = star, pin = star))
    for (icons in bad) {
      expect_error(tip_on(button(), "Runs", icons = icons), class = "hovercraft_error_icons")
      expect_error(use_hovercraft(icons = icons), class = "hovercraft_error_icons")
    }
    expect_snapshot(error = TRUE, {
      use_hovercraft(icons = list(pim = star))
      use_hovercraft(icons = list(pin = "info"))
      use_hovercraft(icons = star)
    })
  })
})

describe("icons = beside other arguments", {
  star <- htmltools::tags$span("*")
  button <- function() htmltools::tags$button("Run", id = "run")

  it("goes on the wrapper of a disabled control too", {
    tag <- tip_on(button(), "Runs", when_disabled = "Not yet", icons = list(pin = star))
    expect_match(
      as.character(tag),
      "data-hovercraft-icons=[^>]*data-hovercraft-when-disabled"
    )
  })

  it("is taken off by an empty text", {
    tag <- tip_on(tip_on(button(), "Runs", icons = list(pin = star)), "")
    expect_null(htmltools::tagGetAttribute(tag, tip_icons_attribute()))
  })

  it("refuses an icon that renders as nothing", {
    for (empty in list(htmltools::HTML(""), htmltools::tagList(), htmltools::HTML("  "))) {
      expect_error(use_hovercraft(icons = list(pin = empty)), class = "hovercraft_error_icons")
    }
  })
})
