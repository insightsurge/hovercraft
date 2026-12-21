# tip_toolbar(icons = ): the icons of a tip's own buttons, checked and written as data wherever a style goes.
describe("tip_toolbar(icons = )", {
  star <- htmltools::tags$span("*", class = "star")
  plus <- htmltools::tags$span("+", class = "plus")
  button <- function() htmltools::tags$button("Run", id = "run")
  written <- function(tag) jsonlite::fromJSON(htmltools::tagGetAttribute(tag, tip_icons_attribute()))
  icons_op <- function(deps) {
    ops <- lapply(Filter(function(d) !is.null(d$meta[["hc-ops"]]), deps), function(d) {
      jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(d$meta[["hc-ops"]])), simplifyVector = FALSE)
    })
    Filter(function(op) identical(op$op, "icons"), unlist(ops, recursive = FALSE))
  }
  # A style that carries only these icons.
  with_icons <- function(icons, ...) tip_style(..., toolbar = tip_toolbar(icons = icons))
  names_of <- function(x) vapply(htmltools::findDependencies(x), function(d) d$name, "")

  it("writes a tag's icons as HTML on the tag, keyed as the engine's icons are", {
    style <- with_icons(list(pin = star, close = htmltools::HTML("<b>x</b>")))
    tag <- tip_on(button(), "Runs", style = style)
    expect_identical(written(tag), list(pin = "<span class=\"star\">*</span>", close = "<b>x</b>"))
    expect_identical(tip_icon_keys(), c("pin", "close", "more"))
  })

  it("writes the page's icons as an operation, from use_hovercraft() and from the option", {
    op <- icons_op(use_hovercraft(style = with_icons(list(more = star), "sober")))
    expect_length(op, 1L)
    expect_identical(op[[1]]$icons$more, "<span class=\"star\">*</span>")
    withr::local_options(hovercraft.style = with_icons(list(pin = plus)))
    tag <- tip_on(button(), "Runs")
    expect_identical(icons_op(htmltools::findDependencies(tag))[[1]]$icons$pin, "<span class=\"plus\">+</span>")
  })

  it("takes the nearer icon one key at a time, a spec's over its table's", {
    far <- with_icons(list(pin = star, close = star))
    near <- with_icons(list(pin = plus))
    over <- tip_style_over(near, far)
    expect_identical(over$icons$html$pin, "<span class=\"plus\">+</span>")
    expect_identical(over$icons$html$close, "<span class=\"star\">*</span>")
    expect_identical(tip_style_over(near, tip_style("sober"))$icons, near$icons)
    expect_identical(tip_style_over(tip_style("sober"), far)$icons, far$icons)
  })

  it("keeps the dependencies of the icon tags, on a tag and on the page", {
    dep <- htmltools::htmlDependency("star-font", "1.0", src = c(href = "x"), stylesheet = "a.css")
    style <- with_icons(list(pin = htmltools::tags$i(class = "f", dep)))
    expect_true("star-font" %in% names_of(tip_on(button(), "Runs", style = style)))
    expect_true("star-font" %in% names_of(htmltools::tagList(use_hovercraft(style = style))))
  })

  it("goes on the wrapper of a disabled control too", {
    tag <- tip_on(button(), "Runs", when_disabled = "Not yet", style = with_icons(list(pin = star)))
    expect_match(as.character(tag), "data-hc-icons=[^>]*data-hc-when-disabled")
  })

  it("leaves with an earlier tip", {
    first <- tip_on(button(), "Runs", style = with_icons(list(pin = star)))
    for (again in list(tip_on(first, "Again"), tip_on(first, ""))) {
      expect_null(htmltools::tagGetAttribute(again, tip_icons_attribute()))
    }
  })

  it("is no longer an argument of tip_style()", {
    expect_error(tip_style(icons = list(pin = star)), "icons", class = "hc_error_style")
  })

  it("is not an argument of tip_on() or use_hovercraft()", {
    expect_error(use_hovercraft(icons = list(pin = star)), "unused argument")
    expect_error(tip_on(button(), "Runs", icons = list(pin = star)), class = "hc_error_argument")
  })

  it("prints as a call that gives the same icons again", {
    style <- with_icons(list(pin = star, more = plus))
    printed <- format(style)
    expect_match(printed, "pin = htmltools::HTML(", fixed = TRUE)
    expect_identical(eval(parse(text = printed))$icons$html, style$icons$html)
  })

  it("refuses what is not a named list of icon tags, and says what it takes", {
    bad <- list(star, "pin", list(star), list(pin = "info"), list(pim = star), list(pin = star, pin = star))
    for (icons in bad) {
      expect_error(tip_toolbar(icons = icons), class = "hc_error_icons")
    }
    expect_snapshot(error = TRUE, {
      tip_toolbar(icons = list(pim = star))
      tip_toolbar(icons = list(pin = "info"))
      tip_toolbar(icons = star)
    })
  })

  it("refuses an icon that renders as nothing", {
    for (empty in list(htmltools::HTML(""), htmltools::tagList(), htmltools::HTML("  "))) {
      expect_error(tip_toolbar(icons = list(pin = empty)), class = "hc_error_icons")
    }
  })

  it("merges a template's title icon with toolbar icons key by key, keeping both dependencies", {
    title_key <- tip_title_icon_key()
    expect_true(title_key %in% unlist(tip_contract()$icons$keys))
    pin_dep <- htmltools::htmlDependency("pin-font", "1.0", src = c(href = "x"), stylesheet = "p.css")
    title_dep <- htmltools::htmlDependency("title-font", "1.0", src = c(href = "y"), stylesheet = "t.css")
    style <- with_icons(list(pin = htmltools::tags$i(class = "p", pin_dep)))
    title_icon <- tip_check_title_icon(htmltools::tags$i(class = "t", title_dep))
    look <- tip_style_with_title_icon(style, title_icon)
    parsed <- jsonlite::fromJSON(look$attribs[[tip_icons_attribute()]])
    expect_identical(parsed[[title_key]], "<i class=\"t\"></i>")
    expect_identical(parsed$pin, "<i class=\"p\"></i>")
    dep_names <- vapply(look$deps, function(d) d$name, "")
    expect_true(all(c("pin-font", "title-font") %in% dep_names))

    # A style carrying its own title key wins over the template's icon (nearest value wins).
    # No public route sets a title key on a style yet (`tip_toolbar(icons = )` refuses it), so this half builds one by hand.
    own_title <- style
    own_title$icons$html[[title_key]] <- "<span class=\"own\">o</span>"
    over <- tip_style_with_title_icon(own_title, title_icon)
    expect_identical(
      jsonlite::fromJSON(over$attribs[[tip_icons_attribute()]])[[title_key]],
      "<span class=\"own\">o</span>"
    )
  })
})
