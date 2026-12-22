describe("the block functions", {
  it("make classed lists in the engine's words", {
    expect_identical(unclass(tip_title("{{ label }}")), list(type = "title", text = "{{ label }}"))
    expect_identical(unclass(tip_text("**x**")), list(type = "text", text = "**x**"))
    expect_identical(unclass(tip_badge("ok")), list(type = "badge", text = "ok"))
    expect_identical(unclass(tip_badge("{{ s }}", status = "warning"))$tone, "warning")
    expect_identical(unclass(tip_code("sql")), list(type = "code", field = "sql"))
    expect_identical(unclass(tip_code("sql", language = "sql"))$language, "sql")
    for (block in list(tip_title("a"), tip_text("a"), tip_badge("a"), tip_fields(A = "a"), tip_code("a"))) {
      expect_s3_class(block, "hc_block")
    }
  })

  it("give a text block a size, one of two words, and none when it is left out (#449)", {
    # Written out on purpose, not read from the contract: the help page states them, so an engine copy that changes them
    # must fail here and bring the help page along.
    for (size in c("small", "large")) {
      expect_identical(unclass(tip_text("a", size = size)), list(type = "text", text = "a", size = size))
      expect_identical(unclass(tip_text(htmltools::tags$b("a"), size = size))$size, size)
      # A block written as a plain list is checked the same way.
      plain <- list(list(type = "text", text = "a", size = size), list(type = "html", html = "<b>a</b>", size = size))
      expect_identical(vapply(tip_template(plain[[1]], plain[[2]]), function(block) block$size, ""), c(size, size))
    }
    expect_null(unclass(tip_text("a"))$size)
    expect_match(to_json(blocks_plain(tip_template(tip_text("a", size = "large")))), "\"size\":\"large\"", fixed = TRUE)
  })

  it("stop on any other size, and list the two (#449)", {
    for (bad in list("huge", "", 14, "14px", NA, c("small", "large"), TRUE)) {
      expect_error(tip_text("a", size = bad), "small.*large", class = "hc_error_argument")
    }
    expect_error(tip_text(htmltools::tags$b("a"), size = "huge"), "small.*large", class = "hc_error_argument")
    expect_error(tip_template(list(type = "text", text = "a", size = "huge")), class = "hc_error_argument")
    expect_error(tip_template(list(type = "html", html = "a", size = "huge")), class = "hc_error_argument")
    # Only the look of a text block has a size.
    expect_error(
      tip_template(list(type = "html", html = "a", as = "title", size = "small")),
      "size",
      class = "hc_error_argument"
    )
  })

  it("write a badge's status into the engine's tone field, for each of the four words or a placeholder", {
    # Written out on purpose, not read from the contract: the help page states it, so an engine copy that changes it must
    # fail here and bring the help page along.
    for (status in c("success", "warning", "danger", "info")) {
      expect_identical(unclass(tip_badge("a", status = status))$tone, status)
    }
    expect_identical(unclass(tip_badge("{{ label }}", status = "{{ tone }}"))$tone, "{{ tone }}")
    expect_null(unclass(tip_badge("a"))$tone)
  })

  it("check the placeholder syntax when a badge's status uses one", {
    expect_error(tip_badge("a", status = "{{ }}"), class = "hc_error_placeholder")
    expect_error(tip_badge("a", status = "{{ tone"), class = "hc_error_placeholder")
    expect_error(tip_badge("a", status = "{{ tone | nope }}"), class = "hc_error_placeholder")
  })

  it("take a status placeholder only when it is the whole value", {
    expect_s3_class(tip_badge("a", status = "{{ tone }}"), "hc_block")
    expect_s3_class(tip_badge("a", status = "  {{ tone }}  "), "hc_block")
    # "pre success" is not one of the four words, so a badge made from it would always be plain.
    expect_error(tip_badge("a", status = "pre {{ tone }}"), class = "hc_error_status")
    expect_error(tip_badge("a", status = "{{ tone }} post"), class = "hc_error_status")
    expect_error(tip_badge("a", status = "{{ a }}{{ b }}"), class = "hc_error_status")
  })

  it("stop on any other status word, and list the four", {
    err <- expect_error(tip_badge("a", status = "ok"), class = "hc_error_status")
    for (word in c("success", "warning", "danger", "info")) {
      expect_match(conditionMessage(err), word, fixed = TRUE)
    }
    expect_error(tip_badge("a", status = "Warning"), class = "hc_error_status")
    expect_error(tip_badge("a", tone = "warning"), "unused argument")
  })

  it("make fields as an array of label and value pairs, one pair too", {
    one <- tip_fields(Records = "{{ records | number:0 }}")
    expect_identical(unclass(one)$fields, list(list(label = "Records", value = "{{ records | number:0 }}")))
    two <- tip_fields(A = "a", B = "b")
    expect_length(unclass(two)$fields, 2L)
  })

  it("check each argument, with an error of the package's class that says the fix", {
    expect_error(tip_title(1), "text", class = "hc_error_argument")
    expect_error(tip_title(""), "text", class = "hc_error_argument")
    expect_error(tip_badge("a", status = 1), "status", class = "hc_error_argument")
    expect_error(tip_fields(), "\\.\\.\\.", class = "hc_error_argument")
    expect_error(tip_fields("a"), "\\.\\.\\.", class = "hc_error_argument")
    expect_error(tip_fields(A = 1), "A", class = "hc_error_argument")
    expect_error(tip_code(1), "field", class = "hc_error_argument")
    expect_error(tip_code("a", language = 1), "language", class = "hc_error_argument")
    expect_error(tip_code("a", copy = "yes"), "copy", class = "hc_error_argument")
  })

  it("check the placeholders in every text", {
    expect_error(tip_title("{{ a"), class = "hc_error_placeholder")
    expect_error(tip_text("{{ a | nope }}"), class = "hc_error_placeholder")
    expect_error(tip_badge("{{ }}"), class = "hc_error_placeholder")
    expect_error(tip_fields(A = "{{ a | number:x }}"), class = "hc_error_placeholder")
  })

  it("accept {{ in a label, but warn: a label is plain text", {
    expect_warning(tip_fields(`{{ a }}` = "b"), class = "hc_warning_label")
  })

  it("take Copy, which the engine draws in a tip that stays open, and write nothing for no Copy", {
    expect_true(tip_code("a", copy = TRUE)$copy)
    expect_false("copy" %in% names(tip_code("a")))
    expect_error(tip_code("a", copy = "yes"), class = "hc_error_argument")
  })

  it("print one line", {
    expect_output(print(tip_title("a")), "<tip block: title>", fixed = TRUE)
    expect_output(returned <- print(tip_title("a")))
    expect_identical(returned, tip_title("a"))
  })
})

describe("tip_title(kicker =, meta =)", {
  it("writes the lines above and under the title into the engine's title block", {
    block <- tip_title("{{ label }}", kicker = "{{ area }}", meta = "Updated {{ day }}")
    expect_identical(
      unclass(block),
      list(type = "title", text = "{{ label }}", kicker = "{{ area }}", meta = "Updated {{ day }}")
    )
    listed <- tip_template(list(type = "title", text = "a", kicker = "k", meta = "m"))
    expect_identical(tip_template(tip_title("a", kicker = "k", meta = "m")), listed)
  })

  it("takes one string with placeholders, checked as the title's are", {
    expect_error(tip_title("a", kicker = 1), "kicker", class = "hc_error_argument")
    expect_error(tip_title("a", meta = ""), "meta", class = "hc_error_argument")
    expect_error(tip_title("a", kicker = "{{ x"), class = "hc_error_placeholder")
    expect_error(tip_title("a", meta = "{{ x"), class = "hc_error_placeholder")
  })

  it("keeps a record column that only the kicker or the meta names", {
    on <- tip_on(
      htmltools::tags$button("Run"),
      template = tip_template(tip_title("t", kicker = "{{ area }}", meta = "{{ day }}")),
      record = list(area = "Coast", day = "Monday", secret = "no")
    )
    out <- as.character(on)
    expect_match(out, "Coast", fixed = TRUE)
    expect_match(out, "Monday", fixed = TRUE)
  })

  it("takes plain words only, and no HTML title beside them", {
    bold <- htmltools::tags$b("Saved")
    expect_error(tip_title("a", kicker = bold), "kicker", class = "hc_error_argument")
    expect_error(tip_title(bold, kicker = "k"), "HTML", class = "hc_error_argument")
    expect_error(tip_title(bold, meta = "m"), "HTML", class = "hc_error_argument")
    expect_identical(tip_title(bold)$type, "html")
  })
})

describe("a blank kicker or meta", {
  it("is refused", {
    expect_error(tip_title("a", kicker = "  "), "kicker", class = "hc_error_argument")
    expect_error(tip_title("a", meta = "\n"), "meta", class = "hc_error_argument")
  })
})

describe("tip_title(icon = )", {
  key <- intersect("title", unlist(engine_contract()$icons$keys))
  star <- htmltools::tags$span("*", class = "star")

  it("keeps the icon off the block fields and turns a tag or HTML into the title key", {
    for (icon in list(star, htmltools::HTML("<svg viewBox=\"0 0 10 10\"></svg>"))) {
      block <- tip_title("a", icon = icon)
      expect_identical(names(block), c("type", "text"))
      expect_identical(blocks_plain(tip_template(block))[[1]], list(type = "title", text = "a"))
      got <- attr(block, "icon")
      expect_named(got$html, key)
      expect_match(got$html[[key]], "<span|<svg")
    }
    expect_null(attr(tip_title("a"), "icon"))
    expect_null(attr(tip_title("a", icon = NULL), "icon"))
  })

  it("turns FALSE into an empty string for the title key only", {
    block <- tip_title("a", icon = FALSE)
    expect_identical(names(block), c("type", "text"))
    expect_identical(blocks_plain(tip_template(block))[[1]], list(type = "title", text = "a"))
    expect_identical(attr(block, "icon")$html, stats::setNames(list(""), key))
  })

  it("keeps an icon tag's dependencies", {
    dep <- htmltools::htmlDependency("title-font", "1.0", src = c(href = "x"), stylesheet = "a.css")
    block <- tip_title("a", icon = htmltools::tags$i(class = "f", dep))
    expect_identical(vapply(attr(block, "icon")$dependencies, function(d) d$name, ""), "title-font")
  })

  it("refuses wrong types, blank markup and HTML titles with an icon", {
    for (bad in list("graph-up", TRUE, NA, 1, list(title = star), c(FALSE, FALSE))) {
      expect_error(tip_title("a", icon = bad), class = "hc_error_argument")
    }
    for (empty in list(htmltools::HTML(""), htmltools::tagList(), htmltools::HTML("   "))) {
      expect_error(tip_title("a", icon = empty), class = "hc_error_argument")
    }
    expect_error(tip_title(htmltools::tags$b("Saved"), icon = star), "HTML", class = "hc_error_argument")
    expect_error(tip_title(htmltools::tags$b("Saved"), icon = FALSE), "HTML", class = "hc_error_argument")
  })

  it("refuses a template where two title blocks set an icon, and allows two without", {
    expect_error(
      tip_template(tip_title("a", icon = star), tip_title("b", icon = star)),
      class = "hc_error_argument"
    )
    expect_error(
      tip_template(head = tip_title("a", icon = star), body = tip_title("b", icon = FALSE)),
      class = "hc_error_argument"
    )
    expect_s3_class(tip_template(tip_title("a"), tip_title("b")), "hc_template")
    one <- tip_template(tip_title("a", icon = star), tip_title("b"))
    expect_identical(template_title_icon(one)$html[[key]], "<span class=\"star\">*</span>")
  })

  it("refuses icon in a plain-list title block because it is not a block field", {
    expect_error(
      tip_template(list(type = "title", text = "a", icon = FALSE)),
      "icon",
      class = "hc_error_block"
    )
  })
})
