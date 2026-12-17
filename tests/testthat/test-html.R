skip_if_not_installed("withr")

# HTML the app author marks (a tag, a tag list or `htmltools::HTML()`) goes to the engine as an `html` block; plain
# strings stay markdown. A dependency of the tags travels with the block and reaches the page.
demo_dep <- function(name = "demo-html") {
  htmltools::htmlDependency(name, "1.0.0", src = c(href = "demo"), stylesheet = "demo.css")
}
dep_names <- function(x) vapply(htmltools::findDependencies(x), function(d) d$name, "")
button <- function() htmltools::tags$button("Run", id = "run")

describe("the blocks given HTML", {
  it("make an html block in the look of the block, and keep plain strings as they are", {
    got <- tip_text(htmltools::tags$b("Saved"))
    expect_identical(got$type, "html")
    expect_identical(got$html, "<b>Saved</b>")
    expect_identical(got$as, "text")
    expect_identical(tip_title(htmltools::HTML("<i>Run</i>"))$as, "title")
    badge <- tip_badge(htmltools::tags$span("Late"), status = "warning")
    expect_identical(badge$as, "badge")
    expect_identical(badge$tone, "warning")
    expect_identical(tip_text("**Saved**")$type, "text")
    expect_identical(tip_text(htmltools::tagList("a ", htmltools::tags$b("b")))$html, "a \n<b>b</b>")
  })

  it("carry the tags' dependencies beside the block, never in its JSON", {
    template <- tip_template(tip_text(htmltools::attachDependencies(htmltools::tags$b("x"), demo_dep())))
    expect_identical(vapply(tip_html_dependencies(list(template)), function(d) d$name, ""), "demo-html")
    expect_no_match(tip_json(tip_blocks_plain(template)), "demo")
    expect_identical(tip_html_dependencies(list(tip_template(tip_text("plain")))), list())
  })

  it("name the fields of the placeholders in the text, not in attributes or scripts", {
    template <- tip_template(tip_text(htmltools::HTML(
      "<b>{{ team }}</b><script>var x = '{{ code }}';</script><style>{{ css }}</style>"
    )))
    expect_identical(tip_template_fields(template), "team")
  })

  it("warn on a placeholder inside an attribute, which is not filled", {
    expect_warning(
      tip_text(htmltools::tags$a(href = "/teams/{{ team }}", "{{ team }}")),
      "attribute",
      class = "hovercraft_warning_html"
    )
  })

  it("do not warn for braces in a comment or a script, and read a quoted > inside an attribute", {
    expect_no_warning(tip_text(htmltools::HTML(
      "<!-- <a href='{{ x }}'> --><script>if (a < b && '{{ x }}' > c) {}</script>"
    )))
    expect_warning(
      got <- tip_text(htmltools::HTML("<a title=\"a > b\" href=\"/{{ team }}\">Link</a>")),
      class = "hovercraft_warning_html"
    )
    expect_identical(tip_template_fields(tip_template(got)), character())
  })

  it("read a bare < as text, not as the start of a tag", {
    expect_no_warning(got <- tip_text(htmltools::HTML("<b>1 < 2 {{ team }}</b>")))
    expect_identical(tip_template_fields(tip_template(got)), "team")
  })

  it("read the entities of a field's name as the engine does", {
    got <- tip_template(tip_text(htmltools::tags$b("{{ R&D }}")))
    expect_identical(tip_template_fields(got), "R&D")
    expect_no_error(tip_on(button(), template = got, record = list(`R&D` = 4)))
  })

  it("warn that what goes in the page head is not put in a tip", {
    expect_warning(
      tip_text(htmltools::tagList(
        htmltools::tags$head(htmltools::tags$style("b { color: red; }")),
        htmltools::tags$b("x")
      )),
      "head",
      class = "hovercraft_warning_html"
    )
  })

  it("take a fixed status only for a badge whose text is HTML", {
    expect_error(
      tip_badge(htmltools::tags$span("Late"), status = "{{ tone }}"),
      "fixed",
      class = "hovercraft_error_argument"
    )
  })

  it("say that a field value of tip_fields() is plain words", {
    expect_error(tip_fields(Owner = htmltools::tags$b("x")), "plain words", class = "hovercraft_error_argument")
  })

  it("check the placeholders in the text", {
    expect_error(tip_text(htmltools::tags$b("{{ team | nope }}")), class = "hovercraft_error_placeholder")
  })

  it("take a plain-list html block, checked the same way", {
    got <- tip_template(list(type = "html", html = "<b>{{ team }}</b>", as = "title"))
    expect_identical(got[[1]]$as, "title")
    expect_identical(tip_template_fields(got), "team")
    expect_error(tip_template(list(type = "html", html = "<b>x</b>", as = "box")), class = "hovercraft_error_argument")
    badge <- tip_template(list(type = "html", html = "<b>x</b>", as = "badge", tone = "info"))
    expect_identical(badge[[1]]$tone, "info")
    expect_error(
      tip_template(list(type = "html", html = "x", as = "badge", tone = "nope")),
      class = "hovercraft_error_status"
    )
    expect_error(
      tip_template(list(type = "html", html = "x", tone = "info")),
      "badge",
      class = "hovercraft_error_argument"
    )
  })
})

describe("tip_on() given HTML", {
  it("makes the words a one-block template and attaches the dependency, with no label made from the HTML", {
    # As for a template: the engine describes the tag with the tip's words, and R writes no aria-label from HTML.
    icon <- htmltools::tags$button(id = "save", htmltools::tags$span(class = "icon"))
    tag <- tip_on(icon, htmltools::attachDependencies(htmltools::tags$b("Saved &mdash; sent"), demo_dep()))
    attrs <- tag$attribs
    expect_null(attrs[[tip_attributes()[["text"]]]])
    expect_match(attrs[[tip_attributes()[["template"]]]], "^inline_")
    expect_null(attrs[["aria-label"]])
    expect_null(tip_on(icon, htmltools::tags$span(htmltools::tags$b("Sa"), "ved"))$attribs[["aria-label"]])
    expect_true("demo-html" %in% dep_names(tag))
  })

  it("gives no label for words with placeholders", {
    icon <- htmltools::tags$button(id = "save", htmltools::tags$span(class = "icon"))
    tag <- tip_on(icon, htmltools::tags$b("{{ team }}"), record = list(team = "Owls"))
    expect_null(tag$attribs[["aria-label"]])
    expect_match(tag$attribs[[tip_attributes()[["record"]]]], "Owls", fixed = TRUE)
  })

  it("keeps a label of the page's own, and labels plain words again after HTML", {
    icon <- htmltools::tags$button(id = "save", htmltools::tags$span(class = "icon"))
    expect_identical(tip_on(tip_on(icon, htmltools::tags$b("Saved")), "Deleted")$attribs[["aria-label"]], "Deleted")
    own <- htmltools::tags$button(id = "own", `aria-label` = "Mine", htmltools::tags$span(class = "icon"))
    expect_identical(tip_on(tip_on(own, htmltools::tags$b("Saved")), "")$attribs[["aria-label"]], "Mine")
  })

  it("counts empty HTML as no words", {
    expect_null(tip_on(button(), htmltools::HTML(""))$attribs[[tip_attributes()[["template"]]]])
    expect_null(tip_on(button(), "Short", more = htmltools::tagList())$attribs[[tip_more_attribute("held-template")]])
    expect_error(tip_more(htmltools::HTML(""), label = "Details"), class = "hovercraft_error_argument")
  })

  it("beats a template given beside it, without warning about that template's output", {
    withr::defer(tip_reset())
    tip_reset()
    invisible(tip_define(live = tip_template(tip_output("x"))))
    expect_no_warning(tag <- tip_on(button(), htmltools::tags$b("Hi"), template = "live"))
    expect_match(tag$attribs[[tip_attributes()[["template"]]]], "^inline_")
  })

  it("refuses placeholders with no record to fill them", {
    expect_error(
      tip_on(button(), htmltools::tags$b("{{ team }}")),
      "No record was given",
      class = "hovercraft_error_field"
    )
  })

  it("takes HTML as the long form, as a template", {
    tag <- tip_on(button(), "Short", more = htmltools::attachDependencies(htmltools::tags$i("Long"), demo_dep()))
    expect_true("demo-html" %in% dep_names(tag))
    expect_true(any(grepl("more-held-template", names(tag$attribs), fixed = TRUE)))
  })
})

describe("tip_more() and tip_spec() given HTML", {
  it("take a tag, a tag list or HTML() text as content", {
    for (x in list(htmltools::tags$b("x"), htmltools::tagList(htmltools::tags$b("x")), htmltools::HTML("<b>x</b>"))) {
      expect_s3_class(tip_more(x), "hovercraft_more")
      expect_s3_class(tip_spec(x), "hovercraft_spec")
      expect_s3_class(tip_spec("y", more = x), "hovercraft_spec")
    }
  })
})

describe("tip_table() given HTML", {
  scores <- data.frame(team = c("Owls", "Foxes"), wins = c(7, 5))
  it("gives no tip for empty HTML", {
    skip_if_not_installed("DT")
    expect_error(
      tip_table(DT::datatable(scores, rownames = FALSE), rows = tip_spec(htmltools::HTML(""))),
      "no tip"
    )
  })

  it("draws rows, cells and headers from HTML, and puts the dependency on the widget", {
    skip_if_not_installed("DT")
    got <- tip_table(
      DT::datatable(scores, rownames = FALSE),
      rows = htmltools::attachDependencies(htmltools::tags$b("{{ team }}"), demo_dep()),
      cells = list(wins = htmltools::HTML("<i>{{ wins }}</i>")),
      headers = list(wins = tip_spec(htmltools::tags$u("Wins")))
    )
    expect_match(as.character(got$x$options$preDrawCallback), "\\\\u003cb>{{ team }}", fixed = TRUE)
    expect_true("demo-html" %in% vapply(got$dependencies, function(d) d$name, ""))
  })
})

describe("tip_define() given HTML", {
  withr::defer(tip_reset())
  tip_reset()
  it("puts the dependency on the page with the template", {
    ui <- tip_define(row = tip_template(tip_text(htmltools::attachDependencies(htmltools::tags$b("x"), demo_dep()))))
    expect_true("demo-html" %in% dep_names(ui))
  })
})

describe("tip_update() given HTML", {
  withr::defer(tip_reset())
  tip_reset()
  fake_session <- function() {
    sent <- list()
    list(
      sendCustomMessage = function(type, message) sent[[length(sent) + 1L]] <<- list(type = type, message = message),
      ns = function(id) id,
      sent = function() sent
    )
  }
  it("sends the words as a template, with the dependency for the page to load", {
    skip_if_not_installed("shiny")
    session <- fake_session()
    tip_update("run", text = htmltools::attachDependencies(htmltools::tags$i("Done"), demo_dep()), session = session)
    message <- session$sent()[[1]]$message
    expect_identical(message$define[[1]]$blocks[[1]]$type, "html")
    expect_identical(vapply(message$deps, function(d) d$name, ""), "demo-html")
    expect_true(tip_attributes()[["text"]] %in% unlist(message$remove))
  })

  it("refuses placeholders with no record to fill them, as tip_on() does", {
    session <- fake_session()
    expect_error(
      tip_update("run", text = htmltools::tags$b("{{ team }}"), session = session),
      "No record was given",
      class = "hovercraft_error_field"
    )
    expect_length(session$sent(), 0L)
    tip_update("run", text = htmltools::tags$b("{{ team }}"), record = list(team = "Owls"), session = session)
    expect_length(session$sent(), 1L)
  })

  it("counts empty HTML as no words, as for \"\"", {
    session <- fake_session()
    tip_update("run", text = htmltools::tagList(), session = session)
    message <- session$sent()[[1]]$message
    expect_identical(message$set[[tip_attributes()[["text"]]]], "")
    expect_length(message$define, 0L)
  })

  it("beats a template given beside it, and never sends the tag itself as the text", {
    for (template in list("old_tpl", NA, tip_template(tip_text("old")))) {
      session <- fake_session()
      tip_update("run", text = htmltools::tags$b("New"), template = template, session = session)
      message <- session$sent()[[1]]$message
      expect_null(message$set[[tip_attributes()[["text"]]]])
      expect_true(tip_attributes()[["text"]] %in% unlist(message$remove))
      expect_identical(message$set[[tip_attributes()[["template"]]]], message$define[[1]]$name)
    }
  })
})

describe("character references in HTML", {
  it("reads named and numeric references as the engine does", {
    expect_identical(tip_html_decode("a &lt; b &amp; c"), "a < b & c")
    expect_identical(tip_html_decode("&#123;&#123; x &#x7D;&#x7d;"), "{{ x }}")
  })

  it("leaves a reference to no character as written", {
    expect_identical(tip_html_decode("&#xD800; &#x110000; &#0; &nosuch;"), "&#xD800; &#x110000; &#0; &nosuch;")
  })
})
