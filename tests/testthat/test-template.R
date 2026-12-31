skip_if_not_installed("withr")

describe("tip_template()", {
  it("keeps the blocks in order and accepts plain lists, checked the same way", {
    got <- tip_template(
      tip_title("{{ label }}"),
      list(type = "text", text = "x"),
      list(type = "badge", text = "b", tone = "success")
    )
    expect_s3_class(got, "hc_template")
    expect_identical(vapply(got, function(block) block$type, ""), c("title", "text", "badge"))
    expect_s3_class(got[[2]], "hc_block")
  })

  it("reads a plain badge's engine word `tone` as the status, so the same four words apply", {
    got <- tip_template(list(type = "badge", text = "b", tone = "danger"))
    expect_identical(unclass(got[[1]])$tone, "danger")
    expect_error(tip_template(list(type = "badge", text = "b", tone = "ok")), class = "hc_error_status")
  })

  it("rebuilds a fields block and a code block from plain lists", {
    got <- tip_template(
      list(type = "fields", fields = list(list(label = "A", value = "{{ a }}"))),
      list(type = "code", field = "sql", language = "sql")
    )
    expect_identical(unclass(got[[1]])$fields[[1]]$value, "{{ a }}")
    expect_identical(unclass(got[[2]])$language, "sql")
  })

  it("needs a block", {
    expect_error(tip_template(), class = "hc_error_template")
  })

  it("refuses what is not a block", {
    expect_error(tip_template("text"), class = "hc_error_block")
    expect_error(tip_template(list(text = "no type")), class = "hc_error_block")
    expect_error(tip_template(list(type = c("a", "b"))), class = "hc_error_block")
    expect_error(tip_template(list(type = "blink")), class = "hc_error_block")
    expect_error(tip_template(list(type = "text", text = "x", colour = "red")), class = "hc_error_block")
  })

  it("refuses a block type of a later version", {
    expect_error(tip_template(list(type = "rows")), class = "hc_error_later")
    expect_error(tip_template(list(type = "visual")), class = "hc_error_later")
  })

  it("refuses a block type the engine has and this package has no constructor for yet", {
    expect_error(
      tip_template(list(type = "group", id = "g")),
      "comes with a later version",
      class = "hc_error_later"
    )
    expect_error(
      tip_template(list(type = "host", id = "h")),
      "comes with a later version",
      class = "hc_error_later"
    )
  })

  it("refuses a field the engine takes and the constructor does not yet", {
    expect_error(
      tip_template(list(type = "text", text = "x", parent = "g")),
      "later version",
      class = "hc_error_later"
    )
    expect_error(
      tip_template(list(type = "fields", fields = list(list(label = "a", value = "b")), parent = "g")),
      "later version",
      class = "hc_error_later"
    )
  })

  it("checks the plain list through its constructor", {
    expect_error(tip_template(list(type = "text", text = "{{ a")), class = "hc_error_placeholder")
  })

  it("prints the block types", {
    expect_output(print(tip_template(tip_title("a"), tip_text("b"))), "<tip template: title, text>", fixed = TRUE)
  })
})

describe("template_fields()", {
  it("lists the fields the placeholders and the code block name, once each", {
    template <- tip_template(
      tip_title("{{ label }}"),
      tip_text("{{ a | number:1 }} and {{ label }}"),
      tip_badge("{{ status }}"),
      tip_fields(Records = "{{ records }}"),
      tip_code("sql")
    )
    expect_identical(template_fields(template), c("label", "a", "status", "records", "sql"))
  })

  it("reads every placeholder the engine lists, including a title's kicker and meta", {
    rules <- engine_rules()
    local_mocked_bindings(engine_rules = function() rules)
    template <- tip_template(tip_title("{{ label }}"))
    # A block carrying the title's optional fields, as a later version will make them.
    template[[1]]$kicker <- "{{ kind }}"
    template[[1]]$meta <- "{{ when | number:0 }}"
    expect_identical(template_fields(template), c("label", "kind", "when"))
  })
})

describe("tip_define() given what is no template", {
  it("says so in plain words, with a class of its own", {
    for (given in list(NULL, "Hi", 1, NA, print)) {
      expect_error(tip_define(a = given), "is not a template", class = "hc_error_template")
    }
  })
})

describe("tip_define()", {
  withr::defer(reset_templates())

  it("returns a data block that defines each template, which the runtime script reads, with the dependency", {
    reset_templates()
    got <- tip_define(diff = tip_template(tip_title("{{ label }}")), plain = list(list(type = "text", text = "x")))
    html <- as.character(got)
    expect_match(html, "{\"op\":\"define\",\"name\":\"diff\",\"blocks\":[", fixed = TRUE)
    expect_match(html, "{\"op\":\"define\",\"name\":\"plain\",\"blocks\":[", fixed = TRUE)
    # A JSON block, not a script: a browser does not run it, and a policy that allows no inline script does not block it.
    expect_match(html, "^<script type=\"application/json\" data-hc-ops=\"\">", perl = TRUE)
    expect_no_match(html, "Hovercraft.define", fixed = TRUE)
    expect_identical(htmltools::findDependencies(got)[[1]]$name, "hovercraft")
    expect_identical(htmltools::findDependencies(got)[[2]]$name, "hc-runtime")
  })

  it("remembers the templates, with their fields", {
    reset_templates()
    tip_define(diff = tip_template(tip_title("{{ label }}"), tip_text("{{ n }}")))
    expect_identical(known_templates()$diff$fields, c("label", "n"))
  })

  it("accepts one bare block as a template", {
    reset_templates()
    expect_match(as.character(tip_define(one = list(type = "text", text = "x"))), "\"name\":\"one\"", fixed = TRUE)
  })

  it("keeps a value from closing the script", {
    got <- as.character(tip_define(a = tip_template(tip_text("</script> is text"))))
    expect_false(grepl("</script> is", got, fixed = TRUE))
  })

  it("needs names that follow the engine's rule", {
    expect_error(tip_define(tip_template(tip_text("a"))), "names")
    expect_error(tip_define(), "\\.\\.\\.")
    expect_error(tip_define(`My Template` = tip_template(tip_text("a"))), class = "hc_error_name")
    expect_error(tip_define(`1st` = tip_template(tip_text("a"))), class = "hc_error_name")
    expect_error(tip_define(`function` = tip_template(tip_text("a"))), class = "hc_error_name")
  })

  it("checks a list of blocks the same way as tip_template()", {
    expect_error(tip_define(a = list("not a block")), class = "hc_error_block")
  })

  it("accepts Shiny ns() module-namespaced template names so two module copies do not overwrite each other", {
    skip_if_not_installed("shiny")
    reset_templates()
    ns_a <- shiny::NS("mod_a")
    ns_b <- shiny::NS("mod_b")
    ns_nested <- shiny::NS("outer")("inner")
    expect_no_warning(
      a <- tip_define(!!ns_a("card") := tip_template(tip_title("Alpha"), tip_text("{{ a }}")))
    )
    expect_no_warning(
      b <- tip_define(!!ns_b("card") := tip_template(tip_title("Beta"), tip_text("{{ b }}")))
    )
    expect_no_warning(
      tip_define(!!paste0(ns_nested, "-card") := tip_template(tip_text("Nested")))
    )
    expect_match(as.character(a), "\"name\":\"mod_a-card\"", fixed = TRUE)
    expect_match(as.character(b), "\"name\":\"mod_b-card\"", fixed = TRUE)
    expect_identical(known_templates()[["mod_a-card"]]$fields, "a")
    expect_identical(known_templates()[["mod_b-card"]]$fields, "b")
    expect_error(tip_define(`-card` = tip_template(tip_text("a"))), class = "hc_error_name")
    expect_error(tip_define(`mod-` = tip_template(tip_text("a"))), class = "hc_error_name")
    expect_error(tip_define(`mod--card` = tip_template(tip_text("a"))), class = "hc_error_name")
    expect_error(tip_define(`mod-1st` = tip_template(tip_text("a"))), class = "hc_error_name")
    expect_error(tip_define(`mod-function` = tip_template(tip_text("a"))), class = "hc_error_name")
    expect_error(tip_define(`bad name-card` = tip_template(tip_text("a"))), class = "hc_error_name")
  })
})

describe("tip_template() with head, body and foot slots", {
  withr::defer(reset_templates())
  reset_templates()

  it("orders head, body and foot blocks and records their fields including dynamic badge status", {
    tpl <- tip_template(
      head = list(tip_title("{{ label }}"), tip_badge("{{ status }}", status = "{{ tone }}")),
      body = tip_fields(Count = "{{ n | number:0 }}"),
      foot = tip_text("Source: {{ source }}")
    )
    expect_s3_class(tpl, "hc_template")
    expect_identical(vapply(tpl, function(b) b$type, ""), c("title", "badge", "fields", "text"))
    expect_identical(template_fields(tpl), c("label", "status", "tone", "n", "source"))
    expect_output(print(tpl), "<tip template: head(title, badge), body(fields), foot(text)>", fixed = TRUE)
  })

  it("serializes foot into a footer group with a divider, and routes dynamic badge status to badge_data", {
    tpl <- tip_template(
      head = tip_title("{{ label }}"),
      body = tip_badge("{{ status }}", status = "{{ tone }}"),
      foot = tip_text("Footnote")
    )
    plain <- blocks_plain(tpl)
    types <- vapply(plain, function(b) b$type, "")
    expect_identical(types, c("title", "badge_data", "slot_divider", "group", "text"))
    expect_identical(plain[[5]]$parent, "hc_foot")

    foot_only <- tip_template(foot = tip_text("Only foot"))
    expect_identical(vapply(blocks_plain(foot_only), function(b) b$type, ""), c("group", "text"))
  })

  it("allows positional body blocks alongside head or foot, and rejects ambiguous or unknown slots", {
    mixed <- tip_template(tip_text("Body"), head = tip_title("Head"), foot = tip_text("Foot"))
    expect_identical(vapply(mixed, function(b) b$type, ""), c("title", "text", "text"))

    expect_error(
      tip_template(tip_text("A"), body = tip_text("B")),
      class = "hc_error_template"
    )
    expect_error(
      tip_template(header = tip_title("A")),
      "head",
      class = "hc_error_template"
    )
    expect_error(tip_template(head = list()), class = "hc_error_template")
    expect_error(tip_template(head = "not a block"), class = "hc_error_block")
  })
})

describe("tip_template() with HTML in place of a block", {
  reset_templates()
  withr::defer(reset_templates())

  it("takes HTML() text, a tag and a tag list in a slot as tip_text() of it", {
    html <- htmltools::HTML("<b>{{ a }}</b>")
    tag <- htmltools::tags$div("{{ b }}", htmltools::tags$em("c"))
    tag_list <- htmltools::tagList("d ", htmltools::tags$i("{{ e }}"))
    expect_identical(
      tip_template(head = html, body = tag, foot = tag_list),
      tip_template(head = tip_text(html), body = tip_text(tag), foot = tip_text(tag_list))
    )
  })

  it("takes Shiny layout such as fluidRow() in a slot as tip_text() of it", {
    skip_if_not_installed("shiny")
    row <- shiny::fluidRow(shiny::column(6, "{{ a }}"), shiny::column(6, "{{ b }}"))
    expect_identical(tip_template(body = row), tip_template(body = tip_text(row)))
  })

  it("takes a slot's list that mixes blocks and HTML, in order", {
    html <- htmltools::HTML("<b>{{ a }}</b>")
    tag <- htmltools::tags$small("{{ b }}")
    expect_identical(
      tip_template(head = list(tip_title("t"), tag), body = list(html, tip_text("c"))),
      tip_template(head = list(tip_title("t"), tip_text(tag)), body = list(tip_text(html), tip_text("c")))
    )
  })

  it("takes HTML in ..., alone or beside head", {
    html <- htmltools::HTML("<b>{{ a }}</b>")
    tag <- htmltools::tags$p("{{ b }}")
    expect_identical(
      tip_template(tip_title("t"), html, tag),
      tip_template(tip_title("t"), tip_text(html), tip_text(tag))
    )
    expect_identical(tip_template(tag, head = tip_title("t")), tip_template(tip_text(tag), head = tip_title("t")))
  })

  it("names the slot or block of HTML whose placeholder is malformed", {
    expect_error(
      tip_template(body = htmltools::HTML("<b>{{ a</b>")),
      "The HTML of slot `body` has a placeholder",
      fixed = TRUE,
      class = "hc_error_placeholder"
    )
    expect_error(
      tip_template(tip_title("t"), htmltools::tags$b("{{ a | blink }}")),
      "The HTML of block 2 has a placeholder",
      fixed = TRUE,
      class = "hc_error_placeholder"
    )
  })

  it("fills placeholders between the tags only, as tip_text() does", {
    expect_warning(
      tip_template(body = htmltools::tags$a(href = "/t/{{ team }}", "x")),
      "attribute",
      class = "hc_warning_html"
    )
    script <- htmltools::HTML("<b>{{ team }}</b><script>var x = '{{ hidden }}';</script>")
    expect_identical(template_fields(tip_template(body = script)), "team")
  })

  it("leaves out empty HTML as no words", {
    for (empty in list(htmltools::HTML(""), htmltools::HTML("   "), htmltools::tagList())) {
      expect_identical(tip_template(tip_title("t"), empty), tip_template(tip_title("t")))
      expect_identical(tip_template(body = list(empty, tip_text("a"))), tip_template(body = tip_text("a")))
      expect_identical(tip_template(head = tip_title("t"), foot = empty), tip_template(head = tip_title("t")))
      expect_error(tip_template(body = empty), "at least one block", class = "hc_error_template")
    }
  })

  it("numbers the items after a left-out empty HTML as given", {
    expect_error(tip_template(htmltools::HTML(""), "x"), "Block 2 is not", class = "hc_error_block")
    expect_error(
      tip_template(body = list(htmltools::HTML(""), "x")),
      "Slot `body`, block 2 is not",
      class = "hc_error_block"
    )
  })

  it("does not count empty HTML as blocks given in both ... and body", {
    expect_identical(tip_template(htmltools::HTML(""), body = tip_text("a")), tip_template(body = tip_text("a")))
    expect_identical(tip_template(tip_text("a"), body = htmltools::HTML("")), tip_template(body = tip_text("a")))
  })

  it("does not count a list of only empty HTML as blocks given in both ... and body", {
    expect_identical(
      tip_template(tip_title("t"), body = list(htmltools::HTML(""), htmltools::tagList())),
      tip_template(body = tip_title("t"))
    )
  })

  it("keeps HTML with no words but a dependency, as tip_text() does", {
    dep <- htmltools::htmlDependency("made-up", "1.0", src = c(href = "made-up"), stylesheet = "a.css")
    html <- htmltools::attachDependencies(htmltools::tagList(), dep)
    expect_identical(tip_template(tip_title("t"), html), tip_template(tip_title("t"), tip_text(html)))
  })

  it("keeps HTML with no words but head content, so it warns as tip_text() does", {
    expect_warning(
      tip_template(tip_title("t"), htmltools::tags$head(htmltools::tags$style("a{}"))),
      "page head",
      class = "hc_warning_html"
    )
  })

  it("still refuses what is neither a block nor HTML, with the same class", {
    expect_error(tip_template(body = 1), "a block, HTML or a list", class = "hc_error_block")
    expect_error(tip_template(body = list(htmltools::tags$b("a"), "x")), class = "hc_error_block")
    expect_error(tip_template(htmltools::tags$b("a"), 1), "Block 2 is not a block", class = "hc_error_block")
  })

  it("is defined by name from bare HTML, as a template of one block", {
    html <- htmltools::tagList(htmltools::tags$b("{{ team }}"), htmltools::tags$i("x"))
    tip_define(bare = html, long = tip_template(tip_text(html)))
    expect_identical(known_templates()$bare$body, known_templates()$long$body)
  })

  it("is defined by name with the fields of its HTML", {
    tip_define(slot_html = list(tip_title("{{ label }}"), htmltools::HTML("<i>{{ team }}</i>")))
    expect_identical(known_templates()$slot_html$fields, c("label", "team"))
  })

  it("keeps a template's title icon in the registry, strips it from JSON, and warns when it changes", {
    withr::defer(reset_templates())
    key <- intersect("title", unlist(engine_contract()$icons$keys))
    star <- htmltools::tags$span("*", class = "star")
    tip_define(with_icon = tip_template(tip_title("{{ label }}", icon = star)))
    expect_identical(known_templates()$with_icon$title_icon$html[[key]], "<span class=\"star\">*</span>")
    expect_no_match(known_templates()$with_icon$body, "icon", fixed = TRUE)
    expect_warning(
      tip_define(with_icon = tip_template(tip_title("{{ label }}", icon = FALSE))),
      class = "hc_warning_template"
    )
    expect_identical(known_templates()$with_icon$title_icon$html[[key]], "")
  })
})
