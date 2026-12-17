tag_of <- function(...) tip_on(htmltools::tags$button("Run"), "Words", ...)
dep_names <- function(x) vapply(htmltools::findDependencies(x), function(d) d$name, "")

describe("tip_on(pulse =)", {
  it("is off unless asked for, and then marks the tag and brings the layer", {
    off <- tag_of()
    expect_no_match(as.character(off), tip_pulse_attribute(), fixed = TRUE)
    expect_false("hovercraft-pulse" %in% dep_names(off))
    on <- tag_of(pulse = TRUE)
    expect_match(as.character(on), paste0(tip_pulse_attribute(), "=\"true\""), fixed = TRUE)
    expect_true("hovercraft-pulse" %in% dep_names(on))
    expect_no_match(as.character(tag_of(pulse = FALSE)), tip_pulse_attribute(), fixed = TRUE)
  })

  it("takes one TRUE or FALSE, with a classed error that says so", {
    expect_error(tag_of(pulse = "yes"), class = "hovercraft_error_argument")
    expect_error(tag_of(pulse = c(TRUE, FALSE)), class = "hovercraft_error_argument")
  })

  it("is replaced, not kept, when a tag gets a second tip", {
    again <- tip_on(tag_of(pulse = TRUE), "New words")
    expect_no_match(as.character(again), tip_pulse_attribute(), fixed = TRUE)
  })
})

describe("tip_spec(pulse =) on a table", {
  skip_if_not_installed("DT")
  it("marks that target's tips, and only those", {
    table <- tip_table(
      DT::datatable(data.frame(a = 1:2, b = 3:4)),
      cells = list(a = tip_spec("{{ a }}", pulse = TRUE), b = tip_spec("{{ b }}")),
      id = "t"
    )
    expect_true("hovercraft-pulse" %in% dep_names(table))
    expect_error(tip_spec("x", pulse = "yes"), class = "hovercraft_error_argument")
    spec <- tip_spec("x", pulse = TRUE)
    expect_true(spec$pulse)
  })
})

describe("the pulse layer's files", {
  read <- function(file) paste(readLines(system.file("pulse", file, package = "hovercraft")), collapse = "\n")
  css <- read("pulse.css")
  it("glows in the accent colour, holds still under reduced motion and has a forced-colours outline", {
    expect_match(css, "@keyframes hovercraft-pulse-glow", fixed = TRUE)
    expect_match(css, "var(--hovercraft-tip-accent", fixed = TRUE)
    expect_match(css, "prefers-reduced-motion: reduce", fixed = TRUE)
    expect_match(css, "forced-colors: active", fixed = TRUE)
    expect_match(css, "outline: 2px solid Highlight", fixed = TRUE)
  })

  it("has the accent of each preset that has one, as the generator writes it", {
    squash <- function(x) gsub("[[:space:]]+", "", gsub(";}", "}", x, fixed = TRUE))
    expect_identical(squash(read("presets.css")), squash(tip_pulse_css()))
    expect_match(tip_pulse_css(), "--hc-pulse-light: #6d28d9", fixed = TRUE)
  })

  it("puts the pulse on the cells it is asked for, and only those", {
    skip_if_not_installed("DT")
    table <- tip_table(
      DT::datatable(data.frame(a = 1:2, b = 3:4)),
      cells = list(a = tip_spec("{{ a }}", pulse = TRUE), b = tip_spec("{{ b }}")),
      id = "t"
    )
    json <- paste(deparse(table$x$options), collapse = " ")
    expect_equal(lengths(regmatches(json, gregexpr(tip_pulse_attribute(), json, fixed = TRUE))), 1L)
  })
})
