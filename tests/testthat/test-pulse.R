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
  css <- paste(readLines(system.file("pulse", "pulse.css", package = "hovercraft")), collapse = "\n")
  it("glows in the accent colour, holds still under reduced motion and has a forced-colours outline", {
    expect_match(css, "@keyframes", fixed = TRUE)
    expect_match(css, "--hovercraft-tip-accent", fixed = TRUE)
    expect_match(css, "prefers-reduced-motion: reduce", fixed = TRUE)
    expect_match(css, "forced-colors: active", fixed = TRUE)
    expect_match(css, "Highlight", fixed = TRUE)
  })
})
