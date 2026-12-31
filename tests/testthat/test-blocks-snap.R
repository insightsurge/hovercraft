describe("the block errors", {
  it("say what a bad argument was", {
    expect_snapshot(tip_title(1), error = TRUE)
    expect_snapshot(tip_fields(A = 1), error = TRUE)
  })
  it("say where a bad placeholder is", {
    expect_snapshot(tip_text("{{ x | nope }}"), error = TRUE)
    expect_snapshot(tip_fields(Records = "{{ records"), error = TRUE)
  })
  it("say which statuses a badge takes", {
    expect_snapshot(tip_badge("a", status = "ok"), error = TRUE)
  })
  it("warn about a placeholder in a label", {
    expect_snapshot(tip_fields(`{{ a }}` = "b"))
  })
  it("say what tip_title(icon = ) takes and why two title icons fail", {
    star <- htmltools::tags$span("*")
    expect_snapshot(tip_title("a", icon = "graph-up"), error = TRUE)
    expect_snapshot(tip_title("a", icon = htmltools::HTML("")), error = TRUE)
    expect_snapshot(tip_template(tip_title("a", icon = star), tip_title("b", icon = FALSE)), error = TRUE)
  })
})
