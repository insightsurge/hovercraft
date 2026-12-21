describe("the theme errors and warnings", {
  it("say a role is misspelt, and what the roles are", {
    expect_snapshot(tip_theme(light = list(bgg = "red")), error = TRUE)
  })
  it("say what a role takes", {
    expect_snapshot(tip_theme(light = list(bg = "notacolour")), error = TRUE)
    expect_snapshot(tip_theme(dark = list(radius = "1;}")), error = TRUE)
    expect_snapshot(tip_theme(dark = list(font = "a; b")), error = TRUE)
  })
  it("say ... must be empty, and what the arguments are", {
    expect_snapshot(tip_theme(bg = "red"), error = TRUE)
  })
  it("say a mode is not one", {
    expect_snapshot(tip_theme(mode = "x"), error = TRUE)
  })
  it("say a mix of roles and CSS variables is not a theme", {
    expect_snapshot(tip_as_theme(list(bg = "red", "--a" = "1")), error = TRUE)
    expect_snapshot(tip_as_theme(3), error = TRUE)
  })
  it("warn about low contrast with the pair and the ratio", {
    expect_snapshot(invisible(tip_theme(light = list(bg = "#ffffff", text = "#dddddd"))))
    expect_snapshot(invisible(tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff", code_bg = "#7a9cc6"))))
  })
  it("print a theme", {
    expect_snapshot(tip_theme(
      light = list(bg = "navy", text = "white", radius = 8),
      dark = list(bg = "#9ec5fe", text = "#0b1f3a")
    ))
    expect_snapshot(tip_theme())
  })
})

describe("the theme's errors and warnings with the helpers", {
  it("say a block takes another helper", {
    expect_snapshot(tip_theme(label = tip_box()), error = TRUE)
    expect_snapshot(tip_theme(text = "#fff"), error = TRUE)
    expect_snapshot(tip_theme(code = tip_box(bleed = TRUE)), error = TRUE)
  })
  it("say one thing is given both ways", {
    expect_snapshot(tip_theme(light = list(bg = "#fff"), base = tip_base(fill = "#000")), error = TRUE)
  })
  it("say + adds two themes", {
    expect_snapshot(tip_theme() + 1, error = TRUE)
  })
  it("warn about low contrast in a block and in a shared colour", {
    expect_snapshot(invisible(tip_theme(base = tip_base(fill = "#ffffff", colour = "#dddddd"))))
    expect_snapshot(invisible(tip_theme(
      heading = tip_box(fill = "#0f766e", colour = "#ffffff"),
      title = tip_font(colour = "#134e4a"),
      base = tip_base(muted = "#dddddd")
    )))
    expect_snapshot(invisible(tip_theme(badge = tip_box(fill = "#dddddd", colour = "#ffffff"), mode = "light")))
    expect_snapshot(invisible(tip_theme(
      light = list(code_bg = "#f1f5f9", text = "#111111"),
      code = tip_box(colour = "#e2e8f0"),
      mode = "light"
    )))
    expect_snapshot(invisible(tip_theme(label = tip_font(colour = "#eeeeee"), mode = "light")))
  })
  it("warn about the quiet words, the code background and the focus ring the engine draws (#433)", {
    expect_snapshot(invisible(tip_theme(light = list(bg = "#ffffff", text = "#6b6b6b"), mode = "light")))
    expect_snapshot(invisible(tip_theme(
      light = list(bg = "#ffffff", text = "#767676"),
      base = tip_base(muted = "#595959"),
      mode = "light"
    )))
    expect_snapshot(invisible(tip_theme(base = tip_base(focus = "#dddddd"), mode = "light")))
    expect_snapshot(invisible(tip_style(
      "modern",
      theme = tip_theme(
        light = list(bg = "#101418", text = "#f2f2f2"),
        base = tip_base(muted = "#cbd5e1", link = "#ffffff", accent = "#ffffff"),
        mode = "light"
      )
    )))
  })
  it("print a theme with the helpers", {
    expect_snapshot(tip_theme(
      light = list(radius = 4),
      base = tip_base(fill = c("#ffffff", dark = "#1e293b"), colour = c("#111111", dark = "#f1f5f9")),
      code = tip_box(fill = c("#f1f5f9", dark = "#0f172a"), font = tip_font(family = "Menlo, monospace"))
    ))
  })
})
