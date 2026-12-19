describe("the shape's error", {
  it("says which shapes there are, and the close one", {
    expect_snapshot(tip_style(shape = "pil"), error = TRUE)
  })
})
