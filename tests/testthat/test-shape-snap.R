describe("the shape's error", {
  it("says which shapes there are, and the close one", {
    expect_snapshot(tip_style(shape = "pil"), error = TRUE)
    expect_snapshot(tip_shape("block"), error = TRUE)
    expect_snapshot(tip_shape("card", intensity = 0.5), error = TRUE)
    expect_snapshot(tip_shape(intensity = 2), error = TRUE)
  })
})
