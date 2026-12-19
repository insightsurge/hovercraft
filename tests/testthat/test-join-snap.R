describe("the join's errors and warning", {
  it("say which size a join takes", {
    expect_snapshot(tip_join("arrow", size = 9.5), error = TRUE)
    expect_snapshot(tip_join("curve", size = 6), error = TRUE)
  })
  it("say which anchors there are", {
    expect_snapshot(tip_join(anchor = "middle"), error = TRUE)
  })
  it("say a join of none has no size", {
    expect_snapshot(tip_join("none", size = 3))
  })
  it("print as the call that makes it", {
    expect_snapshot(print(tip_join("leader", size = 2.5, anchor = "auto")))
  })
})
