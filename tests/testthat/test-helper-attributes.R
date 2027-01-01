describe("with_attrs()", {
  it("fills in the engine's name for each key", {
    expect_identical(with_attrs("tr[<attr:id>]"), paste0("tr[", engine_attribute("id"), "]"))
    expect_identical(
      with_attrs(c("<attr:open>=1", "<attr:more_template>, <attr:open>")),
      c(
        paste0(engine_attribute("open"), "=1"),
        paste0(engine_attribute("more_template"), ", ", engine_attribute("open"))
      )
    )
  })

  it("fills in the selector of the hint, the pin and any tip on show", {
    css <- engine_names()$css
    expect_identical(
      with_attrs(c("<pin> .x", "<hint>, <tip>")),
      c(
        sprintf(".%s-pin:not([hidden]) .x", css),
        sprintf(".%1$s:not(.%1$s-pin):not([hidden]), .%1$s:not([hidden])", css)
      )
    )
  })

  it("leaves text without a marker as it is", {
    expect_identical(with_attrs("document.body"), "document.body")
  })

  it("stops on a key the contract does not list", {
    expect_error(with_attrs("[<attr:nope>]"), class = "hc_error_argument")
  })
})

describe("attr_args()", {
  it("names each tag attribute by the contract's key", {
    expect_identical(
      attr_args(preset = "sober", pin = ""),
      stats::setNames(list("sober", ""), c(engine_attribute("preset"), engine_attribute("pin")))
    )
  })
})
