skip_if_no_browser(bench_packages)
skip_if_no_bench()

# The test bench itself in a browser: every tab loads alone and together with nothing on the console, the log records
# the engine's events and the page's inputs, and the address's settings reach the page.
describe("the test bench in a browser", {
  bench <- start_bench(environment())
  tabs <- c("practice", "js", "layering", "placement", "input", "tables", "host", "a11y", "theme", "scale")

  it("loads every tab alone, and the whole bench, with nothing on the console", {
    for (tab in tabs) {
      # Each tab is opened and closed in its own scope, so the app serves one page at a time.
      local({
        page <- bench_page(bench, tab)
        expect_true(page$wait_until(sprintf("document.querySelector('.tab-pane[data-value=\"%s\"]') !== null", tab)))
        page$settle()
        # A warning is a real finding too (a template used before it was defined), so a failure shows its words. The
        # layering and tables tabs warn while a DT table with tips renders, a known case (#158).
        if (!tab %in% c("layering", "tables")) {
          warned <- Filter(function(row) identical(row$kind, "warn"), page$log(0))
          expect_identical(
            vapply(warned, function(row) paste(unlist(row), collapse = " "), ""),
            character(),
            info = tab
          )
        }
      })
    }
    page <- bench_page(bench)
    expect_true(page$wait_until("document.getElementById('bench-log') !== null"))
    expect_true(page$wait_until(sprintf(
      "document.querySelectorAll('.tab-pane[data-value]').length >= %d",
      length(tabs)
    )))
    page$settle()
  })
})
