skip_if_no_browser(bench_packages)
skip_if_no_bench()

# A DT table draws its rows, cells and header cells while it is built, before the widget's render hook runs. The
# templates its tips use must already be defined by then, or the engine warns on the console that a template "is not
# defined" for every tip, although the tips work afterwards.
describe("tip_table() on a DT table in Shiny", {
  bench <- start_bench(environment())
  # The page's console warnings from its first script on: `local_page()` records them from the load.
  warnings_of <- function(tab) {
    page <- local_page(bench_url(bench, only = tab), environment(), warnings = TRUE)
    expect_true(page$wait_connected())
    expect_true(page$wait_until(with_attrs("document.querySelector('table.dataTable tbody tr[<attr:id>]') !== null")))
    page$settle()
    expect_identical(page$problems(), character())
    page$warnings()
  }

  for (tab in c("tables", "layering")) {
    it(paste("defines every template before the table uses it:", tab, "tab"), {
      expect_identical(grep("is not defined", warnings_of(tab), value = TRUE), character())
    })
  }
})
