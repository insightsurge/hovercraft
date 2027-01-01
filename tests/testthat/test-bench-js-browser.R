skip_if_no_browser(c("DT", "shinyjs"))
skip_if_no_bench()

# The JavaScript-driven UI practice, one test per way an app's own JavaScript changes the page: the test bench's js
# tab (apps/testbench/R/tab-js.R and www/tab-js.js). Each test hovers the tagged element after the page's script ran,
# reads the tip, and checks the bench's log where the engine's event says more than the page does.
describe("tips on a page whose own JavaScript changes it", {
  bench <- start_bench(environment())
  page <- bench_page(bench, "js")
  exists_js <- function(id) sprintf("document.getElementById('%s') !== null", id)

  it("draws the tip of a tagged element a custom message put in the page", {
    page$click_now("#js_msg_send")
    page$wait_until(exists_js("js-msg-btn"))
    expect_identical(page$hover_in_view("#js-msg-btn"), "Sent by a custom message")
    expect_true(page$log_has("hint", "js_msg_btn_tip", state = "shown"))
  })

  it("keeps a tip working on a button whose click sends Shiny.setInputValue()", {
    page$click_now("#js-set-btn")
    page$click_now("#js-set-btn")
    page$wait_text("#js_set_seen", is = "js_set: value 2")
    expect_true(page$log_has("input", "js_set"))
    expect_identical(page$hover_in_view("#js-set-btn"), "Sends js_set by setInputValue")
  })

  it("draws tips on HTML put in by innerHTML and by jQuery .html() and .append()", {
    page$click_now("#js-html-add")
    page$click_now("#js-jq-add")
    page$wait_until(exists_js("js-html-btn"))
    page$wait_until(exists_js("js-jq-btn"))
    expect_identical(page$hover_in_view("#js-html-btn"), "Inserted by innerHTML")
    expect_identical(page$hover_in_view("#js-jq-btn"), "Inserted by jQuery")
  })

  it("draws the tip of an input bound by Shiny.bindAll(), whose value reaches the server", {
    page$click_now("#js-input-add")
    page$wait_text("#js_bound_seen", is = "js_bound: first")
    expect_identical(page$hover_in_view("#js_bound"), "A bound input's tip")
  })

  it("draws the tip of a button drawn by Shiny.renderContent()", {
    page$click_now("#js-render-add")
    page$wait_until(exists_js("js-render-btn"))
    expect_identical(page$hover_in_view("#js-render-btn"), "Drawn by renderContent")
  })

  it("follows a tagged element the page moves, and draws the tip of the node that replaced it", {
    page$click_now("#js-move")
    page$wait_until("document.getElementById('js-mov-btn')?.parentElement?.id === 'js-box-b'")
    expect_identical(page$hover_in_view("#js-mov-btn"), "The moving button's tip")
    tip_beside <- page$evaluate(sprintf(
      "(() => {
        const tip = document.querySelector('.%s:not([hidden])')?.getBoundingClientRect();
        const item = document.getElementById('js-mov-btn').getBoundingClientRect();
        return !!tip && Math.abs((tip.left + tip.right) / 2 - (item.left + item.right) / 2) < item.width + tip.width;
      })()",
      engine_names()$css
    ))
    expect_true(tip_beside)
    page$click_now("#js-replace")
    page$wait_until(exists_js("js-rep-btn"))
    expect_identical(page$hover_in_view("#js-rep-btn"), "The new node's tip")
  })

  it("draws a tip the page adds on shiny:value, and the page still hears shiny:inputchanged", {
    page$click_now("#js_tick")
    page$wait_text("#js_value_out", is = "Tick 1")
    page$wait_attr("#js_value_out", engine_contract()$attributes$tip, "Tagged on shiny:value: Tick 1")
    expect_identical(page$hover_in_view("#js_value_out"), "Tagged on shiny:value: Tick 1")
    page$wait_until("Number(document.getElementById('js-changed-count')?.textContent) > 0")
  })

  it("draws tips inside Bootstrap's own collapse, dropdown and modal, and beside its tooltip and popover", {
    page$click_now("#js-bs-collapse-open")
    page$wait_until(
      "document.querySelector('#js-bs-collapse.show') !== null &&
        document.querySelector('#js-bs-collapse.collapsing') === null"
    )
    expect_identical(page$hover_in_view("#js-bs-col-btn"), "Inside Bootstrap's collapse")

    page$click_now("#js-bs-drop-open")
    page$wait_for(".dropdown-menu.show #js-bs-drop-item")
    expect_identical(page$hover("#js-bs-drop-item"), "Inside Bootstrap's dropdown")
    page$press("Escape", wait = 0)
    page$wait_closed()

    expect_length(page$hover_in_view("#js-bs-tooltip", opens = FALSE), 0L)
    page$wait_for(".tooltip.show")
    expect_identical(page$hover_in_view("#js-bs-near"), "A tip beside Bootstrap's")

    page$click_now("#js-bs-modal-open")
    page$wait_for("#js-bs-modal.show")
    page$settle()
    expect_identical(page$hover("#js-bs-modal-btn"), "Inside Bootstrap's modal")
    page$click_now("#js-bs-modal [data-bs-dismiss]")
    page$wait_gone("#js-bs-modal.show")
  })

  it("draws the tip a widget's render callback put on a table cell", {
    page$wait_until(exists_js("js-dt-cell"))
    expect_identical(page$hover_in_view("#js-dt-cell"), "Tagged by the render callback")
  })

  it("keeps its own message and event names apart from the app's", {
    page$evaluate("window.scrollTo(0, 0); 0")
    since <- page$mark()
    page$click_now("#js_names_show")
    page$wait_until(
      "document.getElementById('js-names-seen')?.textContent === \"show: the app's own show\""
    )
    expect_true(page$log_has("hint", "js_names_tip", state = "shown", by = "host", since = since))
    expect_true(page$log_has("input", "js_names_tip_hint", since = since))
  })
})
