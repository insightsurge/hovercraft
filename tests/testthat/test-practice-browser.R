skip_if_no_browser()
skip_if_no_bench()

# Shiny practices in a running bslib/Shiny app: renderUI() re-render, insertUI()/removeUI(), modules (two copies,
# nested, dynamic), hidden containers (tabs, accordion, conditionalPanel, collapsed sidebar), modals and full-screen
# cards, input updates and disabled state, dynamic tabs, bindCache() across two sessions, multi-session isolation,
# and embedding in an iframe. The app is the test bench's practice tab (apps/testbench).
describe("Shiny practices in a running app", {
  bench <- start_bench(environment())
  page <- bench_page(bench, "practice")

  it("closes an open tip on renderUI() re-render and shows the new tip without reload", {
    page$wait_for("#dyn_btn")
    expect_identical(page$hover_in_view("#dyn_btn"), "Render tip 1")
    page$click_now("#rerender")
    # The pointer still rests where Shiny draws the new button, so its tip opens as the old one goes: no moment without a
    # tip is promised.
    page$wait_shown("Render tip 2")
  })

  it("shows a tip on an insertUI() tag and closes it cleanly on removeUI()", {
    page$click_now("#ins_add")
    page$wait_for("#ins_btn")
    expect_identical(page$hover("#ins_btn"), "Inserted tip")
    page$wait_text("#ins_seen", like = "^shown reader")
    page$click_now("#ins_rm")
    page$wait_gone("#ins_btn")
    page$wait_count(sprintf(".%s:not([hidden])", engine_names()$css), 0)
    page$wait_text("#ins_seen", like = "^hidden data")
  })

  it("isolates two module copies, nested modules, and a dynamically inserted module", {
    expect_identical(page$hover("#mod_a-btn"), "Alpha: Alpha")
    expect_identical(page$hover("#mod_b-btn"), "Beta: Beta")
    page$click_now("#mod_a-show")
    page$wait_text(sprintf(".%s:not([hidden])", engine_names()$css), is = "Alpha: Alpha")
    expect_identical(page$hover("#outer-inner-btn"), "Nested: Nested")
    page$click_now("#outer-inner-show")
    page$wait_text(sprintf(".%s:not([hidden])", engine_names()$css), is = "Nested: Nested")
    page$click_now("#add_dyn_mod")
    page$wait_for("#dyn_mod-btn")
    expect_identical(page$hover("#dyn_mod-btn"), "Dynamic: Dynamic")
    page$click_now("#dyn_mod-show")
    page$wait_text(sprintf(".%s:not([hidden])", engine_names()$css), is = "Dynamic: Dynamic")
  })

  it("shows tips inside containers that start hidden (tab, accordion, conditionalPanel, collapsed sidebar)", {
    # Second tab
    page$click_now("#tabs a[data-value=\"Second\"]")
    page$wait_until(
      "document.getElementById('tab2_btn')?.getBoundingClientRect().height > 0"
    )
    expect_identical(page$hover_in_view("#tab2_btn"), "Hidden tab tip")

    # Accordion: wait for Bootstrap's collapse animation to finish (.show and no .collapsing).
    page$click_now("#acc .accordion-button")
    page$wait_until(
      "document.querySelector('#acc .accordion-collapse.show') !== null && document.querySelector('#acc .accordion-collapse.collapsing') === null"
    )
    expect_identical(page$hover_in_view("#acc_btn"), "Accordion tip")

    # conditionalPanel
    page$click_now("#show_cond")
    page$wait_until(
      "document.getElementById('cond_btn')?.getBoundingClientRect().height > 0"
    )
    expect_identical(page$hover_in_view("#cond_btn"), "Conditional tip")

    # Collapsed bslib sidebar
    page$click_now(".bslib-sidebar-layout .collapse-toggle")
    page$wait_until(
      "document.getElementById('sb_btn')?.getBoundingClientRect().width > 0"
    )
    page$settle()
    expect_identical(page$hover_in_view("#sb_btn"), "Sidebar tip")
  })

  it("shows a tip inside showModal() above the modal backdrop", {
    page$click_now("#open_modal")
    page$wait_for("#modal_btn")
    page$settle()
    expect_identical(page$hover("#modal_btn"), "Modal tip")
    tip_above <- page$evaluate(sprintf(
      "(() => {
        const tip = document.querySelector('.%s:not([hidden])');
        const modal = document.querySelector('.modal');
        if (!tip || !modal) return false;
        const tz = Number(getComputedStyle(tip).zIndex) || 0;
        const mz = Number(getComputedStyle(modal).zIndex) || 0;
        return tz >= mz && tip.getBoundingClientRect().height > 0;
      })()",
      engine_names()$css
    ))
    expect_true(tip_above)
    page$click_now(".modal .btn-close, .modal [data-bs-dismiss=\"modal\"]")
    page$wait_gone("#modal_btn")
  })

  it("shows a tip inside a bslib full-screen card", {
    page$click_now("#fs_card .bslib-full-screen-enter")
    page$wait_until("document.getElementById('fs_card')?.dataset.fullScreen === 'true'")
    page$settle()
    expect_identical(page$hover("#fs_btn"), "Card tip")
    tip_above <- page$evaluate(sprintf(
      "(() => {
        const tip = document.querySelector('.%s:not([hidden])');
        const card = document.getElementById('fs_card');
        if (!tip || !card) return false;
        const tz = Number(getComputedStyle(tip).zIndex) || 0;
        const cz = Number(getComputedStyle(card).zIndex) || 0;
        return tz >= cz && tip.getBoundingClientRect().height > 0;
      })()",
      engine_names()$css
    ))
    expect_true(tip_above)
    page$click_now(".bslib-full-screen-exit")
    page$wait_until("document.getElementById('fs_card')?.dataset.fullScreen !== 'true'")
  })

  it("keeps tips working after updateActionButton() and updateTextInput()", {
    page$click_now("#upd_inputs")
    page$wait_text("#upd_btn", "After")
    page$wait_until("document.getElementById('upd_txt')?.value === 'v2'")
    expect_identical(page$hover_in_view("#upd_btn"), "Updated button tip")
    expect_identical(page$hover_in_view("#upd_txt"), "Updated input tip")
  })

  it("handles a disabled button cleanly without console errors", {
    # Native disabled buttons suppress pointer events in browsers, so no tip opens and no error is raised.
    shown_disabled <- page$hover_in_view("#dis_btn", opens = FALSE)
    expect_length(shown_disabled, 0L)
    expect_identical(page$problems(), character())
  })

  it("works with appendTab() and closes an open tip on removeTab()", {
    page$click_now("#add_tab")
    page$wait_until("document.getElementById('dyn_tab_btn')?.getBoundingClientRect().height > 0")
    expect_identical(page$hover_in_view("#dyn_tab_btn"), "Dynamic tab tip")
    page$click_now("#rm_tab")
    page$wait_gone("#dyn_tab_btn")
    page$wait_count(sprintf(".%s:not([hidden])", engine_names()$css), 0)
  })

  it("serves identical bindCache() renderUI() markup across two sessions and isolates server calls", {
    page2 <- local_page(bench_url(bench, "practice"))
    page2$wait_connected()
    page$wait_for("#cached_btn")
    page2$wait_until("document.getElementById('cached_btn') !== null")

    # Compare the server-rendered cached markup (strip client-side engine aria-describedby and .hc-tip-desc).
    server_html <- function(p) {
      p$evaluate(sprintf(
        "(() => {
          const clone = document.getElementById('cached_ui').cloneNode(true);
          clone.querySelectorAll('.%s-desc').forEach((n) => n.remove());
          clone.querySelectorAll('[aria-describedby]').forEach((n) => n.removeAttribute('aria-describedby'));
          return clone.innerHTML;
        })()",
        engine_names()$css
      ))
    }
    expect_identical(server_html(page), server_html(page2))
    expect_identical(page$hover_in_view("#cached_btn"), "Cached tip")
    expect_identical(page2$hover_in_view("#cached_btn"), "Cached tip")

    # Clear tip in page2, trigger tip_show in page1, verify page2 stays closed.
    page2$press("Escape", wait = 0)
    page2$wait_shown()
    page$click_now("#iso_show")
    page$wait_text(sprintf(".%s:not([hidden])", engine_names()$css), is = "Isolated tip")
    page2$hold(0.3) # nothing may open in the other page: no signal for that
    expect_length(page2$shown(), 0L)
    expect_identical(page2$problems(), character())
  })

  it("works when the Shiny app is embedded inside an iframe", {
    outer <- local_page(bench_url(bench, "practice", list(host = 1)))
    outer$wait_until(
      "document.getElementById('f')?.contentWindow?.Shiny?.shinyapp?.isConnected?.() === true"
    )
    outer$wait_until(
      "document.getElementById('f')?.contentDocument?.getElementById('iso_btn') !== null"
    )
    outer$evaluate("document.getElementById('f').contentDocument.getElementById('iso_show').click()")
    outer$wait_until(sprintf(
      "document.getElementById('f')?.contentDocument?.querySelector('.%s:not([hidden])')?.textContent === 'Isolated tip'",
      engine_names()$css
    ))
    expect_identical(outer$problems(), character())
  })
})
