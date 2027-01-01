skip_if_no_browser(bench_packages)
skip_if_no_bench()

# The bench's performance and cleanup scenarios that had no test (#158): a fast sweep across thirty items (HC-072), a
# page with a thousand tagged cells (HC-073), and every tab loading with nothing on the console (HC-077, which every
# test-bench-*-browser.R scenario also ends with, through expect_bench_clean()).
describe("the bench's scale scenarios", {
  bench <- start_bench(environment())
  css <- engine_names()$css
  none_open <- bench_none_open()

  it("shows exactly one hint at rest after a fast sweep across thirty items, and none once off them (HC-072)", {
    page <- bench_page(bench, "scale")
    bench_scroll_to(page, "#spot-HC-072")
    centres <- jsonlite::fromJSON(page$evaluate(
      "JSON.stringify([...Array(30).keys()].map((i) => {
        const r = document.getElementById('scale-thrash-' + String(i + 1).padStart(2, '0')).getBoundingClientRect();
        return [r.left + r.width / 2, r.top + r.height / 2]; }))"
    ))
    # Counts the hovercraft tip engine's timers still to run: each setTimeout() called from the engine's own file, until
    # it runs or is cleared.
    page$evaluate(
      "(() => {
      window.engineTimers = new Set();
      window.engineTimersStarted = 0;
      const set = window.setTimeout;
      const clear = window.clearTimeout;
      window.setTimeout = function (run, ms, ...rest) {
        if (!/\\/tip\\.js/.test(new Error().stack ?? '')) return set.call(window, run, ms, ...rest);
        const id = set.call(window, (...args) => {
          window.engineTimers.delete(id);
          if (typeof run === 'function') run(...args);
        }, ms, ...rest);
        window.engineTimers.add(id);
        window.engineTimersStarted += 1;
        return id;
      };
      window.clearTimeout = function (id) { window.engineTimers.delete(id); return clear.call(window, id); };
      })(); 0"
    )
    # Ten sweeps, there and back, with no pause between moves: as fast as the browser takes them.
    for (sweep in 1:10) {
      for (i in if (sweep %% 2L == 1L) 1:30 else 30:1) {
        page$session$Input$dispatchMouseEvent(type = "mouseMoved", x = centres[i, 1], y = centres[i, 2])
      }
    }
    page$mouse(centres[7, 1], centres[7, 2])
    expect_true(bench_wait_tips(page, "Item 07"))
    page$hold(0.6) # the engine's open delay: no other hint may follow the one at rest
    expect_identical(bench_tips(page)$text, "Item 07")
    expect_lte(bench_tip_nodes(page), 1L)
    page$mouse(5, 5)
    expect_true(page$wait_until(none_open))
    expect_lte(bench_tip_nodes(page), 1L)
    # No timer left running: the engine started timers during the sweep, and each has run or been cleared.
    expect_gt(page$evaluate("window.engineTimersStarted"), 0)
    expect_true(page$wait_until("window.engineTimers.size === 0"))
    expect_bench_clean(page)
  })
})
