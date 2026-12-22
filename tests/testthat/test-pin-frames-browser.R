skip_if_no_browser()

# Tab in a pinned tip reaches what the page's own Tab order reaches (#308): a frame holding another page, the controls of
# a video, and a button inside a shadow root, in page order, and Shift+Tab comes back.
describe("Tab in a pinned tip", {
  body <- htmltools::HTML(paste0(
    "<button id=\"b1\">One</button>",
    "<iframe id=\"fr\" title=\"A frame\" style=\"width: 12rem; height: 3rem\" ",
    "srcdoc=\"&lt;button id='inner'&gt;In the frame&lt;/button&gt;\"></iframe>",
    "<video id=\"vid\" controls style=\"width: 12rem\"></video>",
    "<div id=\"host\"></div>",
    "<button id=\"b2\">Two</button>"
  ))
  path <- page_file(
    use_hovercraft(),
    place(
      tip_on(
        htmltools::tags$div("Item", id = "item", tabindex = "0", style = "width: 12rem"),
        template = tip_template(body = tip_text(body)),
        record = list(x = 1),
        pin = TRUE
      ),
      "top: 40px; left: 40px;"
    )
  )
  page <- local_page(path, environment())
  css <- engine_names()$css
  pin <- sprintf(".%s-pin:not([hidden])", css)
  # The focused element's name: its id, or its tag for a media element, and the page inside a frame.
  # The focused element's name: its id, its tag for a media element, and "frame" with the id inside for a frame.
  name_js <- paste0(
    "(() => { let e = document.activeElement; while (e?.shadowRoot?.activeElement) e = e.shadowRoot.activeElement;",
    " if (e.tagName === 'IFRAME') return 'frame:' + (e.contentDocument?.activeElement?.id || '');",
    " return e.id || e.tagName.toLowerCase(); })()"
  )
  # One Tab (or Shift+Tab), and the name of what has the focus when it changed.
  tab_once <- function(shift = FALSE) {
    page$evaluate(sprintf("window.hcName = %s; 0", name_js))
    page$press("Tab", shift = shift, until = sprintf("%s !== window.hcName", name_js))
    page$evaluate(name_js)
  }
  # Tabs until `last` is reached, at most 10 times; the names it passed, a frame counted once.
  walk <- function(last, shift = FALSE) {
    seen <- character()
    for (i in 1:10) {
      now <- tab_once(shift)
      seen <- c(seen, if (startsWith(now, "frame:")) "frame" else now)
      if (identical(now, last)) break
    }
    seen[c(TRUE, seen[-1] != seen[-length(seen)])]
  }

  it("reaches a frame, a video's controls and a shadow root's button, in order, and comes back", {
    expect_true(page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global)))
    page$pin_key("#item")
    expect_true(page$wait_pinned())
    expect_true(page$wait_until(sprintf("document.querySelector('%s #b2') !== null", pin)))
    page$evaluate(sprintf(
      "document.querySelector('%s #host').attachShadow({ mode: 'open' }).innerHTML = '<button id=\"sb\">In a shadow root</button>'; 0",
      pin
    ))
    page$evaluate(sprintf("document.querySelector('%s .%s-close').focus(); 0", pin, css))
    expect_true(page$wait_until(sprintf("document.activeElement?.classList.contains('%s-close')", css)))
    forth <- walk("b2")
    expect_identical(forth, c("b1", "frame", "vid", "sb", "b2"), label = paste("Tab reached", toString(forth)))
    back <- walk("b1", shift = TRUE)
    expect_identical(back, c("sb", "vid", "frame", "b1"), label = paste("Shift+Tab reached", toString(back)))
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})
