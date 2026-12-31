skip_if_no_browser()

# The look of a style in a real browser: the page's preset and theme together (a page theme once sat on :root, where the
# engine took it for inherited and a page preset overwrote it), a tag's own style against the page's, and the class.
rgb_of <- function(hex) paste0("rgb(", paste(grDevices::col2rgb(hex), collapse = ", "), ")")
preset_light <- function(name) jsonlite::read_json(engine_path("presets", paste0(name, ".json")))$light$bg

style_page <- function(dir, style, ...) {
  page <- bslib::page_fluid(
    use_hovercraft(style = style),
    htmltools::tags$button(id = "plain", "Plain") |> tip_on("Plain tip"),
    ...
  )
  path <- file.path(dir, "page.html")
  htmltools::save_html(page, path)
  path
}

tag <- function(id, style) tip_on(htmltools::tags$button(id = id, id), paste("Tip", id), style = style)

# What the tip on show looks like: fill, words, corner, and its classes.
look <- function(page) {
  jsonlite::fromJSON(page$evaluate(sprintf(
    paste0(
      "(() => { const t = document.querySelector('.%s:not([hidden])'); const s = getComputedStyle(t);",
      " return JSON.stringify({ bg: s.backgroundColor, ink: s.color, radius: s.borderTopLeftRadius,",
      " classes: [...t.classList] }); })()"
    ),
    engine_names()$css
  )))
}
# A page opened while another is in front waits behind it, and Chrome slows a tab that is behind (on a macOS runner an
# evaluate there got no answer for 30 s): the page comes to the front first.
wait_for_engine <- function(page) {
  page$front()
  page$wait_until(sprintf("typeof %s === 'object'", engine_names()$global))
}

describe("a page with a preset and a theme", {
  dir <- withr::local_tempdir()
  navy <- tip_theme(
    light = list(bg = "#1b3a6b", text = "#ffffff"),
    dark = list(bg = "#9ec5fe", text = "#0b1f3a")
  )
  maroon <- tip_theme(light = list(bg = "#7a1f1f", text = "#ffffff"))
  path <- style_page(
    dir,
    tip_style("sober", theme = navy, class = "page-wide"),
    tag("dense", "dense"),
    tag("none", "none"),
    tag("maroon", maroon),
    tag("own", tip_style(class = "own")),
    tag("cleared", tip_style(class = ""))
  )
  page <- local_page(path, environment())

  it("writes the page preset and class on the page as the engine's attributes", {
    expect_true(wait_for_engine(page))
    read <- function(name) page$evaluate(sprintf("document.documentElement.getAttribute('%s')", name))
    expect_identical(read(engine_attribute("preset")), "sober")
    expect_identical(read(engine_attribute("class")), "page-wide")
  })

  it("shows the theme's colours with the preset's corner: the theme beats the preset it sits with", {
    expect_identical(page$hover("#plain"), "Plain tip")
    got <- look(page)
    expect_identical(got$bg, "rgb(27, 58, 107)")
    expect_identical(got$ink, "rgb(255, 255, 255)")
    expect_identical(got$radius, "2px")
    expect_true("page-wide" %in% got$classes)
  })

  it("shows the theme's dark colours in dark mode, still under the preset", {
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark')")
    page$hover("#plain")
    got <- look(page)
    expect_identical(got$bg, "rgb(158, 197, 254)")
    expect_identical(got$radius, "2px")
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'light')")
  })

  it("lets a tag's preset beat the page's theme", {
    page$hover("#dense")
    got <- look(page)
    expect_identical(got$bg, rgb_of(preset_light("dense")))
    expect_false(identical(got$bg, "rgb(27, 58, 107)"))
  })

  it("lets a tag's none drop the preset and keep the page's theme", {
    page$hover("#none")
    got <- look(page)
    expect_identical(got$bg, "rgb(27, 58, 107)")
    expect_false(identical(got$radius, "2px"))
  })

  it("lets a tag's theme beat the page's, keeping the page preset's corner", {
    page$hover("#maroon")
    got <- look(page)
    expect_identical(got$bg, "rgb(122, 31, 31)")
    expect_identical(got$radius, "2px")
  })

  it("lets a tag's class replace the page's, and an empty class clear it", {
    page$hover("#own")
    own <- look(page)
    expect_true("own" %in% own$classes)
    expect_false("page-wide" %in% own$classes)
    page$hover("#cleared")
    expect_false("page-wide" %in% look(page)$classes)
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("a page with a preset alone", {
  dir <- withr::local_tempdir()
  page <- local_page(style_page(dir, "sober"), environment())

  it("shows the preset's colours and corner", {
    expect_true(wait_for_engine(page))
    page$hover("#plain")
    got <- look(page)
    expect_identical(got$bg, rgb_of(preset_light("sober")))
    expect_identical(got$radius, "2px")
  })
})

# Size and motion: each setting changes what the page draws. The gap is how far the tip sits from its tag, the widths are
# the boxes' own, and the motion is the animation the engine starts when a tip opens (a fade, or a slide of four px).
long_text <- paste(rep("Revenue is the gross amount billed in the period, before refunds.", 6), collapse = " ")
size_tag <- function(id, ..., text = "A short tip", pin = FALSE) {
  tag <- tip_on(htmltools::tags$button(id = id, id), text, placement = "bottom", id = if (pin) id, ...)
  if (pin) {
    tag <- htmltools::tagAppendAttributes(tag, !!engine_attribute("pin") := "true")
  }
  htmltools::tags$div(style = "height: 260px; padding-top: 40px", tag)
}

# Records the animations the engine starts, as their keyframes.
watch_animations <- function(page) {
  page$evaluate(
    paste0(
      "window.__animations = []; window.__durations = []; const start = Element.prototype.animate;",
      " Element.prototype.animate = function (keyframes, options) {",
      " window.__animations.push(JSON.stringify(keyframes)); window.__durations.push(options.duration ?? options);",
      " return start.call(this, keyframes, options); }; 0"
    )
  )
}

# Brings a tag into view with no tip left open from the last one. The pointer goes to the page's corner first, so the
# scroll moves no tag under it, and any tip still open is closed: a long pinned tip can reach over the next tag (it does
# with Linux's wider default font), and the click or hover would then land on the tip, not the tag (#183).
# The instant scroll has landed when it returns, so the page has nothing left to settle. What is still to happen is the
# hint the pointer just left, which the engine closes on its own timer: the test waits for that signal. On a page whose
# motion glides (`glides = TRUE`) there is one more thing: for the engine's glide grace after a hint closes, a tip that
# opens enters by gliding from where the last one was, not by its own motion, and no signal tells that the grace has run
# out, so the test holds for it.
ready_tag <- function(page, id, glides = FALSE) {
  hint_open <- sprintf("document.querySelector('.%1$s:not(.%1$s-pin):not([hidden])') !== null", engine_names()$css)
  was_open <- isTRUE(page$evaluate(hint_open))
  page$mouse(1, 1)
  page$evaluate(sprintf("document.getElementById('%s').scrollIntoView({block: 'center', behavior: 'instant'}); 0", id))
  expect_true(page$wait_until(sprintf("!(%s)", hint_open)))
  if (glides && was_open) {
    page$hold(engine_contract()$parts$motion$move$glide$grace / 1000)
  }
  expect_true(bench_close_tips(page))
}

# Opens one tag's tip and measures it.
open_tip <- function(page, id, click = FALSE, glides = FALSE) {
  ready_tag(page, id, glides)
  page$evaluate("window.__animations = []; window.__durations = []; 0")
  if (click) {
    page$click(paste0("#", id), wait = 0)
    expect_true(page$wait_open())
    page$settle()
    shown <- page$shown()
  } else {
    shown <- page$hover(paste0("#", id))
  }
  info <- jsonlite::fromJSON(
    page$evaluate(sprintf(
      paste0(
        "(() => { const a = document.getElementById('%s').getBoundingClientRect();",
        " const open = [...document.querySelectorAll('.%s')].filter((b) => !b.hidden);",
        " const r = open[0].getBoundingClientRect();",
        " return JSON.stringify({ open: open.length, gap: r.top - a.bottom, width: r.width,",
        " animations: window.__animations, durations: window.__durations }); })()"
      ),
      id,
      engine_names()$css
    )),
    simplifyVector = FALSE
  )
  # One tip on show, so the one measured is the one this tag opened.
  expect_identical(info$open, 1L)
  info$shown <- shown
  info$animations <- unlist(info$animations)
  info$durations <- unlist(info$durations)
  info
}

describe("size and motion on one tag", {
  dir <- withr::local_tempdir()
  page <- local_page(
    style_page(
      dir,
      "sober",
      size_tag("gap0", style = tip_style(gap = 0)),
      size_tag("gap24", style = tip_style(gap = 24)),
      size_tag("narrow", style = tip_style(max_width = 200), text = long_text),
      size_tag("wide", style = tip_style(max_width = 500), text = long_text),
      size_tag("pin-narrow", style = tip_style(pin_width = 260), text = long_text, pin = TRUE),
      size_tag("pin-wide", style = tip_style(pin_width = 600), text = long_text, pin = TRUE),
      size_tag("fade", style = tip_style(motion = "fade")),
      size_tag("slide", style = tip_style(motion = "slide")),
      size_tag("none", style = tip_style(motion = "none")),
      size_tag("unset", style = tip_style(class = "plain"))
    ),
    environment()
  )

  it("moves the tip away from its tag by the gap", {
    expect_true(wait_for_engine(page))
    watch_animations(page)
    near <- open_tip(page, "gap0")
    far <- open_tip(page, "gap24")
    expect_equal(far$gap - near$gap, 24, tolerance = 0.5)
    expect_gte(near$gap, 0)
  })

  it("caps the width of a hint at max_width", {
    narrow <- open_tip(page, "narrow")
    wide <- open_tip(page, "wide")
    expect_equal(narrow$width, 200, tolerance = 0.5)
    expect_equal(wide$width, 500, tolerance = 0.5)
  })

  it("sets the width of a pinned tip with pin_width", {
    narrow <- open_tip(page, "pin-narrow", click = TRUE)
    expect_equal(narrow$width, 260, tolerance = 0.5)
    wide <- open_tip(page, "pin-wide", click = TRUE)
    expect_equal(wide$width, 600, tolerance = 0.5)
  })

  it("fades, slides or stands still as the motion says", {
    fade <- open_tip(page, "fade")
    expect_length(fade$animations, 1L)
    expect_match(fade$animations, "\"opacity\":0", fixed = TRUE)
    expect_match(fade$animations, "\"transform\":\"none\"", fixed = TRUE)
    expect_no_match(fade$animations, "translate", fixed = TRUE)
    slide <- open_tip(page, "slide")
    expect_length(slide$animations, 1L)
    expect_match(slide$animations, "translateY(-4px)", fixed = TRUE)
    expect_length(open_tip(page, "none")$animations, 0L)
    # With nothing set a tip fades in: opacity only, nothing moves or grows.
    unset <- open_tip(page, "unset")$animations
    expect_length(unset, 1L)
    expect_match(unset, "\"opacity\":0", fixed = TRUE)
    expect_no_match(unset, "translate|scale|width|height")
  })

  it("lets a reader's reduced-motion setting win over fade and slide", {
    page$emulate("prefers-reduced-motion", "reduce")
    # Reduced motion keeps only a short fade, 80 ms, with nothing moving.
    for (id in c("slide", "fade")) {
      got <- open_tip(page, id)
      expect_identical(got$animations, "[{\"opacity\":0},{\"opacity\":1}]")
      expect_equal(got$durations, 80)
    }
    expect_length(open_tip(page, "none")$animations, 0L)
    page$emulate("prefers-reduced-motion", "no-preference")
    expect_length(open_tip(page, "slide")$animations, 1L)
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("size and motion on the page", {
  dir <- withr::local_tempdir()
  page <- local_page(
    style_page(
      dir,
      tip_style("sober", motion = "slide", gap = 18, max_width = 220, pin_width = 300),
      size_tag("base", text = long_text),
      size_tag("pinned", text = long_text, pin = TRUE),
      size_tag("own-gap", style = tip_style(gap = 2), text = long_text),
      size_tag("own-width", style = tip_style(max_width = 400), text = long_text),
      size_tag("quiet", style = tip_style(motion = "none"), text = long_text)
    ),
    environment()
  )

  it("applies to a tag with no style of its own", {
    expect_true(wait_for_engine(page))
    watch_animations(page)
    got <- open_tip(page, "base")
    expect_equal(got$width, 220, tolerance = 0.5)
    expect_length(got$animations, 1L)
    expect_match(got$animations, "translateY(-4px)", fixed = TRUE)
    expect_equal(open_tip(page, "pinned", click = TRUE)$width, 300, tolerance = 0.5)
  })

  it("keeps the page's motion and width on a tag that sets only the gap, value by value", {
    plain <- open_tip(page, "base")
    own <- open_tip(page, "own-gap")
    expect_equal(plain$gap - own$gap, 16, tolerance = 0.5)
    expect_equal(own$width, 220, tolerance = 0.5)
    expect_match(own$animations, "translateY(-4px)", fixed = TRUE)
  })

  it("keeps the page's gap and motion on a tag that sets only the width", {
    plain <- open_tip(page, "base")
    own <- open_tip(page, "own-width")
    expect_equal(own$gap, plain$gap, tolerance = 0.5)
    expect_equal(own$width, 400, tolerance = 0.5)
    expect_match(own$animations, "translateY(-4px)", fixed = TRUE)
  })

  it("lets a tag's motion replace the page's, keeping the page's width", {
    quiet <- open_tip(page, "quiet")
    expect_length(quiet$animations, 0L)
    expect_equal(quiet$width, 220, tolerance = 0.5)
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

# A page's preset is its whole look: what options(hovercraft.style =) set and the page's call leaves out gives way to it,
# as it would to a preset on a nearer element (#404).
describe("a preset the page gives, over the option's settings", {
  dir <- withr::local_tempdir()
  build <- function(name) {
    path <- file.path(dir, name)
    dir.create(path)
    style_page(path, "sober", size_tag("base", text = long_text))
  }
  with_option <- withr::with_options(list(hovercraft.style = tip_style(gap = 20, max_width = 200)), build("option"))
  page <- local_page(with_option, environment())
  plain <- local_page(build("plain"), environment())

  it("draws the preset's gap and width, not the option's", {
    expect_true(wait_for_engine(page))
    expect_true(wait_for_engine(plain))
    got <- open_tip(page, "base")
    want <- open_tip(plain, "base")
    expect_equal(got$gap, want$gap, tolerance = 0.5)
    expect_equal(got$width, want$width, tolerance = 0.5)
  })

  it("draws the preset's corner and font, not the option's theme", {
    themed <- withr::with_options(
      list(hovercraft.style = tip_theme(base = tip_base(radius = 12, family = "monospace"))),
      build("theme")
    )
    page <- local_page(themed, environment())
    expect_true(wait_for_engine(page))
    font <- function(page) {
      page$evaluate(sprintf(
        "getComputedStyle(document.querySelector('.%s:not([hidden])')).fontFamily",
        engine_names()$css
      ))
    }
    page$hover("#base")
    got <- c(look(page)$radius, font(page))
    plain$hover("#base")
    want <- c(look(plain)$radius, font(plain))
    expect_identical(got, want)
  })
})

# A value a tag sets beside its own preset holds, though it equals the page's: R marks what the tag's rule sets, and the
# engine counts a marked value as set there (#404).
describe("a tag's setting equal to the page's, under the tag's own preset", {
  dir <- withr::local_tempdir()
  build <- function(name, style) {
    path <- file.path(dir, name)
    dir.create(path)
    style_page(path, style, size_tag("own", style = tip_style("hud", gap = 20), text = long_text))
  }
  page <- local_page(build("page", tip_style(gap = 20)), environment())
  plain <- local_page(build("plain", NULL), environment())

  it("draws the tag's gap, not the preset's", {
    expect_true(wait_for_engine(page))
    expect_true(wait_for_engine(plain))
    expect_equal(open_tip(page, "own")$gap, open_tip(plain, "own")$gap, tolerance = 0.5)
  })
})

describe("size and motion without a preset", {
  dir <- withr::local_tempdir()
  page <- local_page(
    style_page(
      dir,
      tip_style(gap = 14, max_width = 240),
      size_tag("base", text = long_text),
      size_tag("own", style = tip_style(gap = 0), text = long_text)
    ),
    environment()
  )

  it("reaches a tip on a page with no preset, from the page and from the tag", {
    expect_true(wait_for_engine(page))
    watch_animations(page)
    plain <- open_tip(page, "base")
    own <- open_tip(page, "own")
    expect_equal(plain$width, 240, tolerance = 0.5)
    expect_equal(plain$gap - own$gap, 14, tolerance = 0.5)
    expect_equal(own$width, 240, tolerance = 0.5)
  })
})

# options(hovercraft.style =): the look of every page with no UI call, read when the tags are built (#23). The page's
# own use_hovercraft(style =) beats it part by part, and a tag's style = beats both.
describe("a style set as an option", {
  dir <- withr::local_tempdir()
  navy <- tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff"), dark = list(bg = "#9ec5fe", text = "#0b1f3a"))
  maroon <- tip_theme(light = list(bg = "#7a1f1f", text = "#ffffff"))
  green <- tip_theme(light = list(bg = "#0f5132", text = "#ffffff"))
  withr::local_options(hovercraft.style = tip_style("sober", theme = navy))
  # navy has dark roles of its own, which the CSS writes under more specific selectors than the page's light-only
  # maroon: the page's call must still win in dark mode.
  sub_dir <- function(name) {
    path <- file.path(dir, name)
    dir.create(path)
    path
  }
  # No use_hovercraft() at all: the tag's own tip_on() brings the option.
  alone_path <- file.path(sub_dir("alone"), "page.html")
  htmltools::save_html(
    bslib::page_fluid(htmltools::tags$button(id = "plain", "Plain") |> tip_on("Plain tip")),
    alone_path
  )
  alone <- local_page(alone_path, environment())
  both <- local_page(style_page(sub_dir("both"), maroon, tag("green", green)), environment())
  preset_of <- function(page) {
    page$evaluate(sprintf("document.documentElement.getAttribute('%s')", engine_attribute("preset")))
  }

  it("gives every tip its look on a page with no use_hovercraft(style =)", {
    expect_true(wait_for_engine(alone))
    expect_identical(preset_of(alone), "sober")
    expect_identical(alone$hover("#plain"), "Plain tip")
    got <- look(alone)
    expect_identical(got$bg, "rgb(27, 58, 107)")
    expect_identical(got$radius, "2px")
  })

  it("gives way to use_hovercraft(style =) part by part, and to a tag's own style", {
    expect_true(wait_for_engine(both))
    # The page's call sets a theme and no preset: its colours win, the option's preset stays.
    expect_identical(preset_of(both), "sober")
    both$hover("#plain")
    got <- look(both)
    expect_identical(got$bg, "rgb(122, 31, 31)")
    expect_identical(got$radius, "2px")
    both$hover("#green")
    expect_identical(look(both)$bg, "rgb(15, 81, 50)")
  })

  it("gives way to use_hovercraft(style =) in dark mode too", {
    both$front()
    both$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark'); 0")
    expect_true(both$wait_until("document.documentElement.getAttribute('data-bs-theme') === 'dark'"))
    both$hover("#plain")
    expect_identical(look(both)$bg, "rgb(122, 31, 31)")
    alone$front()
    alone$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark'); 0")
    expect_true(alone$wait_until("document.documentElement.getAttribute('data-bs-theme') === 'dark'"))
    alone$hover("#plain")
    expect_identical(look(alone)$bg, "rgb(158, 197, 254)")
  })

  it("has no console error", {
    expect_identical(alone$problems(), character())
    expect_identical(both$problems(), character())
  })
})

describe("join and tip_motion() in the page", {
  item <- function(id, top, style = NULL) {
    place(
      tip_on(htmltools::tags$button(id = id, id), "Words about this item.", style = style),
      sprintf("top: %dpx; left: 300px;", top)
    )
  }
  # The page says a leader and a slow pop that glides, over a preset that rises; each tag changes one part.
  path <- page_file(
    use_hovercraft(
      style = tip_style(
        "modern",
        join = "leader",
        motion = tip_motion(enter = "pop", speed = "slow", across = "glide")
      )
    ),
    item("page", 80L),
    item("next", 130L),
    item("lit", 180L, style = tip_style(join = tip_join("curve", size = 3))),
    item("plain", 280L, style = tip_style(join = "none", motion = "fade")),
    item("risen", 380L, style = tip_motion(enter = "rise", speed = "fast")),
    item("own", 480L, style = tip_style("modern"))
  )
  page <- local_page(path, environment())
  css <- engine_names()$css
  drawn <- function() {
    jsonlite::fromJSON(page$evaluate(sprintf(
      "JSON.stringify([!!document.querySelector('.%1$s-join'), !!document.querySelector('.%1$s-join-line')])",
      css
    )))
  }

  # This page's motion glides, so each reading waits out the engine's glide grace.
  open_glide <- function(page, id) open_tip(page, id, glides = TRUE)
  frames <- function(got) paste(got$animations, collapse = " ")
  # A rise travels 10 px; a pop grows the tip as well.
  rise <- "translateY(-10px)"

  it("joins and moves the tip as the page says, over its preset", {
    expect_true(wait_for_engine(page))
    watch_animations(page)
    got <- open_glide(page, "page")
    expect_true(page$wait_until(sprintf("!!document.querySelector('.%s-join')", css)))
    expect_match(frames(got), "scale(", fixed = TRUE)
    expect_no_match(frames(got), rise, fixed = TRUE)
    # Across to the next item with a tip open, the tip glides from where the last one was.
    page$evaluate("window.__animations = []; window.__durations = []; 0")
    page$hover("#next")
    expect_true(page$wait_until(
      "window.__animations.some((a) => /translate\\(|translateX|translateY\\(-?[0-9]{3}/.test(a))"
    ))
  })

  it("takes a tag's join and motion, part by part, over the page's", {
    open_glide(page, "lit")
    expect_true(page$wait_until(sprintf(
      "document.querySelector('.%1$s-join')?.style.getPropertyValue('--%2$s-i-tip-join-width') === '3'",
      css,
      engine_names()$prefix
    )))
    plain <- open_glide(page, "plain")
    expect_no_match(frames(plain), "translate|scale")
    expect_identical(drawn(), c(FALSE, FALSE))
    risen <- open_glide(page, "risen")
    expect_match(frames(risen), rise, fixed = TRUE)
    expect_no_match(frames(risen), "scale(", fixed = TRUE)
    slow <- max(open_glide(page, "page")$durations)
    expect_lt(max(risen$durations), slow)
  })

  it("lets a nearer preset's motion win over a setting farther out", {
    own <- open_glide(page, "own")
    expect_match(frames(own), rise, fixed = TRUE)
    expect_no_match(frames(own), "scale(", fixed = TRUE)
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

# When a hint shows after the pointer comes over `id`, in milliseconds, measured in the page.
hint_delay <- function(page, id) {
  page$mouse(1, 1)
  expect_true(bench_close_tips(page))
  page$evaluate(sprintf(
    paste0(
      "window.__at = null; window.__shown = null;",
      " document.getElementById('%s').addEventListener('pointerover',",
      " () => { window.__at ??= performance.now(); }, { once: true });",
      " new MutationObserver((records, watch) => { const t = document.querySelector('.%s:not([hidden])');",
      " if (t && window.__at !== null) { window.__shown = performance.now() - window.__at; watch.disconnect(); } })",
      ".observe(document.body, { subtree: true, childList: true, attributes: true }); 0"
    ),
    id,
    engine_names()$css
  ))
  page$hover(paste0("#", id))
  expect_true(page$wait_until("window.__shown !== null"))
  as.numeric(page$evaluate("window.__shown"))
}

describe("tip_motion(delay =)", {
  item <- function(id, top, style = NULL) {
    place(
      tip_on(htmltools::tags$button(id = id, id), "Words.", style = style),
      sprintf("top: %dpx; left: 300px;", top)
    )
  }
  path <- page_file(
    use_hovercraft(),
    item("late", 80L, tip_motion(delay = 800)),
    item("dense", 180L, tip_style("dense", motion = tip_motion(delay = 800))),
    item("plain", 280L, tip_style("dense"))
  )
  page <- local_page(path, environment())

  it("rests the pointer that long before the hint shows, under a preset too", {
    expect_true(wait_for_engine(page))
    expect_gte(hint_delay(page, "late"), 750)
    # dense waits 350 ms of its own.
    expect_lt(hint_delay(page, "plain"), 700)
    expect_gte(hint_delay(page, "dense"), 750)
  })
})

describe("the page's delay over the page's preset", {
  path <- page_file(
    use_hovercraft(style = tip_style("modern", motion = tip_motion(delay = 800))),
    place(tip_on(htmltools::tags$button(id = "go", "Run"), "Words."), "top: 80px; left: 300px;")
  )
  page <- local_page(path, environment())

  it("applies", {
    expect_true(wait_for_engine(page))
    expect_gte(hint_delay(page, "go"), 750)
  })
})

describe("motion = \"none\" on a tag with a preset that moves, under a page that says none", {
  path <- page_file(
    use_hovercraft(style = tip_style(motion = "none")),
    place(
      tip_on(htmltools::tags$button(id = "still", "Still"), "Words.", style = tip_style("lively", motion = "none")),
      "top: 80px; left: 300px;"
    ),
    place(
      tip_on(htmltools::tags$button(id = "modern", "Modern"), "Words.", style = tip_style("modern", motion = "none")),
      "top: 280px; left: 300px;"
    )
  )
  page <- local_page(path, environment())

  it("shows the tip with no animation", {
    expect_true(wait_for_engine(page))
    watch_animations(page)
    expect_length(open_tip(page, "still")$animations, 0L)
    expect_length(open_tip(page, "modern")$animations, 0L)
  })
})

describe("join and motion on a table, in light and dark", {
  skip_if_not_installed("DT")
  data <- data.frame(team = c("Owls", "Foxes"), wins = c(7, 5))
  # A row's tip opens at the pointer and draws no join, so the join is read on cells.
  table <- tip_table(
    DT::datatable(data, rownames = FALSE, options = list(dom = "t")),
    cells = list(
      team = tip_spec("{{ team }}"),
      wins = tip_spec("{{ wins }} wins", style = tip_style(join = "none", motion = "none"))
    ),
    style = tip_style(join = "leader", motion = tip_motion(enter = "pop"))
  )
  path <- page_file(use_hovercraft(), table)
  page <- local_page(path, environment())
  css <- engine_names()$css
  join <- sprintf("!!document.querySelector('.%s-join')", css)
  cell <- function(column) sprintf("table.dataTable tbody tr:nth-child(1) td:nth-child(%d)", column)

  for (mode in c("light", "dark")) {
    it(paste("takes the table's join and motion, and a column's own over them:", mode), {
      expect_true(wait_for_engine(page))
      page$evaluate(sprintf("document.documentElement.setAttribute('data-bs-theme', '%s')", mode))
      if (mode == "light") {
        watch_animations(page)
      }
      page$mouse(1, 1)
      expect_true(bench_close_tips(page))
      page$evaluate("window.__animations = []; 0")
      page$hover(cell(1L))
      expect_true(page$wait_until(join))
      expect_match(page$evaluate("window.__animations.join(' ')"), "scale(", fixed = TRUE)
      page$mouse(1, 1)
      expect_true(bench_close_tips(page))
      page$evaluate("window.__animations = []; 0")
      expect_match(page$hover(cell(2L)), "7 wins", fixed = TRUE)
      expect_false(isTRUE(page$evaluate(join)))
      expect_identical(page$evaluate("window.__animations.length === 0"), TRUE)
    })
  }

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("a status badge under each preset", {
  presets <- tip_presets()$name
  path <- page_file(
    use_hovercraft(),
    Map(
      function(preset, top) {
        place(
          tip_on(
            htmltools::tags$button(id = preset, preset),
            template = tip_template(body = tip_badge("Failed", status = "danger")),
            record = list(run = 1),
            style = preset
          ),
          sprintf("top: %dpx; left: 300px;", top)
        )
      },
      presets,
      # The presets share the window's 700 px, however many there are; the pointer only reaches what is on screen.
      seq(60L, by = 600L %/% length(presets), length.out = length(presets))
    )
  )
  page <- local_page(path, environment())

  it("is drawn in the status's colours", {
    expect_true(wait_for_engine(page))
    badge <- sprintf(".%1$s:not([hidden]) .%1$s-badge", engine_names()$css)
    for (preset in presets) {
      page$mouse(1, 1)
      expect_true(bench_close_tips(page))
      page$hover(paste0("#", preset))
      got <- jsonlite::fromJSON(page$evaluate(sprintf(
        "(() => { const s = getComputedStyle(document.querySelector('%s')); return JSON.stringify([s.color, s.backgroundColor]); })()",
        badge
      )))
      expect_identical(got, c("rgb(88, 21, 28)", "rgb(248, 215, 218)"), label = preset)
    }
  })
})

# The buttons area (#347): tip_toolbar() edits what a preset sets, one part at a time. The pin button of a hint sits in
# the area, so a tag that can be pinned shows it: its distance from the tip's top edge, whether a chip (a fill and a
# shadow) sits behind it, and the corners of its buttons are what is read.
toolbar_tag <- function(id, style = NULL) {
  htmltools::tags$div(
    style = "height: 160px; padding-top: 60px",
    tip_on(htmltools::tags$button(id = id, id), "A short tip", placement = "bottom", pin = TRUE, id = id, style = style)
  )
}

# What the buttons area of the hint a tag opens looks like.
toolbar_look <- function(page, id) {
  ready_tag(page, id)
  page$hover(paste0("#", id))
  expect_true(page$wait_pin_button())
  jsonlite::fromJSON(page$evaluate(sprintf(
    paste0(
      "(() => { const box = document.querySelector('.%1$s:not(.%1$s-pin):not([hidden])');",
      " const area = getComputedStyle(box.querySelector('.%1$s-buttons'));",
      " const corner = getComputedStyle(box.querySelector('.%1$s-handle')).borderTopLeftRadius;",
      " return JSON.stringify({ offset: area.insetBlockStart, fill: area.backgroundColor, shadow: area.boxShadow,",
      " box: getComputedStyle(box).backgroundColor, corner: corner, round: corner === '50%%' }); })()"
    ),
    engine_names()$css
  )))
}
chipped <- function(look) look$fill != "rgba(0, 0, 0, 0)" && look$shadow != "none"

describe("tip_toolbar() edits a preset on one tag", {
  dir <- withr::local_tempdir()
  page <- local_page(
    style_page(
      dir,
      NULL,
      toolbar_tag("modern", "modern"),
      toolbar_tag("modern-offset", tip_style("modern", toolbar = tip_toolbar(offset = 5))),
      toolbar_tag("modern-chip", tip_style("modern", toolbar = tip_toolbar(chip = FALSE))),
      toolbar_tag("modern-square", tip_style("modern", toolbar = tip_toolbar(rounded = FALSE))),
      toolbar_tag("sober", "sober"),
      toolbar_tag("sober-offset", tip_style("sober", toolbar = tip_toolbar(offset = -8))),
      toolbar_tag("sober-chip", tip_style("sober", toolbar = tip_toolbar(chip = TRUE))),
      toolbar_tag("sober-round", tip_style("sober", toolbar = tip_toolbar(rounded = TRUE))),
      toolbar_tag(
        "sober-own",
        tip_style("sober", theme = tip_theme(buttons = tip_box(radius = 5)), toolbar = tip_toolbar(rounded = TRUE))
      ),
      toolbar_tag("alone", tip_toolbar(chip = TRUE, rounded = TRUE, offset = -4))
    ),
    environment()
  )

  it("shows what modern draws: over the edge, on a chip, round", {
    expect_true(wait_for_engine(page))
    got <- toolbar_look(page, "modern")
    expect_identical(got$offset, "-12px")
    expect_true(chipped(got))
    expect_true(got$round)
  })

  it("changes the offset and keeps the chip and the round corners", {
    got <- toolbar_look(page, "modern-offset")
    expect_identical(got$offset, "5px")
    expect_true(chipped(got))
    expect_true(got$round)
  })

  it("turns the chip off and keeps the offset and the round corners", {
    got <- toolbar_look(page, "modern-chip")
    expect_false(chipped(got))
    expect_identical(got$offset, "-12px")
    expect_true(got$round)
  })

  it("makes the buttons square and keeps the offset and the chip", {
    got <- toolbar_look(page, "modern-square")
    expect_false(got$round)
    expect_identical(got$offset, "-12px")
    expect_true(chipped(got))
  })

  it("edits sober, which sets no offset, no chip and square buttons, the same way", {
    plain <- toolbar_look(page, "sober")
    expect_false(chipped(plain))
    expect_false(plain$round)
    offset <- toolbar_look(page, "sober-offset")
    expect_identical(offset$offset, "-8px")
    expect_false(chipped(offset))
    expect_false(offset$round)
    chip <- toolbar_look(page, "sober-chip")
    expect_true(chipped(chip))
    expect_identical(chip$fill, chip$box)
    expect_identical(chip$offset, plain$offset)
    expect_false(chip$round)
    round <- toolbar_look(page, "sober-round")
    expect_true(round$round)
    expect_false(chipped(round))
    expect_identical(round$offset, plain$offset)
  })

  it("keeps sober's own corner for square buttons, and lets a corner the theme gives beat rounded", {
    expect_identical(toolbar_look(page, "sober")$corner, "2px")
    expect_identical(toolbar_look(page, "modern-square")$corner, "6px")
    own <- toolbar_look(page, "sober-own")
    expect_false(own$round)
    expect_identical(own$corner, "5px")
  })

  it("works alone as a style, with no preset", {
    got <- toolbar_look(page, "alone")
    expect_identical(got$offset, "-4px")
    expect_true(chipped(got))
    expect_true(got$round)
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("tip_toolbar() on the page, a tag over it, and a preset nearer than it", {
  dir <- withr::local_tempdir()
  page <- local_page(
    style_page(
      dir,
      tip_style("sober", toolbar = tip_toolbar(offset = 6, chip = TRUE, rounded = TRUE)),
      toolbar_tag("base"),
      toolbar_tag("own-offset", tip_style(toolbar = tip_toolbar(offset = 0))),
      toolbar_tag("own-chip", tip_toolbar(chip = FALSE)),
      toolbar_tag("modern", "modern"),
      toolbar_tag("sober", "sober")
    ),
    environment()
  )

  it("gives a tag with no style of its own the page's toolbar, beside the page's preset", {
    expect_true(wait_for_engine(page))
    got <- toolbar_look(page, "base")
    expect_identical(got$offset, "6px")
    expect_true(chipped(got))
    expect_true(got$round)
  })

  it("lets a tag change one part and keeps the page's others", {
    offset <- toolbar_look(page, "own-offset")
    expect_identical(offset$offset, "0px")
    expect_true(chipped(offset))
    expect_true(offset$round)
    chip <- toolbar_look(page, "own-chip")
    expect_false(chipped(chip))
    expect_identical(chip$offset, "6px")
    expect_true(chip$round)
  })

  it("lets a preset on the tag beat the page's toolbar, the nearer winning as a whole", {
    modern <- toolbar_look(page, "modern")
    expect_identical(modern$offset, "-12px")
    sober <- toolbar_look(page, "sober")
    expect_false(chipped(sober))
    expect_false(sober$round)
    expect_false(identical(sober$offset, "6px"))
  })

  it("draws the chip in the tip's own fill in dark mode too", {
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark'); 0")
    expect_true(page$wait_until("document.documentElement.getAttribute('data-bs-theme') === 'dark'"))
    got <- toolbar_look(page, "base")
    expect_true(chipped(got))
    expect_identical(got$fill, got$box)
    expect_identical(got$offset, "6px")
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

describe("tip_toolbar() on a page with no preset", {
  dir <- withr::local_tempdir()
  page <- local_page(
    style_page(
      dir,
      tip_toolbar(chip = TRUE, offset = -6),
      toolbar_tag("base"),
      toolbar_tag("own", tip_toolbar(chip = FALSE))
    ),
    environment()
  )

  it("reaches a tip from the page and from the tag", {
    expect_true(wait_for_engine(page))
    base <- toolbar_look(page, "base")
    expect_true(chipped(base))
    expect_identical(base$offset, "-6px")
    own <- toolbar_look(page, "own")
    expect_false(chipped(own))
    expect_identical(own$offset, "-6px")
  })
})

describe("tip_shape() edits a preset without replacing it", {
  dir <- withr::local_tempdir()
  page <- local_page(
    style_page(
      dir,
      NULL,
      tag("swiss", "swiss"),
      tag("swiss-bold", tip_style("swiss", shape = tip_shape(intensity = 1)))
    ),
    environment()
  )
  swiss_look <- function(id) {
    page$hover(paste0("#", id))
    jsonlite::fromJSON(page$evaluate(sprintf(
      paste0(
        "(() => { const box = document.querySelector('.%1$s:not(.%1$s-pin):not([hidden])');",
        " const cs = getComputedStyle(box);",
        " const join = document.querySelector('.%1$s-join');",
        " return JSON.stringify({ shape: box.dataset.shape ?? 'card',",
        " shadow: cs.boxShadow,",
        " size: getComputedStyle(document.getElementById('%2$s')).getPropertyValue('--hc-tip-shape-size').trim(),",
        " box_size: cs.getPropertyValue('--hc-i-tip-shape-size').trim(),",
        " bg: cs.backgroundColor, has_join: !!join }); })()"
      ),
      engine_names()$css,
      id
    )))
  }

  it("changes only swiss's shadow size while keeping its shape, join and colours", {
    expect_true(wait_for_engine(page))
    plain <- swiss_look("swiss")
    bold <- swiss_look("swiss-bold")
    px <- shape_size_px("offset", 1)
    expect_identical(bold$shape, plain$shape)
    expect_identical(bold$bg, plain$bg)
    expect_identical(bold$has_join, plain$has_join)
    expect_identical(bold$size, paste0(number_css(px), "px"))
    expect_identical(bold$box_size, paste0(number_css(px), "px"))
    expect_match(bold$shadow, sprintf("%dpx %dpx 0px", px, px), fixed = TRUE)
    expect_false(identical(bold$shadow, plain$shadow))
    expect_identical(page$problems(), character())
  })
})

describe("tip_base(border_width =, padding =, padding_x =) edits a preset, one value at a time (#430)", {
  dir <- withr::local_tempdir()
  own_sides <- Filter(
    function(name) !is.null(jsonlite::read_json(engine_path("presets", paste0(name, ".json")))$space_x),
    preset_names()
  )
  base_style <- function(...) tip_style("bubble", theme = tip_theme(base = tip_base(...)))
  page <- local_page(
    style_page(
      dir,
      NULL,
      tag("bubble", "bubble"),
      tag("edge", base_style(border_width = 4)),
      tag("sides", base_style(padding_x = 40)),
      tag("all", base_style(padding = 5)),
      tag("both", base_style(padding = 5, padding_x = 9)),
      lapply(own_sides, function(name) {
        htmltools::tagList(
          tag(paste0("plain_", name), name),
          tag(paste0("padded_", name), tip_style(name, theme = tip_theme(base = tip_base(padding = 5))))
        )
      })
    ),
    environment()
  )
  # The padding is on the box, or on the frame inside it where the preset puts its buttons over the edge.
  measures <- function(id) {
    page$hover(paste0("#", id))
    jsonlite::fromJSON(page$evaluate(sprintf(
      paste0(
        "(() => { const box = document.querySelector('.%1$s:not(.%1$s-pin):not([hidden])');",
        " const s = getComputedStyle(box); const p = getComputedStyle(box.querySelector(':scope > .%1$s-scroll') ?? box);",
        " const px = (v) => Number.parseFloat(v);",
        " return JSON.stringify({ edge: px(s.borderLeftWidth), rows: px(p.paddingTop), sides: px(p.paddingLeft),",
        " radius: s.borderTopLeftRadius, bg: s.backgroundColor }); })()"
      ),
      engine_names()$css
    )))
  }

  it("changes the one it is given and keeps the preset's others", {
    expect_true(wait_for_engine(page))
    preset <- jsonlite::read_json(engine_path("presets", "bubble.json"))
    plain <- measures("bubble")
    expect_equal(plain$rows, preset$space)
    expect_equal(measures("edge"), utils::modifyList(plain, list(edge = 4)))
    expect_equal(measures("sides"), utils::modifyList(plain, list(sides = plain$sides + 40 - preset$space_x)))
    # `padding` alone is all four sides, over the sides of the preset too, as in CSS.
    expect_equal(measures("all"), utils::modifyList(plain, list(rows = 5, sides = plain$sides + 5 - preset$space_x)))
    expect_equal(measures("both"), utils::modifyList(plain, list(rows = 5, sides = plain$sides + 9 - preset$space_x)))
    expect_identical(page$problems(), character())
  })

  it("sets all four sides with padding alone, in every preset that has sides of its own", {
    for (name in own_sides) {
      preset <- jsonlite::read_json(engine_path("presets", paste0(name, ".json")))
      plain <- measures(paste0("plain_", name))
      expect_equal(plain$rows, preset$space, info = name)
      # What a shape adds to the sides (the pill's round ends) stays, in the preset and over it.
      added <- plain$sides - preset$space_x
      expect_equal(
        measures(paste0("padded_", name)),
        utils::modifyList(plain, list(rows = 5, sides = 5 + added)),
        info = name
      )
    }
  })
})

describe("a tag's padding over the page's padding_x (#430)", {
  dir <- withr::local_tempdir()
  page_base <- tip_theme(base = tip_base(padding = 4, padding_x = 30))
  page <- local_page(
    style_page(
      dir,
      page_base,
      tag("padded", tip_theme(base = tip_base(padding = 5))),
      tag("sided", tip_theme(base = tip_base(padding_x = 12)))
    ),
    environment()
  )

  it("is all four sides, and a tag's padding_x keeps the page's space above and below", {
    expect_true(wait_for_engine(page))
    padding <- function(id) {
      page$hover(paste0("#", id))
      page$evaluate(sprintf(
        "getComputedStyle(document.querySelector('.%1$s:not(.%1$s-pin):not([hidden])')).padding",
        engine_names()$css
      ))
    }
    expect_identical(padding("plain"), "4px 30px")
    expect_identical(padding("padded"), "5px")
    expect_identical(padding("sided"), "4px 12px")
  })
})

describe("tip_join(colour =) edits a preset without replacing its join type", {
  dir <- withr::local_tempdir()
  css <- engine_names()$css
  prefix <- engine_names()$prefix
  page <- local_page(
    style_page(
      dir,
      tip_style("swiss", join = tip_join(colour = c(light = "#1D4ED8", dark = "#93C5FD"))),
      place(
        tip_on(
          htmltools::tags$button(id = "tag-override", "Tag"),
          "Own join colour",
          style = tip_join(colour = c(light = "#B45309", dark = "#FBBF24"))
        ),
        "top: 120px; left: 260px;"
      )
    ),
    environment()
  )

  join_drawn <- function(id) {
    page$hover(paste0("#", id))
    jsonlite::fromJSON(page$evaluate(sprintf(
      paste0(
        "(() => { const svg = document.querySelector('.%1$s-join');",
        " const path = svg?.querySelector('path');",
        " const item = document.getElementById('%2$s').getBoundingClientRect();",
        " const point = path ? path.getAttribute('d').match(/^M([0-9.]+),([0-9.]+)/).slice(1).map(Number) : null;",
        " return JSON.stringify({ stroke: svg ? svg.style.getPropertyValue('--%3$s-i-tip-join-width') : null,",
        " colour: svg ? svg.style.getPropertyValue('--%3$s-i-tip-join-line') : null,",
        " start: point ? point[0] - item.left : null }); })()"
      ),
      css,
      id,
      prefix
    )))
  }

  it("changes swiss's join colour in light and dark while keeping its line join, size and start anchor", {
    expect_true(wait_for_engine(page))
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'light'); 0")
    expect_true(page$wait_until("document.documentElement.getAttribute('data-bs-theme') === 'light'"))
    light <- join_drawn("plain")
    expect_identical(tolower(light$colour), "#1d4ed8")
    expect_identical(light$stroke, "2")
    expect_lt(light$start, 20)
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark'); 0")
    expect_true(page$wait_until("document.documentElement.getAttribute('data-bs-theme') === 'dark'"))
    dark <- join_drawn("plain")
    expect_identical(tolower(dark$colour), "#93c5fd")
    expect_identical(dark$stroke, "2")
  })

  it("lets a tag's join colour beat the page's in light and dark", {
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'light'); 0")
    expect_true(page$wait_until("document.documentElement.getAttribute('data-bs-theme') === 'light'"))
    expect_identical(tolower(join_drawn("tag-override")$colour), "#b45309")
    page$evaluate("document.documentElement.setAttribute('data-bs-theme', 'dark'); 0")
    expect_true(page$wait_until("document.documentElement.getAttribute('data-bs-theme') === 'dark'"))
    expect_identical(tolower(join_drawn("tag-override")$colour), "#fbbf24")
  })

  it("has no console error", {
    expect_identical(page$problems(), character())
  })
})

# The contrast preset (#505) as the page draws it: black on white and the other way round, a 2 px edge, no shadow, and a
# 3 px focus ring on the hovercraft tip engine's buttons and on hovercraft's own More button alike.
describe("the contrast preset on the drawn tip (#505)", {
  dir <- withr::local_tempdir()
  item <- function(id, style) {
    htmltools::tags$div(
      style = "height: 200px; padding: 40px",
      tip_on(
        htmltools::tags$button(id = id, id),
        "A tip with [a link](https://example.com)",
        more = "The long form",
        pin = TRUE,
        id = id,
        placement = "bottom",
        style = style
      )
    )
  }
  page <- local_page(style_page(dir, NULL, item("contrast", "contrast"), item("sober", "sober")), environment())
  css <- engine_names()$css

  for (mode in c("light", "dark")) {
    it(paste("has the preset's words, fill, edge and no shadow, in", mode), {
      expect_true(wait_for_engine(page))
      page$evaluate(sprintf("document.documentElement.setAttribute('data-bs-theme', '%s'); 0", mode))
      ready_tag(page, "contrast")
      page$hover("#contrast")
      got <- jsonlite::fromJSON(page$evaluate(sprintf(
        paste0(
          "(() => { const s = getComputedStyle(document.querySelector('.%1$s:not(.%1$s-pin):not([hidden])'));",
          " return JSON.stringify({ ink: s.color, fill: s.backgroundColor, edge: s.borderTopWidth,",
          " line: s.borderTopColor, shadow: s.boxShadow }); })()"
        ),
        css
      )))
      look <- preset_file("contrast")[[mode]]
      expect_identical(
        got,
        list(ink = rgb_of(look$ink), fill = rgb_of(look$bg), edge = "2px", line = rgb_of(look$line), shadow = "none")
      )
    })
  }

  it("draws a 3 px focus ring on Close and on More, where another preset keeps 2 px", {
    rings <- function(id) {
      ready_tag(page, id)
      page$pin_key(paste0("#", id))
      expect_true(page$wait_pinned())
      # A key was the last input, so a focus set by the script shows its ring.
      got <- jsonlite::fromJSON(page$evaluate(sprintf(
        paste0(
          "JSON.stringify(['.%1$s-close', '.hc-more-strip-button'].map((s) => {",
          " const el = [...document.querySelectorAll(s)].find((b) => b.getClientRects().length); el.focus();",
          " return [getComputedStyle(el).outlineStyle, getComputedStyle(el).outlineWidth].join(' '); }))"
        ),
        css
      )))
      page$press("Escape", until = sprintf("document.querySelector('.%s-pin:not([hidden])') === null", css))
      got
    }
    expect_identical(rings("contrast"), rep("solid 3px", 2))
    expect_identical(rings("sober"), rep("solid 2px", 2))
    expect_identical(page$problems(), character())
  })
})
