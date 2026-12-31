# hovercraft <img src="man/figures/logo.png" align="right" height="139" alt="hovercraft logo: a pinned tip card with a pink header hovers on a cushion of air above a pink button, in a night-blue hexagon" />

<!-- badges: start -->
[![CRAN version](https://www.r-pkg.org/badges/version/hovercraft)](https://CRAN.R-project.org/package=hovercraft)
[![CRAN downloads in total](https://cranlogs.r-pkg.org/badges/grand-total/hovercraft)](https://CRAN.R-project.org/package=hovercraft)
[![R-CMD-check](https://github.com/insightsurge/hovercraft/actions/workflows/r-cmd-check.yaml/badge.svg)](https://github.com/insightsurge/hovercraft/actions/workflows/r-cmd-check.yaml)
[![R code coverage](https://codecov.io/gh/insightsurge/hovercraft/graph/badge.svg)](https://app.codecov.io/gh/insightsurge/hovercraft)
[![R-universe version](https://insightsurge.r-universe.dev/hovercraft/badges/version)](https://insightsurge.r-universe.dev/hovercraft)
[![Set up with launchR](https://img.shields.io/badge/set%20up%20with-launchR-f6ab85)](https://launch-r.web.app)
<!-- badges: end -->

Tooltips, taken further.

Put a tip on any HTML tag in a Shiny app or a static Quarto page. Rest the pointer on a button, a table row or a word,
and a tip tells the reader what it is, or shows the values behind it. It works with the keyboard too, and follows your
page's light and dark theme.

<p align="center"><img src="man/figures/readme-demo.svg" width="720" alt="Animated demo with the matching R code under each step. A tip on a Run check button is pinned and opened with More to show two fields. Then a table row's tip is pinned as a card under the row; More shows a check-time chart, a status select and a Set status button, and pressing the button changes the row from In review to On CRAN."></p>

A tip is plain text, or a named template filled in from one record, such as a row of a table. Readers can pin a tip to
keep it open, open a long form behind a "More" button, and your Shiny server can see what they did and show, hide or change a tip. The tips run
on JavaScript and CSS that ship inside the package: nothing to install in the browser, nothing loaded from the internet.

[Get started](https://insightsurge.github.io/hovercraft/articles/hovercraft.html) ·
[Try every feature in the book](https://insightsurge.github.io/hovercraft/articles/the-book.html) ·
[Function reference](https://insightsurge.github.io/hovercraft/reference/index.html)

**Status:** some features are [experimental](#development-status).

The website describes the development version, so it can show functions that the CRAN release does not have yet.

## Installation

hovercraft needs R 4.4.0 or later. Install the released version from CRAN:

```r
install.packages("hovercraft")
```

Or install the development version, built by [R-universe](https://insightsurge.r-universe.dev/hovercraft):

```r
install.packages(
  "hovercraft",
  repos = c("https://insightsurge.r-universe.dev", "https://cloud.r-project.org")
)
```

Or install the development version from GitHub:

```r
# install.packages("pak")
pak::pak("insightsurge/hovercraft")
```

## Example

Put a tip on any tag. The text is markdown:

```r
library(hovercraft)

tip_on(htmltools::tags$button("Run"), "Runs the **check**")
```

Or write the tip once as a template, and give each tag its own values:

```r
rows <- data.frame(label = c("ADAE", "ADSL"), differences = c(3, 0))

ui <- bslib::page_fluid(
  tip_define(
    diff = tip_template(
      tip_title("{{ label }}"),
      tip_text("{{ differences | number:0 }} differences")
    )
  ),
  htmltools::tags$table(
    lapply(seq_len(nrow(rows)), function(i) {
      tip_on(
        htmltools::tags$tr(htmltools::tags$td(rows$label[[i]]), tabindex = "0"),
        template = "diff",
        record = rows[i, ]
      )
    })
  )
)
```

A placeholder is `{{ field }}`, or `{{ field | number:2 }}` and `{{ field | percent:1 }}` to round. A value that is
`NA` or `NULL` shows a dash. A mistake in a template, such as a placeholder that never closes, stops with an error when the template is
made, not later in the browser.

## In a Shiny app

Pin a tip, and hear about it:

```r
library(shiny)
library(hovercraft)

ui <- fluidPage(
  tip_on(
    actionButton("run", "Run"),
    "Runs the **check** on every dataset",
    pin = TRUE,
    events = "pin",
    id = "run"
  ),
  textOutput("state")
)

server <- function(input, output, session) {
  output$state <- renderText({
    if (is.null(input$run_pin)) "Nothing pinned yet" else paste("The tip is", input$run_pin$state)
  })
}

shinyApp(ui, server)
```

The guides cover the rest:

- [Tips in a Shiny app](https://insightsurge.github.io/hovercraft/articles/shiny.html): pins, events, opening a tip from
  the server, the reason a button is off, and live plots and tables in a tip.
- [Tips on tables](https://insightsurge.github.io/hovercraft/articles/tables.html): a tip on every row, cell and header
  of a `DT` or `reactable` table.
- [A short tip with a long form](https://insightsurge.github.io/hovercraft/articles/long-form.html): a "More" button.
- [Themes and looks](https://insightsurge.github.io/hovercraft/articles/themes.html): follow the page, pick a preset, set
  your own colours, or style each part of a tip, with a contrast check.

## Try every feature

`hovercraft_book()` opens a Shiny app with every feature on one page. Rest the pointer on a figure, change its choices,
copy the R code that draws it, and follow a short checklist of what to test.

```r
hovercraft::hovercraft_book()
hovercraft::hovercraft_book(section = "pins", checklist = TRUE)
```

## Development status

Stable in 0.1.x: `tip_on()` with its words, templates, `record`, `placement`, `id`,
`pin` one at a time and `more` as words or a template; the template and block functions; `tip_presets()`; the server
calls and the output (`tip_show()`, `tip_hide()`, `tip_update()`, `tip_output()`: arguments may be added later, the
current ones do not change); and `use_hovercraft(style = )` with a preset name, with `max_pins`.

Experimental, and may change in a later release: tables (`tip_table()`, `tip_spec()`), `events`, `when_disabled`, looks
given as objects (`tip_style()`, `tip_theme()`, `tip_base()`, `tip_font()`, `tip_box()`, `tip_motion()`, `tip_marker()`),
`marker`, `pulse`, `labels`, `tip_more()`, `keys` and `hovercraft_book()`.
Each help page says which part is which.

## What is public on the page

hovercraft puts the hovercraft tip engine and a few helper scripts on a page. Your own CSS and JavaScript may rely on:

- the `Hovercraft` global of the hovercraft tip engine: `define`, `attach`, `show`, `hide`, `pin` and `close` are public, with `version`; `block`, `host`, `slotButtons` and `tooltip` are experimental and may change in any release. `register` is for hovercraft's own page scripts, which use it to add `table`, `pins`, `more`, `pulse`, `shiny`, `runtime` and `disabled`: all of these are internal;
- the events it sends: `hc:tip`, `hc:hint` and `hc:copy`;
- the engine's attributes: `data-hc-tip`, and `data-hc-` followed by `template`, `record`, `reason`, `pin`, `pins`, `id`, `kind`, `placement`, `preset`, `arrow`, `join`, `class`, `open`, `anchor`, `part`, `more`, `more-template`, `more-on`, `more-cue` or `pin-handle`, and `data-hc-tip-themed`; `data-hc-set` is internal;
- the `hc-*` classes of the tip, and the `--hc-tip-*` CSS variables that `tip_style(theme = )` sets.

Everything else on the page is internal and may change in any release: the helper scripts,
file names and URLs, the settings tags, other classes and CSS variables, and the other `data-hc-*` attributes.

## Getting help and contributing

Found a bug, or have an idea? Open an [issue](https://github.com/insightsurge/hovercraft/issues). To contribute, read
[CONTRIBUTING](https://github.com/insightsurge/hovercraft/blob/main/.github/CONTRIBUTING.md) first. Please follow the
[code of conduct](https://github.com/insightsurge/hovercraft/blob/main/.github/CODE_OF_CONDUCT.md). To report a security
problem, see the [security policy](https://github.com/insightsurge/hovercraft/blob/main/.github/SECURITY.md).

## Licence

MIT. See the [licence file](https://github.com/insightsurge/hovercraft/blob/main/LICENSE.md). The bundled hovercraft tip engine is covered by the same licence.

Set up with [launchR](https://launch-r.web.app).
