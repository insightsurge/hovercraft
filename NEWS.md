# hovercraft (development version)

* A custom icon of `tip_marker("icon", icon = )` stays on the line of the last word at every width. A line break in the tag's HTML let it move to a line of its own, as the built-in icon never did.

This version is about looks and content: more presets, a style you can build part by part, and tips that hold HTML. Much of it is experimental and may still change; each help page says which parts.

## Looks

* `tip_style()`: the core of a tip's look. Start from a preset and change its colours, shape, join, motion or buttons with the functions below. ([#323](https://github.com/insightsurge/hovercraft/pull/323), [#325](https://github.com/insightsurge/hovercraft/pull/325), [#397](https://github.com/insightsurge/hovercraft/pull/397))

* `tip_presets()`: lists the presets, five of them new: `"bubble"`, `"hud"`, `"swiss"`, `"terminal"` and the high-contrast `"contrast"`. The five from 0.1.0 are redrawn, so a page that names one looks different. ([#323](https://github.com/insightsurge/hovercraft/pull/323), [#443](https://github.com/insightsurge/hovercraft/pull/443), [#469](https://github.com/insightsurge/hovercraft/pull/469), [#519](https://github.com/insightsurge/hovercraft/pull/519))

* `tip_theme()`: the colours and fonts of a tip. It can now style each part on its own, and `+` adds two themes together. ([#323](https://github.com/insightsurge/hovercraft/pull/323))

New functions:

* `tip_base()`: styles the whole tip inside a theme, such as its fill, text colour, font, edge, corners and padding. ([#323](https://github.com/insightsurge/hovercraft/pull/323), [#516](https://github.com/insightsurge/hovercraft/pull/516), [#519](https://github.com/insightsurge/hovercraft/pull/519))

* `tip_font()`: styles one block of words in a theme, such as the title, the text or the field labels. ([#323](https://github.com/insightsurge/hovercraft/pull/323))

* `tip_box()`: styles one block that has a box in a theme, such as the heading, a badge or a code block. ([#323](https://github.com/insightsurge/hovercraft/pull/323), [#450](https://github.com/insightsurge/hovercraft/pull/450))

* `tip_shape()`: sets how the tip box is drawn: `"card"`, `"cut"`, `"pill"`, `"offset"` or `"edge"`, how strong the shape is, and its colour. ([#397](https://github.com/insightsurge/hovercraft/pull/397), [#459](https://github.com/insightsurge/hovercraft/pull/459), [#511](https://github.com/insightsurge/hovercraft/pull/511))

* `tip_join()`: sets how a tip joins its item: `"arrow"`, `"line"`, `"leader"`, `"curve"` or `"none"`, with its size, colour and where it lands. ([#325](https://github.com/insightsurge/hovercraft/pull/325), [#396](https://github.com/insightsurge/hovercraft/pull/396), [#460](https://github.com/insightsurge/hovercraft/pull/460), [#511](https://github.com/insightsurge/hovercraft/pull/511))

* `tip_motion()`: sets how a tip enters, leaves and moves to the next item, how fast, and the delay before it shows. Tips now fade in and out by default; `tip_style(motion = "none")` turns that off. ([#323](https://github.com/insightsurge/hovercraft/pull/323), [#325](https://github.com/insightsurge/hovercraft/pull/325))

* `tip_toolbar()`: sets how the pin, Close and More buttons in a tip's corner look, with your own icons if you like. ([#323](https://github.com/insightsurge/hovercraft/pull/323), [#388](https://github.com/insightsurge/hovercraft/pull/388))

New options:

* `tip_on(pulse = TRUE)`: draws a soft glow around an item whose tip is worth seeing. ([#330](https://github.com/insightsurge/hovercraft/pull/330), [#332](https://github.com/insightsurge/hovercraft/pull/332), [#343](https://github.com/insightsurge/hovercraft/pull/343))

* `options(hovercraft.style = )`: gives every page the same look. ([#295](https://github.com/insightsurge/hovercraft/pull/295), [#443](https://github.com/insightsurge/hovercraft/pull/443), [#516](https://github.com/insightsurge/hovercraft/pull/516))

## Content

* Tips take HTML: give a tag or `HTML()` to `tip_on()`, `tip_text()`, `tip_title()` and the other text functions. In 0.1.0, `HTML()` showed its tags as words. Values from a record are still filled in as plain text. ([#315](https://github.com/insightsurge/hovercraft/pull/315), [#399](https://github.com/insightsurge/hovercraft/pull/399))

* `tip_title()`: gains an `icon`, and a small line above (`kicker`) and below (`meta`) the title. ([#323](https://github.com/insightsurge/hovercraft/pull/323), [#461](https://github.com/insightsurge/hovercraft/pull/461))

* `tip_text()`: gains `size`, for a headline number or fine print. ([#519](https://github.com/insightsurge/hovercraft/pull/519))

* `tip_more()`: can put More in the tip's corner (`where = "top"`) and hide the line that says there is more (`cue = FALSE`). `tip_style(more_height = )` sets how tall the long form grows. ([#323](https://github.com/insightsurge/hovercraft/pull/323), [#516](https://github.com/insightsurge/hovercraft/pull/516), [#519](https://github.com/insightsurge/hovercraft/pull/519))

* `tip_update()`: fills the `{{ field }}` placeholders of `text` when you also give it a template name and a `record`. A placeholder that names no field stops with an error. ([#516](https://github.com/insightsurge/hovercraft/pull/516))

* The website has a Recipes gallery and fuller guides. ([#307](https://github.com/insightsurge/hovercraft/pull/307), [#344](https://github.com/insightsurge/hovercraft/pull/344), [#381](https://github.com/insightsurge/hovercraft/pull/381), [#384](https://github.com/insightsurge/hovercraft/pull/384))

## Fixes

* Pinned tips: Tab reaches every form field, embedded page and media control; a tip that holds an output stays in place when pinned; and a list that opens from an input inside the tip is no longer covered. ([#294](https://github.com/insightsurge/hovercraft/pull/294), [#314](https://github.com/insightsurge/hovercraft/pull/314), [#333](https://github.com/insightsurge/hovercraft/pull/333))

* Tables: a click in a `DT` row card reaches the page's own handlers, a row's theme adds to the table's instead of replacing it, and a template is no longer skipped when the table asks for it early. ([#293](https://github.com/insightsurge/hovercraft/pull/293), [#297](https://github.com/insightsurge/hovercraft/pull/297), [#323](https://github.com/insightsurge/hovercraft/pull/323))

* Looks: code in a tip is readable on a dark Bootstrap theme, the More button follows the tip's font, and a `radius` such as `"8"` is read as pixels. ([#323](https://github.com/insightsurge/hovercraft/pull/323), [#328](https://github.com/insightsurge/hovercraft/pull/328), [#519](https://github.com/insightsurge/hovercraft/pull/519))

* `use_hovercraft()` works in a chunk of its own in R Markdown and Quarto, where it printed its settings as text. ([#509](https://github.com/insightsurge/hovercraft/pull/509))

* The `P` and `M` keys work while the pointer is on the open tip. ([#443](https://github.com/insightsurge/hovercraft/pull/443))

* `tip_on(focusable = TRUE)` lets the keyboard reach a tip on a tag that could not take focus. ([#296](https://github.com/insightsurge/hovercraft/pull/296))

* Contrast warnings cover more colours, so a theme that was quiet before may now warn. `options(hovercraft.contrast_warnings = FALSE)` turns them off. ([#294](https://github.com/insightsurge/hovercraft/pull/294), [#385](https://github.com/insightsurge/hovercraft/pull/385), [#391](https://github.com/insightsurge/hovercraft/pull/391), [#467](https://github.com/insightsurge/hovercraft/pull/467), [#477](https://github.com/insightsurge/hovercraft/pull/477))

## Under the hood (CSS, JavaScript and classes)

If you only call the R functions, you can skip this part. If your own CSS, JavaScript or condition handlers name something from 0.1.0, change it to the new name, because an old one no longer does anything.

* CSS variables start with `--hc-tip-`, not `--hovercraft-tip-`. ([#450](https://github.com/insightsurge/hovercraft/pull/450))

* Attributes start with `data-hc-`: `data-hovercraft-tip` is now `data-hc-tip`, and `data-hovercraft-tip-preset` is now `data-hc-preset`. ([#450](https://github.com/insightsurge/hovercraft/pull/450), [#472](https://github.com/insightsurge/hovercraft/pull/472))

* Events are `hc:tip`, `hc:hint` and `hc:copy`, where they started with `hovercraft:`. Shiny inputs keep their names. ([#450](https://github.com/insightsurge/hovercraft/pull/450))

* Warning and error classes start with `hc_`, such as `hc_warning_retip`; `hovercraft_contrast` is now `hc_warning_contrast`. ([#450](https://github.com/insightsurge/hovercraft/pull/450), [#511](https://github.com/insightsurge/hovercraft/pull/511))

* The markup inside a tip changed: a pinned tip's blocks sit in `.hc-tip-scroll`, and `.hc-tip-head` and `.hc-tip-corner` are gone. ([#323](https://github.com/insightsurge/hovercraft/pull/323))

* The pin button's name is "Pin", not "Pin this tip"; `labels = c(pin = "Pin this tip")` brings the old one back. ([#323](https://github.com/insightsurge/hovercraft/pull/323))

# hovercraft 0.1.0

First CRAN release.

hovercraft puts a tip on any HTML tag in a Shiny app or a static page (Quarto, R Markdown): plain text, or a named template filled in from one record, such as a table row. Readers can pin a tip to keep it open and open a long form behind a "More" button, and your Shiny server can see what they did and show, hide or change a tip. The hovercraft tip engine is a small JavaScript file and a CSS file that ship with the package: nothing is loaded from the internet.

## Tips on tags

* `tip_on()` puts a tip on a tag. The tip shows when the pointer rests on the tag and when keyboard focus arrives on it, follows the page's light or dark mode, and takes `placement`, `id`, `pin` and `more`. A tag that holds an input (the `div` Shiny puts around one) is handled without a warning.

* `tip_on()` attaches the engine to the page itself, so it works in a Shiny app, an R Markdown or a Quarto page. `use_hovercraft()` sets a preset (`tip_presets()` lists them) and `max_pins` for the whole page.

## Templates

* `tip_define()` and `tip_template()` write a template once; each tag then gives its own `record`. The blocks are `tip_title()`, `tip_text()`, `tip_badge()` (with status colours), `tip_fields()` and `tip_code()` (with a Copy button). Placeholders are checked when a template is made, and a record keeps only the columns its template names.

## Pins and the long form

* A pin button and the `P` key keep a tip open. A tip pinned in an app tells the server through `input$<id>_pin` when you ask with `events = "pin"` (*experimental*). Several pinned tips at once (`max_pins`) are *experimental*.

* `more =` adds a "More" button that grows the same tip to show a longer form, and the `M` key does the same. `tip_more()` (*experimental*) sets when the long form opens and how it looks.

## In a Shiny app

* `tip_output()` draws any Shiny output (a plot, a table, `uiOutput()`) inside a tip while it is open. Controls inside a pinned tip reach the server.

* `tip_show()`, `tip_hide()` and `tip_update()` open, close and change a tip from the server. `when_disabled` (*experimental*) says why a button is switched off, so a switched-off button can still show its reason.

## Tables (experimental)

* `tip_table()` puts tips on the rows, cells and headers of a `DT` or `reactable` table. With `tip_spec(to = "in_place", pin = TRUE)` a pinned row opens as a card under its row and the row stays where it is. Both functions are *experimental* and may change in a later release.

## How tips look

* `tip_presets()` lists the built-in looks. `tip_style()`, `tip_theme()` and `tip_marker()` (all *experimental*) set a tip's own look and mark the words that have a tip. `tip_theme()` warns when words fall below 4.5:1 contrast on their fill, and a tip reads a `bslib` theme's variables when the page has one.

## Accessibility

* A tip is reachable by keyboard: it shows on focus, and a table with `tip_table()` has one tab stop that the arrow keys move through. A button that holds only an icon gets its accessible name from its plain-text tip.

## Try every feature

* `hovercraft_book()` (*experimental*) opens hovercraft book, a Shiny app that shows every feature in parts and sections, with the R code for each.
