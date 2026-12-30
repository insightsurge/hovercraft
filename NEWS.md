# hovercraft (development version)

* `tip_presets()` lists a new preset, `"contrast"`, for readers with low vision and for projectors: black on white, or white on black in dark mode, with a 2 pixel edge, bold labels, a 3 pixel focus ring and no shadow. Its words are at 7:1 or more on its fill, light and dark (#505).

* `tip_text()` gains `size`: `"large"` for a headline number, `"small"` for fine print. How big each one is follows the sizes of the preset or theme, and no words are drawn smaller than 12 pixels. It also works for a text given as HTML. Left out, the text has its usual size (#449).

* `tip_style()` gains `more_height`, how tall the long form of a hint grows before it scrolls: a whole number of pixels from 120 to 960, for a page, a table or one tag. The default stays 20 rem or half the window, whichever is less (#432).

* `tip_base()` gains `inset_shadow`, shadows drawn inside the tip's edge beside its `shadow`. It takes CSS `box-shadow` text with the word `inset` in each shadow, three at most (#518).

* Words in backticks in a tip take the tip's colours, not the page's own colours for code. On a dark Bootstrap theme they could be white on white in a light tip. The `code` block of `tip_theme()` gives them its colours, typeface and corner (#503).

* A title given as HTML, `tip_title(HTML("An <i>HTML</i> title"))`, stands on the heading's band as a title given as text does. In the `"modern"` and `"lively"` presets its words were white on white in light mode. A theme's `heading` block styles it too (#517).

* The two R options, `hovercraft.style` and `hovercraft.contrast_warnings`, have a help page of their own, `?"hovercraft-options"`: what each does, its values and default, and when to use `use_hovercraft()` instead (#198).

* `tip_more()` gains `cue`: `FALSE` leaves out the line in a hint that says there is more to show, such as "More when pinned", for one tag or the rows of a table. Tips inside that tag have no such line either, unless they set `cue = TRUE`. The default shows it, as before (#432).

* `tip_base()` gains `border_width`, the width of the tip's edge, and `padding_x`, the space at the tip's two sides where it differs from the space above and below. Each is a number of pixels, a length or a CSS variable, for a page, a table or one tag, and changes one value of a preset such as `"bubble"`. `tip_base(space = )`, which was in no release, is now `tip_base(padding = )`, the name `tip_box()` uses; alone it sets all four sides, as in CSS, also over the sides that a preset, a page or an added theme gives (#430).

* `tip_update()` fills the `{{ field }}` placeholders of `text` from `record` when a template's name is given too, as `tip_on()` does. Before, the tip showed the braces. So such a call now stops with an error, as `tip_on()` does, when its braces name no field of `record` (`{{ zz }}`) or cannot be read (an unclosed `{{ n`); before, those showed as written too. Beside a `tip_template()` object, or without a record, the braces still stay as written (#512).

* `use_hovercraft()` in an R Markdown or Quarto chunk of its own now loads its settings. It printed its list as text in the page and the page never got them; it now returns a `htmltools::tagList()` (#504).

* `tip_join()` and `tip_shape()` take `color` as well as `colour`, as `tip_font()`, `tip_box()` and `tip_base()` do. Giving both is an error (#495).

* A wrong value for `session` in `tip_show()`, `tip_hide()` and `tip_update()`, for `type` or `line` in `tip_marker()`, an empty `marker`, a function as `events` or as `tip_more(label = )`, or something that is no template in `tip_define()` now stops with an error of hovercraft's own classes (`hc_error`), not one of base R. A few errors and warnings that named an internal function now name the one you called (#498).

* **Breaking:** the attributes the hovercraft tip engine writes lose `tip-`: `data-hc-tip-preset` is now `data-hc-preset`, `data-hc-tip-open` is `data-hc-open`, `data-hc-tip-pin` is `data-hc-pin`, and the same for the rest (`template`, `record`, `reason`, `id`, `kind`, `placement`, `arrow`, `join`, `class`, `anchor`, `part`, `pins`, `more`, `more-template`, `more-on`, `more-cue`, `pin-handle` and `set`). `data-hc-tip` itself and `data-hc-tip-themed` stay. R reads the names from the engine; your own CSS or JavaScript that selects a `data-hc-tip-*` attribute must use the new name (#451).

* **Breaking:** the package's page scripts no longer define a global each. `HovercraftTable`, `HovercraftPin`, `HovercraftMore`, `HovercraftPulse`, `HovercraftShiny`, `HovercraftRuntime` and `HovercraftDisabled` are now `Hovercraft.table`, `Hovercraft.pins`, `Hovercraft.more`, `Hovercraft.pulse`, `Hovercraft.shiny`, `Hovercraft.runtime` and `Hovercraft.disabled`, added to the one `Hovercraft` global of the hovercraft tip engine with `Hovercraft.register()`. The pin layer is `pins` because `Hovercraft.pin()` is the engine's own door. They are internal, so a page that only uses hovercraft's R functions is not affected (#451).

* `tip_presets()` gains the columns `shape`, the `tip_shape()` type of the preset (the hovercraft tip engine's default shape when the preset names none), and `intensity`, the `tip_shape(intensity = )` that gives the shape size the preset sets: `0` when the preset sets none and `NA` for `"card"`, which has no size (#429).

* A dark-only shape or join colour, such as `tip_shape(colour = c(dark = "#333333"))`, that merges over a style with only a `--hc-tip-shape-colour` or `--hc-tip-join-colour` variable now takes the variable's value as its light colour. Before, the variable was dropped and the light colour was lost; a variable that is no colour (a length, say) is left out with a `hc_warning_style_colour` warning. The contrast check of `tip_table()` also measures a join colour, from the table or a row or cell, on the fill of each row and cell it reaches (#462).

* The contrast check of `tip_theme()` and `tip_style()` measures the pairs the hovercraft tip engine's page contract declares, at the ratio it gives each, read from the contract: the quiet words the engine mixes from the words (78% over the fill) when no `muted` colour is given, code on the background it mixes (the words at 12% over the fill) when no code background is given, the focus ring of `tip_base(focus = )`, or of a preset on a fill the theme gives, at 3:1, and the icon a preset draws before the title (terminal's) on the heading's fill, at 3:1. A code block that sets only its words is measured on that mixed background, not on the tip's fill. A theme that was quiet before can now warn: the `bslib::bs_theme(preset = )` themes cerulean and zephyr (quiet words 4.41:1), lux (3.98:1) and minty (3.91:1) do in light mode. Edges, the `border` role and a block's `border`, are never measured. The join colour a preset brings is not measured on a fill the theme changes. The warning class and `options(hovercraft.contrast_warnings = )` are unchanged, and no colour is changed (#433).

* `tip_title()` gains `icon` to set an icon before the title, or `FALSE` to remove the title icon of a preset (#431).

* `tip_join()` gains `colour`, setting the colour of the join in light and dark mode (one colour or `c(light = , dark = )`, checked at 3:1 against the tip's fill), and its `type` may be left out (`NULL` by default) to keep the join from the preset, page or tag (#428).

* `tip_shape(type, intensity, colour)` sets the shape of the tip box, its strength on a `-1` to `1` scale mapped to each shape's own range in the hovercraft tip engine's page contract (`-1` subtlest, `0` usual, `1` boldest; `"card"` has no intensity), and its own light and dark colour without a contrast check. Give it to `tip_style(shape = )` or alone as `style =`; any argument may be left out to keep what the preset, page or tag gives. The engine's `block` shape is now spelled `"offset"` in R (#429).

* The names hovercraft writes (condition and object classes, events, `data-*` attributes, CSS classes and variables) now start with `hc`; every condition also carries `hc_error` or `hc_warning`. `tip_rect()` is now `tip_box()` (#411).

* The `P` key and the `M` key now act on an item's tip while the pointer is on the open hint, not only while it is on the item. Before, a reader who moved onto the hint to read it, or whose pointer a tip with an entrance motion, as the modern preset has, slid in under, pressed the key and nothing happened (#408).

* `tip_presets()` lists four more presets of the hovercraft tip engine, `"bubble"`, `"hud"`, `"swiss"` and `"terminal"`, which `style =` takes as it takes the others; an underline marker is dotted under them (#404).

* A preset given to `use_hovercraft(style = )` is the page's whole look over `options(hovercraft.style = )`: every setting the option gave and the page leaves out gives way to the preset, as the join, its size and anchor and the shape already did. Before, the option's `gap`, `max_width`, `pin_width`, motion and delay, `tip_toolbar()` settings, icons, the pulse's look and speed, and theme (its colours, corner, font and blocks, and a status badge's colours) still beat the page's preset (#404).

* A size, toolbar or theme value a tag's `style` sets beside its own preset holds even when it equals the page's: `tip_on(style = tip_style("hud", gap = 20))` under a page with `gap = 20` keeps 20, where the gap of the preset won before. The tag carries `data-hc-set`, naming what its rule sets (#404).

* The same holds for motion: `tip_on(style = tip_style("lively", motion = "none"))` under a page with `motion = "none"` shows the tip with no animation through `data-hc-set` alone. The tag no longer writes its `fade`, `slide` or `none` entrance into `data-hc-motion` as well (#406).

* `tip_template()` takes HTML in place of a block: `head`, `body`, `foot`, an item of a slot's list or an item of `...` may be `htmltools::HTML()` text, a tag, a tag list or Shiny layout such as `fluidRow()`, as shorthand for `tip_text()` with that HTML and under its rules (drawn as given, placeholders filled as text between the tags only, no scripts run, Shiny inputs not bound). A list may mix blocks and HTML, empty HTML counts as no words, and anything that is neither a block nor HTML is still an error. `tip_define()` takes bare HTML as a template of one block, where it failed or split a tag list into blocks (#395).

* The contrast check of `tip_table()` measures each row and cell with the style that reaches it: a cell's own theme is now measured against its row's preset when the table has no style, and a table warns once for each distinct failing check, where only the first was signalled and the rest were dropped. A cell with a preset of its own, or under the table's, is not measured against its row's theme, which the engine does not draw there (#387).

* The contrast check of `tip_style(<preset>, theme = )` measures the `muted`, `link` and `accent` colours of the preset itself, the ones the theme leaves out, on the fill the theme gives, in light and dark. The grey `muted` of the modern preset, drawn on a dark `bg`, now warns (class `hc_warning_contrast`), naming the colour, the fill and the ratio, and the colours to give in `tip_theme(base = tip_base(muted = , link = , accent = ))`; a preset on its own fill, or a theme that gives its own, does not (#382).

* The pulse has a colour of its own and follows the speed of motion. `tip_theme()` gains a `pulse` role, with a light and a dark value, given as `tip_theme(pulse = c(light = "#c026d3", dark = "#f0abfc"))` (one colour is that colour in both modes) or as `tip_theme(light = list(pulse = ), dark = list(pulse = ))`, which colours the glow of every look through a tag's style, a page and `options(hovercraft.style)`, the nearest value winning; with none the pulse keeps the accent colour, as before, and no contrast is measured for it. `tip_motion(speed = )` makes every look quicker (`"fast"`, 0.6 of its times) or slower (`"slow"`, 1.8 times), and `"normal"` leaves its times as they are; `delay` does not reach the pulse, and under reduced motion it stays still at any speed (#342).

* A preset can carry a look for the pulse: the engine's preset files take a `pulse` key (`"glow"`, `"ring"`, `"halo"`, `"dot"` or `"underline"`), and an item takes the look of the nearest element that has one, whether from a preset, from `tip_style(pulse = )` or from its own word; a style beats a preset on the same element. No preset of the package carries one yet (#329).

* In a pinned tip, Tab and Shift+Tab now also reach a frame holding another page, the controls of a video or audio element, and fields inside a shadow root (#308).

* A length or size given as text of whole digits, such as `radius = "8"`, is pixels, as a number is, in `tip_theme(light =, dark =)`, `tip_base()`, `tip_font()` and `tip_box()`. Before, `tip_theme()` wrote `8`, which the browser dropped, and the helpers refused it. Other text needs a unit (`px`, `em`, `rem`, and `%` for a radius): text with a decimal point and no unit, such as `"8.5"`, is refused, as is `"1.1"` for a size (#327).

* `tip_on(pulse = TRUE)` and `tip_spec(pulse = TRUE)` draw a soft glow in the accent colour around an item whose tip is worth seeing. Several glows start one after another; a pointer or the keyboard coming to an item shows its tip and stops that glow, and the next time the app opens they start again, with nothing stored. Under reduced motion the glow is still, and under forced colours it is an outline. Its colour is the accent of the tip's theme or preset (#199).

* `tip_style(pulse = )` chooses the look of the pulse: `"glow"` (the default), `"ring"`, `"halo"`, `"dot"` or `"underline"`, each with a still form under reduced motion and a highlight outline or mark under forced colours. `tip_on(pulse = "ring")` and `tip_spec(pulse = "ring")` turn the pulse on with that look; a style alone turns nothing on (#199).

* `tip_style()` gains `join`, how a tip joins its item (`"arrow"`, `"line"`, `"leader"`, `"curve"` or `"none"`) (#209).

* `tip_join(type, size, anchor)` sets how a tip joins its item with a size (an arrow's square, a whole number from 8 to 12 pixels; the stroke of a line, leader or curve, 1 to 4 with decimals) and where along the item's edge it lands (`"center"`, `"start"`, `"end"` or `"auto"`, where the pointer entered). Give it to `tip_style(join = )` or alone as `style =`; a size with `"none"` warns (#394).

* `tip_style()` gains `shape`, how the tip box itself is drawn: `"card"` (the default), `"cut"` (the corner nearest the item cut), `"pill"` (round ends), `"offset"` (a thick edge and a hard shadow) or `"edge"` (an accent bar on the start edge, with a small triangle pointing at the item). A shape given with a preset changes only the shape; a phone's sheet keeps the card (#320).

* `tip_motion(enter, exit, speed, across, delay)` says how a tip enters and leaves, how fast, whether it jumps (`"jump"`) or glides (`"glide"`) from one item to the next, and how many milliseconds a pointer rests before a hint shows; the delay works with a preset too. Give it to `tip_style(motion =)` or as `style =`, and a part left out is inherited. `motion =` also takes `"rise"`, `"scale"` and `"pop"` (#209).

* A badge with a status keeps its status colours under a preset; a theme's `badge` block still changes them (#302).

* `radius = "50%"` works in `tip_base()` and `tip_box()` as it does in `tip_theme(light =)`; a table's theme and a row's merge value by value; the contrast check keeps the fill of a preset in a mode the theme's fill says nothing about; the More button takes the theme's `focus` colour and leaves with its tip's exit (#301, #302).

* `tip_toolbar(offset, chip, rounded, icons)` says how the buttons area of a tip looks (the pin button, Close and More in the corner): how far it sits in from the tip's top and end edges (-16 to 8 pixels; below 0 it sits over the edge), whether a small fill, edge and shadow sit behind it, whether its buttons are round, and their icons. Give it to `tip_style(toolbar = )` or as `style =`: it edits what a preset sets one part at a time, the nearest value winning, on a tag, a table, a page and `options(hovercraft.style)`. The contrast check of a theme given with it measures the buttons on the chip when there is one (#347).

* `tip_toolbar(icons = )` is a named list of icon tags for the pin button (`pin`), Close (`close`) and More in the corner (`more`). It goes wherever a style goes, the nearer icon winning one button at a time, and each button keeps its name for a screen reader. It replaces `tip_style(icons = )`, which was never released (#312, #347).

* The pin button in a hint is now the hovercraft tip engine's own, in the tip's corner beside its other buttons, so a theme's `buttons` block styles it and a pinned tip keeps its words where the hint had them. It is named "Pin" (it was "Pin this tip"); `labels = c(pin = )` still renames it. Page CSS aimed at `.hovercraft-pin-strip`, `.hovercraft-pin-strip-button` or `.hovercraft-pin-strip-pin` no longer matches: use `.hc-tip-handle`, or `tip_theme(buttons = tip_box())`. A pinned tip's blocks now sit in `.hc-tip-scroll`, so a rule on `.hc-tip-head` or on `.hc-tip > .hc-tip-title` needs `.hc-tip-heading` or `.hc-tip-scroll >` (#301).

* `tip_more()` gains `where = "top"`: More is an icon button in the tip's top corner, beside the pin button (beside Close in a pinned tip). It takes the theme's `buttons` block, with the colours, edge and corner of the `more` block over it, and cannot be a link (#301).

* The More button uses the tip's typeface and 0.85 of its text size, never under 12 pixels; before, it took the size of the page. The `accent` of a preset colours it, and the `muted` of a preset colours the words at the foot of a template (#302).

* With nothing set, a tip now fades in and out; before, it showed at once. `tip_style(motion = "none")` turns the fade off, and a reader who asks for less motion sees only a very short fade (80 ms) (#302).

* `tip_theme(light =, dark =)` refuses a radius such as `"14.px"`, which the browser dropped (#311).

* `tip_title()` gains `kicker` and `meta`, a small line above and below the title, filled from the record like the title, and `tip_theme()` gains `kicker` and `meta` to style them (#302).

* `tip_base()`, `tip_font()` and `tip_box()` style each part of a tip, and `tip_theme()` gains `base`, `heading`, `title`, `text`, `badge`, `label`, `value`, `code`, `output`, `foot`, `more` and `buttons` to take them. A colour may be a light and dark pair, and a block's contrast is checked when the theme is made (#302).

* Every tip title written as text is now wrapped in a `.hc-tip-heading` element so a theme's `heading` block can style it (#300).

* `+` adds two themes: the right side wins value by value, and a value it sets as a role or as a helper replaces the left side's value set the other way (#302).

* In a pinned tip, the Tab key now reaches every form field (a text field, a select, a checkbox, a radio group as one stop, a slider, a date field) in page order, not only buttons and links, and Shift+Tab comes back (#237, #313).

* A tip whose short form holds a `tip_output()` now stays where its hint was when it is pinned, by the `P` key, the pin button or a pointer resting in it. Before, the pinned tip jumped to the left edge of the window (#285).

* `tip_on()` gains `focusable`: `TRUE` makes a tag with nothing focusable in it a tab stop, so the keyboard reaches its tip, and warns once when that tag has no role or no name. The warning about a tag with no focus now names it (#9).

* `options(hovercraft.style = )` gives every page the same look with no `use_hovercraft()` call. It takes what `style =` takes, is read when `tip_on()` builds a tag, and `use_hovercraft(style = )` and a tag's own `style` beat it (#23).

* `tip_text()`, `tip_title()`, `tip_badge()`, `tip_more()`, `tip_spec()`, `tip_table()` and the `text` and `more` of `tip_on()` and `tip_update()` draw HTML you mark yourself as HTML (*experimental*): a tag such as `tags$b("Saved")`, a tag list or `htmltools::HTML()` text. `tip_text()`, `tip_title()`, `tip_badge()`, `tip_more()`, `tip_spec()` and `tip_on(more =)` took `HTML()` text before and showed its tags as words; they now draw them. `tip_on()` and `tip_update()` stopped with an error for HTML `text`; they now draw it too. Plain strings stay markdown. HTML is drawn as given: never wrap a reader's input or data in `HTML()`. A record fills `{{ field }}` in the text between the tags only, as text, so a value that holds `<script>` shows as written and runs nothing; HTML with placeholders and no record stops with an error. A placeholder inside an attribute is not filled, and content meant for the page head is not kept: both warn with the new class `hc_warning_html`. The tags' dependencies reach the page, also when `tip_update()` sends them. Field values of `tip_fields()` stay plain words (#192, #24).

* `tip_style()` given a preset and a theme measures the theme's contrast against the fill and code background of the preset, not the default tip of bslib, and warns once (#194).

* A pinned tip no longer covers a widget's list moved to `<body>`: a `selectize` with `dropdownParent = "body"` and the calendar of `shinyWidgets::airDatepickerInput()` show above it, and a click in them leaves the tip pinned (#238).

* `tip_table()`: a click or double click in a `DT` row card shown in place (`to = "in_place"`) now reaches the page's jQuery handlers, so a button that answers through a handler delegated on `document` works there; `DT` still does not take the click for one of its cells (#239).

* `tip_table()`: an output in a row's tip (`tip_output()`) waits for a tip to open when the table is placed in the page's UI, now checked in a browser for `DT` and `reactable`. The help pages say that a table drawn by `renderDT()` or `renderReactable()` runs each such output once when the page loads, before any tip opens (#241).

* `tip_table()`: a template the table asks for before the hovercraft tip engine is on the page is defined when the table asks again, instead of being skipped as already defined (#174).
# hovercraft 0.1.0

First CRAN release.

hovercraft puts a tip on any HTML tag in a Shiny app or a static page (Quarto, R Markdown): plain text, or a named template filled in from one record, such as a table row. Readers can pin a tip to keep it open and open a long form behind a "More" button, and your Shiny server can see what they did and show, hide or change a tip. The hovercraft tip engine is a small JavaScript file and a CSS file that ship with the package: nothing is loaded from the internet.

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
