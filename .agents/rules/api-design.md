---
description: "Read before changing a public argument, a preset or a default in R/, or a section of the book in inst/book/"
trigger: model_decision
paths:
  - "R/**/*.R"
  - "inst/book/**"
---

# Arguments and compatibility

How public arguments are shaped, so a page written for one release keeps working in the next. Each rule says what
checks it.

## Where an argument goes

- **Look goes through `style =`.** What changes how a tip looks (preset, colours, blocks, join, motion, icons, widths,
  gap, class) is a part of `tip_style()`, and reaches every place that takes `style =`: `use_hovercraft()`,
  `options(hovercraft.style = )`, `tip_on()`, `tip_table()`, `tip_spec()`. No look argument goes on those functions
  directly. Review.
- **What one item does is its own argument** of `tip_on()` and `tip_spec()` (`marker`, `pin`, `more`, `placement`,
  `pulse`), since a style set on a page would apply it to every item. Words, such as screen-reader names (`labels =`),
  are not look either. Review.

## Presets stay editable

- **A preset is a starting look.** Every part a preset sets can be changed with `tip_style(<preset>, ...)` one value at
  a time; what is left out stays the preset's. A new look part comes with a preset key in the engine, a `tip_style()`
  argument and a row in `test-looks-browser.R` that it reaches the drawn tip.
- **The nearest value wins, value by value.** A tag beats its page, the page beats `options(hovercraft.style)`, and a
  setting beats a preset on the same element; a preset on a nearer element beats a setting farther out. Named lists
  (`labels`, `icons`, motion's parts) merge key by key. A test per part.
- **The contrast check measures what is drawn:** each block on the fill the result shows, the theme's or the preset's.
  `test-theme.R`.

## Shortcuts and names

- **A shortcut draws what its long form draws.** `style = "modern"` is `tip_style("modern")` and `motion = "rise"` is
  `tip_motion(enter = "rise")`; a helper object given alone to `style =` (`tip_theme()`, `tip_motion()`) is
  `tip_style()` with that part. A plain number or word other than a preset name goes through `tip_style()` only. A test
  shows both forms draw the same tip.
- **Same idea, same name** and the same values in every function (`style`, `labels`, `placement`, `pin`, `id`). A helper
  family shares its shape: `...` first, so a misspelt argument is a classed error; a colour takes a light value and
  `dark =`; a bare number, or a string of digits, is pixels.
  Review.

## Compatibility

- **A released argument keeps its values.** When an argument grows (`tip_style(motion =)` now also takes
  `tip_motion()`), every value an earlier release took still works. Dropping one needs the package creator's OK and a
  deprecation warning for at least one minor release. Review.
- **Every part works wherever `style =` does:** tested on a page, a tag and a table, in light and dark. Tests.
