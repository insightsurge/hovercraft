---
description: "JavaScript and CSS in inst/, and the vendored engine"
trigger: glob
globs: "inst/**,tests/testthat/apps/testbench/www/**,tools/copy-engine.R"
paths:
  - "inst/**"
  - "tests/testthat/apps/testbench/www/**"
  - "tools/copy-engine.R"
---

# JavaScript and CSS

Only for packages with JavaScript or CSS in `inst/`.

- Keep it plain and readable, with no build step unless the package already has one.
- Ship every file the package needs inside it; never load from a CDN. Keep a third-party file's licence, and note
  where it came from.
- Biome formats and lints it, with the settings in `biome.json`.
- A name a layer's script or style sheet shares with R goes in `inst/layers.json`; R reads it there.
  `test-contract.R` fails on an `hc` name that the file does not list and the engine does not have.
- **Accessibility:** meaning never rests on colour alone, everything works from the keyboard, controls have labels,
  and motion honours `prefers-reduced-motion`.
- **Content in a tip or a panel is the reader's:** never stop `mousedown`, `click` or `keydown` on its way to the page
  without a browser test that a `selectize` pick and a handler delegated on `document` still work there. A loading or
  empty state never waits only for `shiny:value` or `shiny:error`: Shiny binds an output again with the value it holds
  and sends neither.

## The vendored engine (`inst/engine/`)

The JavaScript and CSS are a built copy of an engine whose source lives in a separate private repository.

- **Never edit anything under `inst/engine/` by hand.** `tools/copy-engine.R` writes it; only the maintainer runs it,
  from a clean checkout of the engine's source (`Rscript tools/copy-engine.R <checkout>`, with `ENGINE_BRANCH` set when
  the commit is not on `main`). A change to the engine is made in its source, then copied.
- The script refuses a dirty checkout, a commit that is not on `origin/<ENGINE_BRANCH>`, and a build that still holds
  the engine's own names. It builds the engine under this package's names and records what it copied in `engine.json`
  (version, commit, branch, sha256 of each file, the names). The rules R reads are in `tip.json`.
- Only `inst/engine/www/` (`tip.js`, `tip.css`) is given to a page, so no commit or branch reaches a rendered page.
  `engine.json`, `placeholders.json`, `tip.sha256` and the engine's page contract, `tip.json`, stay beside it.
- Biome leaves `inst/engine/` alone (see `biome.json`); it is generated.
