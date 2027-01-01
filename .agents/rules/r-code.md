---
description: "R code in R/ and tools/"
trigger: glob
globs: "R/**/*.R,tools/**/*.R"
paths:
  - "R/**/*.R"
  - "tools/**/*.R"
---

# R code

- **Every exported function** has roxygen2 docs with `@param` for each argument, `@returns`, and an `@examples` that
  runs offline in a few seconds.
- **Every internal helper** has a short `#` comment above it. A helper in a core file has roxygen with `@noRd` instead.
- **The core** (`abort.R`, `arguments.R`, `contract.R`, `json.R`, `runtime.R`, `state.R`: errors, argument checks, the
  engine's contract, JSON, dependencies of data, state) calls only itself, so any feature file can use it.
  `test-contract.R` holds this. A helper that every file needs goes there.
- **Other packages:** call them as `pkg::fn()`, after adding them to `DESCRIPTION`. `Imports` for what the package
  needs; `Suggests` for what is optional, checked first with `rlang::check_installed()` or `requireNamespace()`.
  Never `library()` or `require()` in `R/`, and never `:::` into another package.
- **Check arguments** at the top of exported functions with checkmate, wrapped in a classed error. Error messages
  say what went wrong and what to do next (`cli::cli_abort()`).
- **Messages** go through cli (`cli::cli_inform()`, `cli::cli_warn()`), never `print()` or `cat()`; a `print()`
  method is the exception.
- **Leave the user's session as it was:** no `setwd()`, `options()`, `Sys.setenv()` or `set.seed()` without restoring
  it; use `withr::local_*()`. Write files only where the user asks, or under `tempdir()`.
- **Style:** Air formats the code (`air format .`, settings in `air.toml`; Air is installed on its own, see
  `checks.md`); lintr checks it (rules in `.lintr`).
  snake_case names, lines of at most 120 characters, `TRUE` and `FALSE` in full.
- Internal helpers never start with `tip_`: that prefix means exported.
- Comment why, not what.

## Names, records and checks

- **Names come from the engine, not from R.** The vendored engine's names (the attribute, the CSS class prefix, the
  JavaScript global) are read from `inst/engine/engine.json`, the record of the copy; its attribute names and rules
  (the template-name pattern, the placeholder grammar, the block shapes, every setting's range) from its page contract,
  `inst/engine/tip.json`, through the package's readers. Never write an attribute name, a class name or a rule into R
  code. The placeholder parser is the one port, and shared test cases hold it to the engine.
- **Template names** follow the engine's pattern (lower-case letters, digits and `_`, not a word R reserves).
- **Records** are one row or a named list, written as JSON with 15 significant digits. Once a template has been
  defined, a tag's record keeps only the columns that template names, so a review app does not ship the whole row.
  Data frame and matrix columns are refused with a classed error; `NULL` is written as `null` and shows as a dash.
- **Placeholders:** `{{ field }}` with one filter at most, `number:n` or `percent:n`; `tip_index` and `tip_id` are the
  engine's own fields.
- **Themes:** a theme takes roles for light and dark, or reads them from a bslib theme, and may also style the base and
  each block with `tip_base()`, `tip_font()` and `tip_box()`; it writes CSS variables, and warns with the class
  `hc_warning_contrast` under a 4.5:1 contrast.
- **Errors and warnings** are classed (`hc_error_*`, `hc_warning_*`, each also `hc_error` or `hc_warning`) and say the
  fix. Each has a test, and a snapshot where it prints.
