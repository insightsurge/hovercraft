# Working on this package

hovercraft puts a tip on any HTML tag in a Shiny app or a static Quarto page: plain text, or a named template filled
in from one record, such as a table row. R builds the tags and writes data attributes; a small JavaScript engine,
vendored under `inst/engine/`, does the showing. The package is young, and its files may still move.

Rules for everyone who works here, person or AI, are in `.agents/rules/`; `.claude/rules` is a link to that folder, so
edit a rule there. Some tools give their AI the matching file. If yours has not, read the file for your area in full
before starting, and before creating a file in `R/`, `tests/`, `inst/` or `.github/`. A rule file's header serves two
tools: `paths:` is for Claude; `trigger:` is for Antigravity, `always_on` or `model_decision`, whose `description:`
says when to read the file (it does not load or list one with `glob`).

| Area | Rule file |
| --- | --- |
| `R/`, `tools/*.R` | `.agents/rules/r-code.md` |
| `tests/` | `.agents/rules/tests.md`, and `.agents/rules/tests-browser.md` for browser tests |
| Help pages, README, NEWS, articles | `.agents/rules/docs.md` |
| `DESCRIPTION`, the gate, releases | `.agents/rules/checks.md`, and `.agents/rules/release-gate.md` for a release |
| `inst/`, the vendored engine | `.agents/rules/js-css.md` |
| Public arguments, presets, compatibility | `.agents/rules/api-design.md` |
| Issues, branches and pull requests | `.agents/rules/git.md` |

How to contribute is in `.github/CONTRIBUTING.md`; launchR's checks: <https://launch-r.web.app/SKILL.md>.

## Always

- Never edit the vendored engine in `inst/engine/`; `tools/copy-engine.R` writes it.
- Every export starts with `tip_`, except the two that carry the package's name: `use_hovercraft()` and
  `hovercraft_book()`. Names are snake_case.
- Public text never names the project the engine is built from; call it "hovercraft tip engine".
- Every change starts from an issue and lands by pull request; never push to `main`, force-push or skip a check.
- **Every feature goes in the book:** a pull request that adds, removes or changes an export or an argument (its
  name, values, default or behaviour) also updates hovercraft book (`inst/book/`, opened by `hovercraft_book()`) in
  the same pull request; `test-book.R` fails while an export or argument is in no section. How the book is built:
  "The book" in `.github/CONTRIBUTING.md`.
- **A browser test is the last choice:** a plain test first, a row in `test-looks-browser.R` for a setting, and a
  browser test only for what hovercraft's own scripts, Shiny or a table widget do on a page
  (`.agents/rules/tests-browser.md`).
- Change only what the task needs. Ask before adding a dependency, changing a check or deleting a file.
- Keep secrets, private data and machine paths out of code, tests, examples and commits.
- Report what you ran and what it printed, failures and skipped steps included.
