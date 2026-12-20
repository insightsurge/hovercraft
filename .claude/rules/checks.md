# Checks

- **The pass mark is CRAN's:** R CMD check with 0 errors, 0 warnings and 0 notes. On top of that: style (Air, lintr,
  and Biome when there is a `biome.json`), help pages in sync with roxygen, a documented return value for every export,
  spelling, tests, coverage, a test for every new R line, a check without the `Suggests` packages, and, in CI, a secret
  scan.
- **Tools on your computer:** the R packages the checks need are listed in `.github/workflows/README.md` (when the package has CI; otherwise in
  the quality gate's own header). Air (R
  formatting) and Biome (JS and CSS, only with a `biome.json`) are separate programs, not R packages: install them from
  <https://posit-dev.github.io/air/> and <https://biomejs.dev>. When one is missing, say which and ask before
  installing it.
- **CI**, when the package has it, runs these on every pull request, one file per check in `.github/workflows/`; its `README.md` says what each
  does and how to change one.
- **Before a pull request,** run the quality gate in `full` mode ("Run the checks on your computer" in
  `.github/workflows/README.md`). It prints one PASS, FAIL or SKIP line per step. Without it, run at least
  `devtools::document()`, `devtools::test()`, `devtools::check()` and `air format .`.
- **Reading the gate:** exit 0 passed; 1 a step failed (start with the first FAIL line and its log); 2 it couldn't
  judge the package, for example a missing tool or package: name it and ask before installing anything; 3 the only
  failures passed when re-run (a probable flake): not a pass, say so. A partial run (`--steps`, `--filter`,
  `--no-coverage`) is not evidence that a pull request is ready.
- **Don't make a check pass by weakening it.** Without being asked, don't edit workflow files, their `@v` versions or
  `permissions:` blocks, `.lintr`, `air.toml` or the coverage limit, and don't add `# nolint`,
  `# nocov` or `skip()`. Explain the failure instead.
- **A new file or folder at the top level** goes in `.Rbuildignore` if it doesn't belong in the built package;
  otherwise R CMD check notes it, and a note fails.
- **Code, examples and vignettes work without the `Suggests` packages;** a job checks this. A test that needs one
  starts with `skip_if_not_installed()`: testthat skips it on CRAN anyway, but the skip line says why.
- **Secrets:** a found secret is removed and its key rotated. `gitleaks:allow` is only for a false alarm.

## The quality gate

Use launchR's quality gate (<https://launch-r.web.app/SKILL.md>), never `devtools::check()` on its own. Send its output
to a log file outside the repository and read the summary lines.

| When | Run |
| --- | --- |
| After editing roxygen, or `DESCRIPTION`'s Title or Description | `devtools::document()`, then commit `man/` and `NAMESPACE` |
| Before every commit | gate `lint` |
| Before every push | gate `fast` |
| Before a push that touches `R/` or `tests/` | gate `tests` |
| Before a pull request, and when asked whether it is ready for CRAN | gate `full` |

## The release gate

`tools/check-release.R` runs by hand before any release (`Rscript tools/check-release.R`). It is not a test, so the
normal tests never skip. It fails while the engine was not copied from its `main` branch, the engine checkout in
`ENGINE_DIR` has changes on `origin/main` since `engine.json`'s commit in the files listed in `tools/engine-paths.txt`
(or lacks that commit; skipped when `ENGINE_DIR` is unset or not a checkout, printed again right before the final
line), a vendored file does not match `engine.json`, public text names the engine's project, the maintainer address is a
`noreply` address, a placeholder for an open decision is left, or `URL`, `BugReports` or the pkgdown `url` is missing
or does not load.
