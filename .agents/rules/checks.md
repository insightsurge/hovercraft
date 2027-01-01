---
description: "The quality gate, CI and releases: what to run before a commit or a pull request"
trigger: always_on
---

# Checks

- **The pass mark is CRAN's:** R CMD check with 0 errors, 0 warnings and 0 notes. On top of that: style (Air, lintr,
  and Biome when there is a `biome.json`), help pages in sync with roxygen, a documented return value for every export,
  spelling, tests, coverage, a test for every new R line, a check without the `Suggests` packages, and, in CI, a secret
  scan.
- **Tools on your computer:** the R packages the checks need are listed in `.github/workflows/README.md`. Air (R
  formatting) and Biome (JS and CSS) are separate programs, not R packages: install them from
  <https://posit-dev.github.io/air/> and <https://biomejs.dev>. When one is missing, say which and ask before
  installing it.
- **CI** runs these on every pull request into `main`, one file per check in `.github/workflows/`; its `README.md` says
  what each does and how to change one. A pull request into a `main-*` branch gets only `full-tests`, so `fast` on your
  computer is what checks style, help pages and R CMD check there.
- **Before a pull request,** run the quality gate's `fast` mode and the test files of what changed
  (`tests --filter <name>`), and name both in the pull request ("Run the checks on your computer" in
  `.github/workflows/README.md`). CI's checks must be green before the merge. While fixing a failure, re-run only that
  step or test. Without the gate, run at least `devtools::document()`, `devtools::test()`, `devtools::check()` and
  `air format .`.
- **A whole `tests` run** is needed for a big pull request, one that bundles several merged ones, or one where CI
  doesn't run all the tests. Only `tests` and `full` fail on a new line in `R/` that no test runs. Run `full` for a
  release, and when asked whether the package is ready for CRAN.
- **Reading the gate:** exit 0 passed; 1 a step failed (start with the first FAIL line and its log); 2 it couldn't
  judge the package, for example a missing tool or package: name it and ask before installing anything; 3 the only
  failures passed when re-run (a probable flake): not a pass, say so. Of the partial runs, only `--filter` counts,
  beside `fast` as above; `--steps` and `--no-coverage` runs are not evidence that a pull request is ready.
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
| Before a pull request | gate `fast`, and `tests --filter <name>` for the test files of what changed |
| Before a big pull request, or one that bundles several merged ones | gate `tests` |
| For a release, and when asked whether it is ready for CRAN | gate `full` |
