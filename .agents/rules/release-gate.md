---
description: "Read before a release, and before changing tools/check-release.R or DESCRIPTION"
trigger: model_decision
paths:
  - "tools/check-release.R"
  - "DESCRIPTION"
---

# The release gate

`tools/check-release.R` runs by hand before any release (`Rscript tools/check-release.R`). It is not a test, so the
normal tests never skip. It fails while the engine was not copied from its `main` branch, the engine checkout in
`ENGINE_DIR` has changes on `origin/main` since `engine.json`'s commit in the files listed in `tools/engine-paths.txt`
(or lacks that commit; skipped when `ENGINE_DIR` is unset or not a checkout, printed again right before the final
line), a vendored file does not match `engine.json`, public text names the engine's project, the maintainer address is a
`noreply` address, a placeholder for an open decision is left, or `URL`, `BugReports` or the pkgdown `url` is missing
or does not load.
