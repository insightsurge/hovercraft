# The core files: what every feature file may use, and what therefore calls no feature file (#498).
core_files <- c("abort.R", "arguments.R", "contract.R", "json.R", "runtime.R", "state.R")

# The names a piece of code uses: its symbols, and the functions cli calls from inside a string, such as "{f()}".
names_used <- function(code) {
  strings <- character()
  walk <- function(x) {
    if (is.character(x)) {
      strings <<- c(strings, x)
    } else if (is.recursive(x)) {
      for (part in as.list(x)) {
        if (!missing(part)) walk(part)
      }
    }
  }
  walk(code)
  glued <- unlist(regmatches(strings, gregexpr("\\{[^{}]*?[A-Za-z0-9_.]+\\(", strings)))
  unique(c(all.names(code), sub("^.*[^A-Za-z0-9_.]", "", sub("\\($", "", glued))))
}

describe("the core files", {
  it("call only each other, so a feature file can use them without a loop", {
    dir <- testthat::test_path("..", "..", "R")
    skip_if_not(dir.exists(dir), "the sources are not beside an installed package's tests")
    defined <- unlist(
      lapply(list.files(dir, full.names = TRUE), function(path) {
        found <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")), as.list(parse(path)))
        stats::setNames(found, rep(basename(path), length(found)))
      }),
      recursive = FALSE
    )
    files <- names(defined)
    names <- vapply(defined, function(e) paste(deparse(e[[2]]), collapse = ""), "")
    expect_true(all(core_files %in% files))
    outside <- names[!files %in% core_files]
    up <- unlist(lapply(which(files %in% core_files), function(i) {
      used <- intersect(names_used(defined[[i]][[3]]), outside)
      if (length(used)) paste0(files[[i]], ": ", names[[i]], "() uses ", used)
    }))
    expect_identical(as.character(up), character())
  })
})
