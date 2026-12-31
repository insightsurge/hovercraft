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
    # An installed package has an `R/` too, with its code in a database: the source files are what the test needs.
    skip_if_not(file.exists(file.path(dir, "abort.R")), "the sources are not beside an installed package's tests")
    defined <- unlist(
      lapply(list.files(dir, pattern = "[.]R$", full.names = TRUE), function(path) {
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

# Every `hc` name a script or a style sheet writes, its comments left out. A name reached through `dataset` counts as the
# attribute it is: `dataset.hcOutput` and `dataset['hcOutput']` are `data-hc-output`.
names_written <- function(path, prefix) {
  text <- paste(readLines(path, warn = FALSE), collapse = "\n")
  text <- gsub("(?s)/\\*.*?\\*/", " ", text, perl = TRUE)
  if (grepl("\\.js$", path)) {
    text <- gsub("(?m)^\\s*//.*$|(?<=[;{}),]) +//.*$", "", text, perl = TRUE)
  }
  pattern <- paste0(
    "(?<![A-Za-z0-9_-])(data-",
    prefix,
    "-[a-z0-9-]*|--",
    prefix,
    "-[a-z0-9-]*|",
    prefix,
    "-[a-z0-9][A-Za-z0-9_-]*|",
    prefix,
    ":[a-z-]+)"
  )
  key <- paste0("\\bdataset(?:\\??\\.|(?:\\?\\.)?\\[\\s*[\"'`])\\K", prefix, "[A-Z][A-Za-z0-9]*")
  keys <- unlist(regmatches(text, gregexpr(key, text, perl = TRUE)))
  unique(c(
    unlist(regmatches(text, gregexpr(pattern, text, perl = TRUE))),
    if (length(keys)) paste0("data-", gsub("([A-Z])", "-\\L\\1", keys, perl = TRUE))
  ))
}

describe("names_written()", {
  it("reads a name written through dataset as its attribute, and leaves other keys and comments out", {
    path <- withr::local_tempfile(fileext = ".js")
    writeLines(
      c(
        "root.dataset.hcOutput = id; // dataset.hcComment",
        "el?.dataset?.hcMoreRoom; el.dataset['hcTwoWords'] = 1;",
        "slot.dataset.state = 'x'; const hcOther = el.dataset.hchild;"
      ),
      path
    )
    expect_setequal(names_written(path, "hc"), c("data-hc-output", "data-hc-more-room", "data-hc-two-words"))
  })
})

describe("inst/layers.json", {
  prefix <- engine_names()$prefix
  listed <- lapply(layer_lists()[names(layer_lists()) != "about"], function(layer) {
    gsub("{p}", prefix, unlist(c(layer$names, layer$also), use.names = FALSE), fixed = TRUE)
  })
  sheets <- function(dir) list.files(dir, pattern = "\\.(js|css)$", full.names = TRUE)
  # The engine's own names, which the layers read and tip.json lists.
  engine <- unique(unlist(lapply(
    c(sheets(engine_path("www")), engine_path(c("tip.json", "engine.json"))),
    names_written,
    prefix = prefix
  )))

  # What R reads, of every layer: one layer's script may use another's, such as the runtime reading the pin's config.
  read_by_r <- unique(unlist(lapply(names(listed), function(layer) {
    gsub("{p}", prefix, unlist(layer_lists()[[layer]]$names, use.names = FALSE), fixed = TRUE)
  })))

  it("lists every name a layer's script or style sheet writes that the engine does not (#498)", {
    for (layer in names(listed)) {
      files <- sheets(system.file(layer, package = "hovercraft"))
      expect_gt(length(files), 0L)
      written <- unique(unlist(lapply(files, names_written, prefix = prefix)))
      expect_identical(setdiff(written, c(listed[[layer]], read_by_r, engine)), character(), info = layer)
    }
  })

  it("has a list for every folder of inst/ that holds a script or a style sheet", {
    folders <- list.dirs(system.file(package = "hovercraft"), recursive = FALSE)
    holding <- basename(folders[lengths(lapply(folders, sheets)) > 0L])
    # "html" is R's own: an installed package has one, with the style sheet of its help pages.
    expect_identical(setdiff(holding, c(names(listed), "engine", "book", "html")), character())
  })

  it("has each layer's script read the config that R names for it", {
    for (layer in names(listed)) {
      keys <- intersect(c("config", "ops", "ops_attribute"), names(layer_lists()[[layer]]$names))
      scripts <- list.files(system.file(layer, package = "hovercraft"), pattern = "\\.js$", full.names = TRUE)
      written <- unlist(lapply(scripts, names_written, prefix = prefix))
      read <- vapply(keys, function(key) layer_name(layer, key), "", USE.NAMES = FALSE)
      expect_identical(setdiff(read, written), character(), info = layer)
    }
  })

  it("has R type none of the names it lists as written only in scripts and style sheets", {
    dir <- testthat::test_path("..", "..", "R")
    # An installed package has an `R/` too, with its code in a database: the source files are what the test needs.
    skip_if_not(file.exists(file.path(dir, "abort.R")), "the sources are not beside an installed package's tests")
    also <- gsub(
      "{p}",
      prefix,
      unlist(lapply(names(listed), function(layer) layer_lists()[[layer]]$also)),
      fixed = TRUE
    )
    typed <- unlist(lapply(list.files(dir, pattern = "[.]R$", full.names = TRUE), function(path) {
      tokens <- utils::getParseData(parse(path, keep.source = TRUE))
      gsub("^[\"'`]|[\"'`]$", "", tokens$text[tokens$token %in% c("STR_CONST", "SYMBOL_SUB", "SYMBOL")])
    }))
    expect_identical(intersect(typed, also), character())
  })

  it("gives R a name by its key, and stops on a key it does not list", {
    expect_identical(layer_name("more", "held"), paste0("data-", prefix, "-more-held"))
    expect_error(layer_name("more", "nope"))
  })
})
