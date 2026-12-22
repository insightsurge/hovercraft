# The website's Recipes (vignettes/articles/recipes/): the list the gallery is built from, the pages, the apps, the
# pictures and the picture script must agree. The folder is website only and not in the built package, so this skips
# where it is absent (R CMD check) and on CRAN.

recipe_fields <- c("id", "title", "category", "tags", "summary", "needs", "book", "alt", "live")

# The R code of an app file: the whole file, or the R chunks of a document to knit (.Rmd).
app_code <- function(file) {
  lines <- readLines(file)
  if (!grepl("\\.Rmd$", file)) {
    return(lines)
  }
  starts <- grep("^```\\{r[ ,}]", lines)
  ends <- grep("^```\\s*$", lines)
  unlist(lapply(starts, function(s) {
    e <- ends[ends > s][1]
    if (is.na(e) || e == s + 1L) character() else lines[(s + 1L):(e - 1L)]
  }))
}

# Every way the folder `dir` can disagree with itself, as sentences; `script` is the picture script and `sections` the
# book's section ids. No problem is character(0).
recipe_problems <- function(dir, script, sections) {
  list_file <- file.path(dir, "_recipes.dcf")
  if (!file.exists(list_file)) {
    return("no _recipes.dcf")
  }
  all <- as.data.frame(read.dcf(list_file), stringsAsFactors = FALSE)
  # The gallery's categories, from the helpers the pages use
  helpers <- new.env()
  sys.source(file.path(dir, "_recipes.R"), envir = helpers)
  recipe_categories <- helpers$recipe_categories
  problems <- character()
  missing_fields <- setdiff(recipe_fields, names(all))
  if (length(missing_fields) > 0L) {
    problems <- c(problems, paste("no field", missing_fields))
  }
  for (i in seq_len(nrow(all))) {
    r <- as.list(all[i, ])
    id <- if (is.null(r$id) || is.na(r$id)) paste("record", i) else r$id
    empty <- names(r)[vapply(r, function(x) is.na(x) || !nzchar(trimws(x)), logical(1))]
    if (length(empty) > 0L) {
      problems <- c(problems, sprintf("%s: empty %s", id, empty))
    }
    for (file in c(paste0(id, ".Rmd"), file.path("figures", paste0(id, c(".png", "-dark.png"))))) {
      if (!file.exists(file.path(dir, file))) {
        problems <- c(problems, sprintf("%s: no %s", id, file))
      }
    }
    # A page with no Shiny has a document to knit, apps/_<id>.Rmd, in place of an app
    app <- helpers$recipe_app(id, dir)
    if (!file.exists(app)) {
      problems <- c(problems, sprintf("%s: no apps/%s.R", id, id))
    } else if (inherits(try(parse(text = app_code(app)), silent = TRUE), "try-error")) {
      problems <- c(problems, sprintf("%s: apps/%s does not parse", id, basename(app)))
    }
    if (!is.null(r$needs) && !is.na(r$needs) && !grepl("^[0-9]+\\.[0-9]+\\.[0-9]+$", r$needs)) {
      problems <- c(problems, sprintf("%s: needs '%s' is not a version", id, r$needs))
    }
    if (!is.null(r$category) && !is.na(r$category) && !r$category %in% recipe_categories) {
      problems <- c(problems, sprintf("%s: category '%s' is not one of the gallery's", id, r$category))
    }
    if (!is.null(r$live) && !is.na(r$live) && !r$live %in% c("yes", "no")) {
      problems <- c(problems, sprintf("%s: live '%s' is not yes or no", id, r$live))
    }
    if (identical(r$live, "yes")) {
      problems <- c(problems, live_problems(dir, id, helpers))
    }
    if (!is.null(r$book) && !is.na(r$book) && !r$book %in% sections) {
      problems <- c(problems, sprintf("%s: book '%s' is no section of the book", id, r$book))
    }
  }
  # The recipes part of the picture script: `recipes <- list(...)`, one entry per recipe
  shot <- Filter(
    function(e) is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("recipes")),
    as.list(parse(script))
  )
  if (length(shot) != 1L) {
    return(c(problems, "no `recipes <- list(...)` in the picture script"))
  }
  shot_ids <- names(eval(shot[[1]][[3]], baseenv()))
  if (!setequal(shot_ids, all$id)) {
    problems <- c(
      problems,
      sprintf(
        "the picture script shoots %s, the list has %s",
        paste(sort(shot_ids), collapse = ", "),
        paste(sort(all$id), collapse = ", ")
      )
    )
  }
  problems
}

# What a live recipe must hold, so the tips on its page are the app's own: the app makes `demo` and builds `ui` from it,
# the page shows it with recipe_show(id), and recipe_demo(id) gives tags.
live_problems <- function(dir, id, helpers) {
  app <- file.path(dir, "apps", paste0(id, ".R"))
  lines <- tryCatch(as.list(parse(app)), error = function(e) list())
  assigned <- function(name) {
    Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name(name)), lines)
  }
  if (length(assigned("demo")) == 0L) {
    return(sprintf("%s: is live, but apps/%s.R has no `demo <- `", id, id))
  }
  problems <- character()
  ui <- assigned("ui")
  if (length(ui) == 0L || !"demo" %in% all.names(ui[[1]][[3]])) {
    problems <- c(problems, sprintf("%s: is live, but its `ui` is not built from `demo`", id))
  }
  page <- file.path(dir, paste0(id, ".Rmd"))
  if (file.exists(page) && !any(grepl("recipe_show(id)", readLines(page), fixed = TRUE))) {
    problems <- c(problems, sprintf("%s: is live, but its page does not call recipe_show(id)", id))
  }
  # The app's library(hovercraft) is a no-op here: the package under test is already loaded
  shim <- new.env(parent = globalenv())
  shim$library <- function(package, ...) {
    package <- as.character(substitute(package))
    if (package != "hovercraft") base::library(package, character.only = TRUE)
  }
  demo <- tryCatch(
    withr::with_dir(dir, helpers$recipe_demo(id, parent = shim)),
    error = function(e) NULL
  )
  if (!inherits(demo, c("shiny.tag", "shiny.tag.list"))) {
    problems <- c(problems, sprintf("%s: is live, but recipe_demo() gives no tags", id))
  }
  problems
}

describe("the website's recipes", {
  root <- test_path("..", "..")
  dir <- file.path(root, "vignettes", "articles", "recipes")
  script <- file.path(root, "tools", "make-figures.R")

  it("agree: list, pages, apps, pictures, versions, book sections, live tips and the picture script", {
    skip_on_cran()
    skip_if_not(dir.exists(dir), "vignettes/articles is not here (it is left out of the built package)")
    # A live recipe's `demo` may define a template
    reset_templates()
    withr::defer(reset_templates())
    expect_identical(recipe_problems(dir, script, book_section_ids()), character())
  })

  it("names what is wrong when a field, a file or a picture is missing", {
    skip_on_cran()
    skip_if_not(dir.exists(dir), "vignettes/articles is not here (it is left out of the built package)")
    reset_templates()
    withr::defer(reset_templates())
    copy <- withr::local_tempdir()
    file.copy(dir, copy, recursive = TRUE)
    broken <- file.path(copy, "recipes")
    all <- read.dcf(file.path(broken, "_recipes.dcf"))
    set <- function(id, field, value) all[all[, "id"] == id, field] <<- value
    set("form", "needs", "soon")
    set("form", "book", "no_such_section")
    file.remove(file.path(broken, "figures", "form-dark.png"))
    set("live-chart", "summary", "")
    set("live-chart", "live", "yes")
    set("from-server", "category", "Odds and ends")
    writeLines("library(shiny", file.path(broken, "apps", "from-server.R"))
    set("approve-row", "live", "maybe")
    # A live recipe whose demo is no tags, whose ui does not use it, and whose page does not show it
    writeLines(
      c(
        "library(shiny)",
        "demo <- NULL",
        "ui <- bslib::page_fluid()",
        "server <- function(input, output) {}",
        "shinyApp(ui, server)"
      ),
      file.path(broken, "apps", "disabled.R")
    )
    page <- file.path(broken, "disabled.Rmd")
    writeLines(sub("recipe_show(id)", "NULL", readLines(page), fixed = TRUE), page)
    write.dcf(all[, setdiff(colnames(all), "alt")], file.path(broken, "_recipes.dcf"))
    problems <- recipe_problems(broken, script, book_section_ids())
    expected <- c(
      "no field alt",
      "form: needs 'soon' is not a version",
      "form: book 'no_such_section' is no section of the book",
      "form: no figures/form-dark.png",
      "live-chart: empty summary",
      "live-chart: is live, but apps/live-chart.R has no `demo <- `",
      "from-server: apps/from-server.R does not parse",
      "from-server: category 'Odds and ends' is not one of the gallery's",
      "approve-row: live 'maybe' is not yes or no",
      "disabled: is live, but its `ui` is not built from `demo`",
      "disabled: is live, but its page does not call recipe_show(id)",
      "disabled: is live, but recipe_demo() gives no tags"
    )
    expect_identical(setdiff(expected, problems), character())
    one <- withr::local_tempfile(fileext = ".R")
    writeLines("recipes <- list(form = list())", one)
    expect_match(
      recipe_problems(broken, one, book_section_ids()),
      "the picture script shoots form, the list has",
      all = FALSE
    )
    file.remove(file.path(broken, "_recipes.dcf"))
    expect_identical(recipe_problems(broken, script, book_section_ids()), "no _recipes.dcf")
  })

  it("reads the R chunks of a document to knit, the app of a page with no Shiny", {
    skip_on_cran()
    skip_if_not(dir.exists(dir), "vignettes/articles is not here (it is left out of the built package)")
    reset_templates()
    withr::defer(reset_templates())
    copy <- withr::local_tempdir()
    file.copy(dir, copy, recursive = TRUE)
    broken <- file.path(copy, "recipes")
    page <- file.path(broken, "apps", "_static-page.Rmd")
    expect_true(file.exists(page))
    # Words outside the chunks are not code, even when they look like it
    writeLines(c("---", "title: x", "---", "", "Words, not code: library(", "", "```{r}", "p(\"a\")", "```"), page)
    expect_false(any(grepl("static-page:", recipe_problems(broken, script, book_section_ids()), fixed = TRUE)))
    writeLines(c("---", "title: x", "---", "", "Words, not code: library(", "", "```{r}", "p(\"a\"", "```"), page)
    expect_match(
      recipe_problems(broken, script, book_section_ids()),
      "static-page: apps/_static-page.Rmd does not parse",
      all = FALSE,
      fixed = TRUE
    )
    file.remove(page)
    expect_match(
      recipe_problems(broken, script, book_section_ids()),
      "static-page: no apps/static-page.R",
      all = FALSE,
      fixed = TRUE
    )
  })
})
