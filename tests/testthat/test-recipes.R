# The website's Recipes (vignettes/articles/recipes/): the list the gallery is built from, the pages, the apps, the
# pictures and the picture script must agree. The folder is website only and not in the built package, so this skips
# where it is absent (R CMD check) and on CRAN.

recipe_fields <- c("id", "title", "category", "tags", "summary", "needs", "book", "alt", "live")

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
    app <- file.path(dir, "apps", paste0(id, ".R"))
    if (!file.exists(app)) {
      problems <- c(problems, sprintf("%s: no apps/%s.R", id, id))
    } else if (inherits(try(parse(app), silent = TRUE), "try-error")) {
      problems <- c(problems, sprintf("%s: apps/%s.R does not parse", id, id))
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
    if (identical(r$live, "yes") && file.exists(app) && !any(grepl("^demo <- ", readLines(app)))) {
      problems <- c(problems, sprintf("%s: is live, but apps/%s.R has no `demo <- `", id, id))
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

describe("the website's recipes", {
  root <- test_path("..", "..")
  dir <- file.path(root, "vignettes", "articles", "recipes")
  script <- file.path(root, "tools", "make-figures.R")

  it("agree: list, pages, apps, pictures, versions, book sections and the picture script", {
    skip_on_cran()
    skip_if_not(dir.exists(dir), "vignettes/articles is not here (it is left out of the built package)")
    expect_identical(recipe_problems(dir, script, book_section_ids()), character())
  })

  it("names what is wrong when a field, a file or a picture is missing", {
    skip_on_cran()
    skip_if_not(dir.exists(dir), "vignettes/articles is not here (it is left out of the built package)")
    copy <- withr::local_tempdir()
    file.copy(dir, copy, recursive = TRUE)
    broken <- file.path(copy, "recipes")
    all <- read.dcf(file.path(broken, "_recipes.dcf"))
    first <- all[1, "id"]
    all[1, "needs"] <- "soon"
    all[1, "book"] <- "no_such_section"
    all[2, "summary"] <- ""
    all[3, "category"] <- "Odds and ends"
    all[4, "live"] <- "maybe"
    writeLines("library(shiny)", file.path(broken, "apps", "approve-row.R"))
    all[all[, "id"] == "approve-row", "live"] <- "yes"
    write.dcf(all[, setdiff(colnames(all), "alt")], file.path(broken, "_recipes.dcf"))
    file.remove(file.path(broken, "figures", paste0(first, "-dark.png")))
    writeLines("library(shiny", file.path(broken, "apps", paste0(all[2, "id"], ".R")))
    problems <- recipe_problems(broken, script, book_section_ids())
    expect_true(all(
      c(
        "no field alt",
        sprintf("%s: needs 'soon' is not a version", first),
        sprintf("%s: book 'no_such_section' is no section of the book", first),
        sprintf("%s: no figures/%s-dark.png", first, first),
        sprintf("%s: empty summary", all[2, "id"]),
        sprintf("%s: apps/%s.R does not parse", all[2, "id"], all[2, "id"]),
        sprintf("%s: category 'Odds and ends' is not one of the gallery's", all[3, "id"]),
        sprintf("%s: live 'maybe' is not yes or no", all[4, "id"]),
        "approve-row: is live, but apps/approve-row.R has no `demo <- `"
      ) %in%
        problems
    ))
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
})
