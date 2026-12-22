# Helpers for the Recipes pages of the website. The gallery (index.Rmd) and every recipe page source this file. The
# recipes are listed in _recipes.dcf, one record each; a new recipe is one record there, its page <id>.Rmd (copy
# _template.Rmd), its app apps/<id>.R (or apps/_<id>.Rmd, a document to knit, for a page with no Shiny) and its
# picture figures/<id>.png (`Rscript tools/make-figures.R recipes`). Files that start with "_" are not built as pages.

# The categories in the order the gallery shows them; a recipe's category must be one of them.
recipe_categories <- c("Looks", "Content and templates", "Behaviour", "Server-side updates", "Tables", "Static pages")

# The recipes, by category, and in the list's order within one.
recipes <- function() {
  all <- as.data.frame(read.dcf("_recipes.dcf"), stringsAsFactors = FALSE)
  all[order(match(all$category, recipe_categories)), , drop = FALSE]
}

recipe <- function(id) {
  all <- recipes()
  found <- all[all$id == id, ]
  if (nrow(found) != 1L) {
    stop("No recipe '", id, "' in _recipes.dcf")
  }
  as.list(found)
}

# The line that says which version a recipe needs, and that the picture shows the look of today.
recipe_needs <- function(id) {
  r <- recipe(id)
  shown <- if (identical(r$live, "yes")) "The tips and pictures here show" else "The pictures here show"
  htmltools::p(
    class = "recipe-needs",
    paste0(
      "Needs hovercraft ",
      r$needs,
      " or later. ",
      shown,
      " the look of the development version; an older version looks different."
    )
  )
}

# What the recipe shows: its real tips, built here from the app's own `demo` tags, when the recipe is `live`; otherwise
# its pictures, one for each mode of the site (extra.css shows the one that matches). A live recipe needs no server, so
# its app keeps the tags with tips in `demo` and its page is `bslib::page_fluid(demo)`.
recipe_show <- function(id) {
  r <- recipe(id)
  if (identical(r$live, "yes")) {
    return(htmltools::div(
      class = "recipe-live",
      htmltools::p(class = "recipe-live-label", "The app's own tips, on this page:"),
      recipe_demo(id)
    ))
  }
  htmltools::div(
    class = "recipe-pictures",
    lapply(c("", "-dark"), function(suffix) {
      htmltools::tags$img(
        class = if (nzchar(suffix)) "recipe-dark" else "recipe-light",
        src = file.path("figures", paste0(id, suffix, ".png")),
        alt = r$alt
      )
    })
  )
}

# The app's `demo`: the app file is run line by line up to the line that makes `demo`, so `ui`, `server` and the last
# line, `shinyApp(ui, server)`, which a page without a server cannot run, are not. It stops when the file does not end
# in that call or makes no `demo`, or `demo` is no tags. `parent` is where the app's names are looked up.
recipe_demo <- function(id, parent = globalenv()) {
  file <- file.path("apps", paste0(id, ".R"))
  lines <- parse(file)
  last <- lines[[length(lines)]]
  if (!is.call(last) || !identical(last[[1]], as.name("shinyApp"))) {
    stop(file, " does not end in shinyApp(ui, server)")
  }
  makes_demo <- vapply(
    lines,
    function(line) is.call(line) && identical(line[[1]], as.name("<-")) && identical(line[[2]], as.name("demo")),
    logical(1)
  )
  if (!any(makes_demo)) {
    stop(file, " makes no `demo`")
  }
  env <- new.env(parent = parent)
  for (line in lines[seq_len(which(makes_demo)[[1]])]) {
    eval(line, env)
  }
  if (!inherits(env$demo, c("shiny.tag", "shiny.tag.list"))) {
    stop(file, ": `demo` is not tags")
  }
  env$demo
}

# The app's file: apps/<id>.R, or apps/_<id>.Rmd for a recipe about a page with no Shiny (a document to knit; the "_"
# keeps pkgdown from building it as a page of the site).
recipe_app <- function(id, dir = ".") {
  rmd <- file.path(dir, "apps", paste0("_", id, ".Rmd"))
  if (file.exists(rmd)) rmd else file.path(dir, "apps", paste0(id, ".R"))
}

# The app as the reader copies it: the same file tools/make-figures.R runs for the picture.
recipe_code <- function(id) {
  readLines(recipe_app(id))
}

# Where the book shows the same feature, live.
recipe_book <- function(id) {
  call <- sprintf("hovercraft::hovercraft_book(section = \"%s\")", recipe(id)$book)
  htmltools::HTML(as.character(htmltools::tagList(
    "The book shows this feature live, with every choice it has: run ",
    htmltools::code(call),
    "."
  )))
}

# The gallery: a search box, a chip per category, and a card per recipe. pkgdown/extra.js does the filtering.
recipe_gallery <- function() {
  all <- recipes()
  categories <- intersect(recipe_categories, all$category)
  chip <- function(label, value, pressed = FALSE) {
    htmltools::tags$button(
      type = "button",
      class = "recipe-chip",
      `data-category` = value,
      `aria-pressed` = if (pressed) "true" else "false",
      label
    )
  }
  card <- function(r) {
    htmltools::tags$li(
      class = "recipe-card",
      `data-category` = r$category,
      `data-search` = tolower(paste(r$title, r$category, r$summary, r$tags, if (identical(r$live, "yes")) "live")),
      # A picture for each mode of the site; extra.css shows the one that matches, and the browser loads only that one
      lapply(c(light = "", dark = "-dark"), function(suffix) {
        htmltools::tags$img(
          class = if (nzchar(suffix)) "recipe-dark" else "recipe-light",
          src = file.path("figures", paste0(r$id, suffix, ".png")),
          alt = r$alt,
          loading = "lazy"
        )
      }),
      htmltools::div(
        class = "recipe-card-body",
        htmltools::p(
          class = "recipe-category",
          r$category,
          if (identical(r$live, "yes")) htmltools::span(class = "recipe-live-mark", "Live")
        ),
        htmltools::h2(htmltools::a(class = "stretched-link", href = paste0(r$id, ".html"), r$title)),
        htmltools::p(r$summary),
        htmltools::p(class = "recipe-needs", paste("Needs hovercraft", r$needs))
      )
    )
  }
  htmltools::div(
    class = "recipe-gallery",
    htmltools::div(
      class = "recipe-tools",
      htmltools::tags$input(
        type = "search",
        id = "recipe-search",
        class = "form-control",
        placeholder = "Search the recipes",
        `aria-label` = "Search the recipes",
        `aria-controls` = "recipe-list"
      ),
      htmltools::div(
        class = "recipe-chips",
        role = "group",
        `aria-label` = "Category",
        chip("All", "", pressed = TRUE),
        lapply(categories, function(x) chip(x, x))
      )
    ),
    htmltools::p(class = "recipe-count", role = "status", sprintf("%d recipes", nrow(all))),
    htmltools::tags$ul(
      id = "recipe-list",
      class = "recipe-grid",
      # The grid's list-style: none makes some screen readers drop the list, so say it is one
      role = "list",
      lapply(split(all, seq_len(nrow(all))), function(r) card(as.list(r)))
    ),
    htmltools::p(class = "recipe-none", hidden = NA, "No recipe matches. Clear the search or pick All.")
  )
}
