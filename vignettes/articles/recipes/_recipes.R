# Helpers for the Recipes pages of the website. The gallery (index.Rmd) and every recipe page source this file. The
# recipes are listed in _recipes.dcf, one record each; a new recipe is one record there, its page <id>.Rmd (copy
# _template.Rmd), its app apps/<id>.R and its picture figures/<id>.png (`Rscript tools/make-figures.R recipes`).
# Files that start with "_" are not built as pages.

recipes <- function() {
  as.data.frame(read.dcf("_recipes.dcf"), stringsAsFactors = FALSE)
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
  htmltools::p(
    class = "recipe-needs",
    paste(
      "Needs hovercraft",
      recipe(id)$needs,
      "or later. The picture shows the look of the development version; an older version looks different."
    )
  )
}

# The app as the reader copies it: the same file tools/make-figures.R runs for the picture.
recipe_code <- function(id) {
  readLines(file.path("apps", paste0(id, ".R")))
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
  categories <- unique(all$category)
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
      `data-search` = tolower(paste(r$title, r$category, r$summary, r$tags)),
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
        htmltools::p(class = "recipe-category", r$category),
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
