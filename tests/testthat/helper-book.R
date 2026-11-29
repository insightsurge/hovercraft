# The book's files and what their code uses, for test-book.R and test-book-extended.R.

# The book's files, loaded as Shiny loads them: every file in R/, in order, into one environment.
load_book <- function() {
  folder <- system.file("book", package = "hovercraft")
  env <- new.env(parent = globalenv())
  for (file in sort(list.files(file.path(folder, "R"), pattern = "[.]R$", full.names = TRUE))) {
    sys.source(file, envir = env)
  }
  env
}

# A section's own function, such as `plate_pins_ui` or `pins_steps`, found by its id.
section_get <- function(book, id, pattern) get(sprintf(pattern, id), envir = book)

# The choices a section offers, from its own UI: list(input id = its values), one entry per choice set.
section_choices <- function(book, id) {
  ui <- section_get(book, id, "plate_%s_ui")
  html <- as.character(htmltools::renderTags(if (length(formals(ui))) ui(list()) else ui())$html)
  sets <- regmatches(
    html,
    gregexpr("<fieldset id=\"[^\"]+\" class=\"choice shiny-input-radiogroup\"[^>]*>.*?</fieldset>", html)
  )
  sets <- sets[[1]]
  stats::setNames(
    lapply(sets, function(set) {
      sub("value=\"([^\"]*)\"", "\\1", regmatches(set, gregexpr("value=\"[^\"]*\"", set))[[1]])
    }),
    sub("^<fieldset id=\"([^\"]+)\".*$", "\\1", sets)
  )
}

# The exports and arguments a piece of R code uses, as "fn" and "fn(arg)". Each call to an export is matched to the
# function itself, so an argument given by position (`tip_on(tag, "words")`) counts as well as one given by name. A
# name in the `...` of a function in `content` (tip_define(ticket = ...)) is content, not an argument, and is left out.
code_uses <- function(text, content = character()) {
  exports <- getNamespaceExports("hovercraft")
  found <- character()
  walk <- function(x) {
    if (!is.call(x)) {
      return(invisible())
    }
    head <- x[[1]]
    name <- if (is.symbol(head)) {
      as.character(head)
    } else if (is.call(head) && identical(head[[1]], as.name("::")) && identical(deparse(head[[2]]), "hovercraft")) {
      as.character(head[[3]])
    } else {
      ""
    }
    if (name %in% exports) {
      # Code that passes `...` on can't be matched; its named arguments still count.
      matched <- tryCatch(
        as.list(match.call(getExportedValue("hovercraft", name), x, expand.dots = FALSE))[-1],
        error = function(e) as.list(x)[-1]
      )
      dots <- if (!name %in% content) names(matched[["..."]])
      args <- setdiff(c(names(matched), dots), c("", "..."))
      found <<- c(found, name, if (length(args)) paste0(name, "(", args, ")"))
    }
    # The head too, for a call such as `(function(x) tip_on(x))(1)`.
    lapply(as.list(x), function(part) if (!missing(part)) walk(part))
    invisible()
  }
  for (expr in parse(text = text, keep.source = FALSE)) {
    walk(expr)
  }
  unique(found)
}
