# HTML the app author marks: a tag, a tag list or `htmltools::HTML()` text. It goes to the engine as one `html` block,
# drawn with the look of a text, title or badge block (`as`). R renders the tags to a string with
# htmltools::renderTags() and keeps their dependencies beside the block, as an attribute that never reaches the JSON
# (tip_blocks_plain() keeps only the names). Whoever puts the template on the page takes the dependencies from there:
# tip_on() and tip_define() attach them, tip_table() adds them to the widget, and tip_update() sends them.
#
# The engine fills `{{ field }}` placeholders in the text of the HTML only, as text; attributes and the text of the
# elements in `unfilled_in` (script, style ...) are never filled. R reads the fields from the same text runs.

# Is `x` HTML the app author marked, rather than words?
tip_is_html <- function(x) {
  inherits(x, c("shiny.tag", "shiny.tag.list", "html"))
}

# Is `x` HTML that draws nothing (`HTML("")`, an empty tag list)? It counts as no words, as `""` does.
tip_html_empty <- function(x) {
  tip_is_html(x) && !nzchar(trimws(as.character(htmltools::renderTags(x)$html)))
}

# One tag of HTML, its quoted attribute values read whole (a `>` inside quotes does not end it).
tip_html_tag_pattern <- "<(?:[^>\"']|\"[^\"]*\"|'[^']*')*>"

# `html` without its comments and the elements the engine never fills (script, style, textarea ...).
tip_html_without_unfilled <- function(html) {
  html <- gsub("<!--.*?-->", " ", html, perl = TRUE)
  for (element in unlist(tip_rules()$blocks$html$unfilled_in)) {
    html <- gsub(sprintf("(?is)<%1$s\\b[^>]*>.*?</%1$s\\s*>", element), " ", html, perl = TRUE)
  }
  html
}

# The html block for `x`, in the look of the block `as` ("text", "title" or "badge"; a badge takes `tone`). `what`
# names the text in messages.
tip_html_block <- function(x, as = "text", tone = NULL, what = "The HTML", call = rlang::caller_env()) {
  rendered <- htmltools::renderTags(x)
  html <- as.character(rendered$html)
  for (run in tip_html_text_runs(html)) {
    tip_check_text(run, what, call = call)
  }
  tip_html_warn_attributes(html, what, call)
  block <- tip_block("html", html = html, as = as, tone = tone)
  attr(block, "dependencies") <- rendered$dependencies
  block
}

# The block made from a plain list, `list(type = "html", html = "...", as = "title")`.
tip_html_from_list <- function(html, as = "text", tone = NULL) {
  tip_arg_string(html, "html", min_chars = 0L)
  tip_arg(
    checkmate::check_choice(as, tip_html_looks()),
    "as",
    paste0("Give one of ", paste0("\"", tip_html_looks(), "\"", collapse = ", "), ".")
  )
  if (identical(as, "badge")) {
    return(tip_badge(htmltools::HTML(html), status = tone))
  }
  if (!is.null(tone)) {
    tip_abort(
      c(
        "{.arg tone} goes with {.code as = \"badge\"} only.",
        i = "Take {.arg tone} out, or set {.code as = \"badge\"}."
      ),
      class = "hovercraft_error_argument"
    )
  }
  tip_html_block(htmltools::HTML(html), as = as, what = "The HTML of the html block")
}

# The plain words of the HTML that an inline template of `tag` was made from, or NULL: the words its `aria-label` was
# made from, read back from the template's own dependency when the tag is tipped again.
tip_html_label_of <- function(tag) {
  template <- htmltools::tagGetAttribute(tag, tip_attributes()[["template"]])
  if (is.null(template) || !startsWith(template, "inline_")) {
    return(NULL)
  }
  name <- paste0("hovercraft-inline-", sub("^inline_", "", template))
  for (dep in htmltools::htmlDependencies(tag)) {
    if (identical(dep$name, name) && !is.null(dep$meta[["hovercraft-ops"]])) {
      ops <- jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(dep$meta[["hovercraft-ops"]])), simplifyVector = FALSE)
      blocks <- ops[[1]]$blocks
      if (length(blocks) == 1L && identical(blocks[[1]]$type, "html")) {
        return(tip_html_plain(blocks[[1]]$html))
      }
    }
  }
  NULL
}

# The looks an html block can take, from the engine's schema.
tip_html_looks <- function() {
  unlist(tip_rules()$blocks$html$fields$as$values)
}

# The text between the tags of `html`, where the engine fills placeholders: comments and the content of the elements
# the engine never fills (script, style, textarea ...) are left out.
tip_html_text_runs <- function(html) {
  runs <- strsplit(tip_html_without_unfilled(html), tip_html_tag_pattern, perl = TRUE)[[1]]
  runs[nzchar(trimws(runs))]
}

# A placeholder written inside a tag's attributes is not filled: say so once per block.
tip_html_warn_attributes <- function(html, what, call) {
  html <- tip_html_without_unfilled(html)
  tags <- regmatches(html, gregexpr(tip_html_tag_pattern, html, perl = TRUE))[[1]]
  if (any(grepl("{{", tags, fixed = TRUE))) {
    tip_warn(
      c(
        "{what} has a placeholder inside an attribute, which is not filled: it stays as written.",
        i = "Placeholders are filled in the text between the tags only, as text."
      ),
      class = "hovercraft_warning_html",
      call = call
    )
  }
  invisible()
}

# The plain words of `html`, for an `aria-label`: its text, entities read, white space collapsed.
tip_html_plain <- function(html) {
  text <- paste(tip_html_text_runs(html), collapse = " ")
  entities <- c("&lt;" = "<", "&gt;" = ">", "&quot;" = "\"", "&#39;" = "'", "&nbsp;" = " ", "&amp;" = "&")
  for (entity in names(entities)) {
    text <- gsub(entity, entities[[entity]], text, fixed = TRUE)
  }
  trimws(gsub("\\s+", " ", text))
}

# Every dependency the html blocks of these templates hold, once each.
tip_html_dependencies <- function(templates) {
  deps <- list()
  for (template in templates) {
    for (block in template) {
      deps <- c(deps, attr(block, "dependencies"))
    }
  }
  if (!length(deps)) {
    return(list())
  }
  htmltools::resolveDependencies(deps)
}

# Dependencies sent from the server with tip_update(), in Shiny's own form: the page loads them as the message arrives
# (inst/runtime/shiny.js, `update`).
tip_html_web_dependencies <- function(deps) {
  lapply(deps, shiny::createWebDependency)
}
