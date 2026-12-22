# HTML the app author marks: a tag, a tag list or `htmltools::HTML()` text. It goes to the engine as one `html` block,
# drawn with the look of a text, title or badge block (`as`). R renders the tags to a string with
# htmltools::renderTags() and keeps their dependencies beside the block, as an attribute that never reaches the JSON
# (blocks_plain() keeps only the names). Whoever puts the template on the page takes the dependencies from there:
# tip_on() and tip_define() attach them, tip_table() adds them to the widget, and tip_update() sends them.
#
# The engine fills `{{ field }}` placeholders in the text of the HTML only, as text; attributes and the text of the
# elements in `unfilled_in` (script, style ...) are never filled. R reads the fields from the same text runs.

# Is `x` HTML the app author marked, rather than words?
is_html <- function(x) {
  inherits(x, c("shiny.tag", "shiny.tag.list", "html"))
}

# Is `x` HTML that draws nothing (`HTML("")`, an empty tag list)? It counts as no words, as `""` does.
html_empty <- function(x) {
  is_html(x) && !nzchar(trimws(as.character(htmltools::renderTags(x)$html)))
}

# One tag of HTML: a `<` followed by a letter, `/`, `!` or `?` (a bare `<` is text, as the browser reads it), with its
# quoted attribute values read whole (a `>` inside quotes does not end it).
html_tag_pattern <- "<(?=[A-Za-z/!?])(?:[^>\"']|\"[^\"]*\"|'[^']*')*>"

# Character references the browser reads in text: numeric ones, and the named ones htmltools writes and authors use
# most. A rarer named reference stays as written, in R's reading only (the page reads it).
html_entities <- c(
  amp = "&",
  lt = "<",
  gt = ">",
  quot = "\"",
  apos = "'",
  nbsp = "\u00a0",
  mdash = "\u2014",
  ndash = "\u2013",
  hellip = "\u2026",
  lsquo = "\u2018",
  rsquo = "\u2019",
  ldquo = "\u201c",
  rdquo = "\u201d",
  copy = "\u00a9",
  reg = "\u00ae",
  trade = "\u2122",
  times = "\u00d7",
  middot = "\u00b7",
  euro = "\u20ac",
  deg = "\u00b0"
)

# `text` with its character references read, as the engine sees a text node.
html_decode <- function(text) {
  hits <- gregexpr("&(#[0-9]+|#[xX][0-9a-fA-F]+|[A-Za-z]+);", text, perl = TRUE)
  regmatches(text, hits) <- lapply(regmatches(text, hits), function(refs) {
    vapply(
      refs,
      function(ref) {
        body <- substr(ref, 2L, nchar(ref) - 1L)
        if (startsWith(body, "#")) {
          code <- if (grepl("^#[xX]", body)) strtoi(substring(body, 3L), 16L) else strtoi(substring(body, 2L), 10L)
          # A reference to no character (a surrogate, past U+10FFFF) stays as written.
          out <- if (is.na(code) || code <= 0L) NA_character_ else intToUtf8(code)
          return(if (is.na(out)) ref else out)
        }
        if (body %in% names(html_entities)) html_entities[[body]] else ref
      },
      ""
    )
  })
  text
}

# `html` without its comments and the elements the engine never fills (script, style, textarea ...).
html_without_unfilled <- function(html) {
  html <- gsub("<!--.*?-->", " ", html, perl = TRUE)
  for (element in unlist(engine_rules()$blocks$html$unfilled_in)) {
    html <- gsub(sprintf("(?is)<%1$s\\b[^>]*>.*?</%1$s\\s*>", element), " ", html, perl = TRUE)
  }
  html
}

# The html block for `x`, in the look of the block `as` ("text", "title" or "badge"; a badge takes `tone`, a text
# `size`). `what` names the text in messages.
html_block <- function(x, as = "text", tone = NULL, size = NULL, what = "The HTML", call = rlang::caller_env()) {
  rendered <- htmltools::renderTags(x)
  html <- as.character(rendered$html)
  if (nzchar(trimws(as.character(rendered$head)))) {
    hc_warn(
      c(
        "{what} has content for the page head ({.fn tags$head} or {.fn singleton} in it), which a tip does not hold.",
        i = "Put it in the page UI, or give it to the tags as an {.fn htmltools::htmlDependency}."
      ),
      class = "hc_warning_html",
      call = call
    )
  }
  for (run in html_text_runs(html)) {
    check_text(run, what, call = call)
  }
  html_warn_attributes(html, what, call)
  block <- new_block("html", html = html, as = as, tone = tone, size = size)
  attr(block, "dependencies") <- rendered$dependencies
  block
}

# The block made from a plain list, `list(type = "html", html = "...", as = "title")`.
html_from_list <- function(html, as = "text", tone = NULL, size = NULL, call = rlang::caller_env()) {
  arg_string(html, "html", min_chars = 0L, call = call)
  check_argument(
    checkmate::check_choice(as, html_looks()),
    "as",
    paste0("Give one of ", paste0("\"", html_looks(), "\"", collapse = ", "), "."),
    call
  )
  check_text_size(size, call = call)
  if (!is.null(size) && !identical(as, "text")) {
    hc_abort(
      c(
        "{.arg size} goes with {.code as = \"text\"} only.",
        i = "Take {.arg size} out, or set {.code as = \"text\"}."
      ),
      class = "hc_error_argument",
      call = call
    )
  }
  if (identical(as, "badge")) {
    return(tip_badge(htmltools::HTML(html), status = tone))
  }
  if (!is.null(tone)) {
    hc_abort(
      c(
        "{.arg tone} goes with {.code as = \"badge\"} only.",
        i = "Take {.arg tone} out, or set {.code as = \"badge\"}."
      ),
      class = "hc_error_argument",
      call = call
    )
  }
  html_block(htmltools::HTML(html), as = as, size = size, what = "The HTML of the html block", call = call)
}

# The looks an html block can take, from the engine's schema.
html_looks <- function() {
  unlist(engine_rules()$blocks$html$fields$as$values)
}

# The text between the tags of `html`, where the engine fills placeholders, with its character references read:
# comments and the content of the elements the engine never fills (script, style, textarea ...) are left out.
html_text_runs <- function(html) {
  runs <- strsplit(html_without_unfilled(html), html_tag_pattern, perl = TRUE)[[1]]
  html_decode(runs[nzchar(trimws(runs))])
}

# A placeholder written inside a tag's attributes is not filled: say so once per block.
html_warn_attributes <- function(html, what, call) {
  html <- html_without_unfilled(html)
  tags <- regmatches(html, gregexpr(html_tag_pattern, html, perl = TRUE))[[1]]
  if (any(grepl("{{", tags, fixed = TRUE))) {
    hc_warn(
      c(
        "{what} has a placeholder inside an attribute, which is not filled: it stays as written.",
        i = "Placeholders are filled in the text between the tags only, as text."
      ),
      class = "hc_warning_html",
      call = call
    )
  }
  invisible()
}

# Every dependency the html blocks of these templates hold, once each.
html_dependencies <- function(templates) {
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
html_web_dependencies <- function(deps) {
  # Only words with dependencies need shiny here: every other update works without it.
  if (!length(deps)) {
    return(list())
  }
  lapply(deps, function(dep) shiny::createWebDependency(dep))
}

# The words of a tip, as tip_on() and tip_update() take them: one string of markdown, or HTML the app author marks (a
# tag, a tag list or `HTML()` text, see R/html.R).
arg_text <- function(x, arg = "text", call = rlang::caller_env()) {
  if (is_html(x)) {
    return(invisible())
  }
  arg_string(x, arg, min_chars = 0L, null_ok = TRUE, na_ok = TRUE, call = call)
}
