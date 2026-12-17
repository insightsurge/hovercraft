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

# One tag of HTML: a `<` followed by a letter, `/`, `!` or `?` (a bare `<` is text, as the browser reads it), with its
# quoted attribute values read whole (a `>` inside quotes does not end it).
tip_html_tag_pattern <- "<(?=[A-Za-z/!?])(?:[^>\"']|\"[^\"]*\"|'[^']*')*>"

# Character references the browser reads in text: numeric ones, and the named ones htmltools writes and authors use
# most. A rarer named reference stays as written, in R's reading only (the page reads it).
tip_html_entities <- c(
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
tip_html_decode <- function(text) {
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
        if (body %in% names(tip_html_entities)) tip_html_entities[[body]] else ref
      },
      ""
    )
  })
  text
}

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
  if (nzchar(trimws(as.character(rendered$head)))) {
    tip_warn(
      c(
        "{what} has content for the page head ({.fn tags$head} or {.fn singleton} in it), which a tip does not hold.",
        i = "Put it in the page UI, or give it to the tags as an {.fn htmltools::htmlDependency}."
      ),
      class = "hovercraft_warning_html",
      call = call
    )
  }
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

# The looks an html block can take, from the engine's schema.
tip_html_looks <- function() {
  unlist(tip_rules()$blocks$html$fields$as$values)
}

# The text between the tags of `html`, where the engine fills placeholders, with its character references read:
# comments and the content of the elements the engine never fills (script, style, textarea ...) are left out.
tip_html_text_runs <- function(html) {
  runs <- strsplit(tip_html_without_unfilled(html), tip_html_tag_pattern, perl = TRUE)[[1]]
  tip_html_decode(runs[nzchar(trimws(runs))])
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
  # Only words with dependencies need shiny here: every other update works without it.
  if (!length(deps)) {
    return(list())
  }
  lapply(deps, function(dep) shiny::createWebDependency(dep))
}
