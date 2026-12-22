# Templates: a named list of blocks a tip is drawn from. tip_template() builds one, tip_define() puts named ones on the
# page. The template names follow the engine's name rule (lower-case letters, digits and _, starting with a letter, not
# a word R reserves), read from tip.json.

# The fields a template's blocks name: the placeholders in their text, a badge's dynamic status, and the field of a
# code block.
template_fields <- function(template) {
  blocks <- engine_rules()$blocks
  out <- character()
  for (block in template) {
    spec <- blocks[[block$type]]
    if (isTRUE(spec$placeholders_in_text_only)) {
      # An html block: the engine fills the text between the tags only.
      runs <- unlist(lapply(unlist(spec$placeholders), function(field) html_text_runs(block[[field]])))
      out <- c(out, unlist(lapply(runs, function(text) parse_placeholders(text)$fields)))
      next
    }
    for (path in unlist(spec$placeholders)) {
      # "text" is a field of the block; "fields.value" is the `value` of each item in its `fields`.
      parts <- strsplit(path, ".", fixed = TRUE)[[1]]
      texts <- if (length(parts) == 1L) {
        block[[parts]]
      } else {
        vapply(block[[parts[[1]]]], function(item) item[[parts[[2]]]], "")
      }
      out <- c(out, unlist(lapply(texts, function(text) parse_placeholders(text)$fields)))
    }
    if (identical(block$type, "badge") && status_has_placeholder(block$tone)) {
      out <- c(out, parse_placeholders(block$tone)$fields)
    }
    for (key in unlist(spec$names_fields)) {
      out <- c(out, block[[key]])
    }
  }
  unique(out)
}

# The constructor of each block type this package can make. The engine may have more types (a group, a host): those wait
# for a later version.
block_makers <- function() {
  list(
    title = tip_title,
    text = tip_text,
    badge = tip_badge,
    fields = tip_fields,
    code = tip_code,
    html = html_from_list
  )
}

# Serializes a template's blocks into plain lists for the engine JSON: strips R attributes, routes dynamic-status
# badges to the package's `badge_data` block, and adds the footer group/divider when `foot` slot blocks are present.
blocks_plain <- function(template) {
  plain_one <- function(block, parent = NULL) {
    out <- unclass(block)
    attributes(out) <- list(names = names(out))
    if (identical(out$type, "badge") && status_has_placeholder(out$tone)) {
      out$type <- "badge_data"
    }
    if (!is.null(parent)) {
      out$parent <- parent
    }
    out
  }
  slots <- attr(template, "slots")
  if (is.null(slots) || !length(slots$foot)) {
    return(lapply(template, plain_one))
  }
  above <- c(slots$head, slots$body)
  out <- lapply(template[above], plain_one)
  if (length(above)) {
    out <- c(out, list(list(type = "slot_divider")))
  }
  out <- c(
    out,
    list(list(type = "group", id = "hc_foot", direction = "column", gap = "s")),
    lapply(template[slots$foot], plain_one, parent = "hc_foot")
  )
  out
}

# Is `x` an item a template leaves out: HTML with no words, no page-head content and no dependencies (`HTML("")`, an
# empty tag list)? HTML that only carries a dependency or head content is kept as a block, so the dependency reaches the
# page and the head warning fires, as with tip_text().
item_empty <- function(x) {
  if (!html_empty(x)) {
    return(FALSE)
  }
  rendered <- htmltools::renderTags(x)
  !nzchar(trimws(rendered$head)) && !length(rendered$dependencies)
}

# Is a slot or `...` only items a template leaves out: one such item, or a non-empty list of them? Then it counts as
# no blocks given.
items_empty <- function(x) {
  if (is_html(x) || inherits(x, "hc_block") || !is.list(x) || !length(x)) {
    return(item_empty(x))
  }
  all(vapply(x, item_empty, logical(1)))
}

# Converts a vector/list of slot or positional items to blocks, leaving out empty HTML (see item_empty()).
items_blocks <- function(items, where_fn, call) {
  keep <- !vapply(items, item_empty, logical(1))
  lapply(which(keep), function(i) as_block(items[[i]], where_fn(i), call))
}

# Normalizes one template slot (head, body or foot): NULL, a single block or HTML, or a list of them.
slot_blocks <- function(x, slot, call) {
  if (is.null(x)) {
    return(list())
  }
  items <- if (inherits(x, "hc_block") || is_html(x) || (is.list(x) && !is.null(x$type))) {
    list(x)
  } else if (is.list(x)) {
    unname(x)
  } else {
    hc_abort(
      c(
        "{.arg {slot}} must be a block, HTML or a list of them, not {.obj_type_friendly {x}}.",
        i = "Give a block such as {.fn tip_title}, HTML such as {.code tags$b()}, or a list of them."
      ),
      class = "hc_error_block",
      call = call
    )
  }
  items_blocks(
    items,
    function(i) if (length(items) == 1L) paste0("Slot `", slot, "`") else paste0("Slot `", slot, "`, block ", i),
    call
  )
}

# Checks a template name: plain engine name, or a Shiny ns()-prefixed module name (`mod-name`, `outer-inner-name`).
template_name_ok <- function(name, rules) {
  reserved <- unlist(rules$r_reserved)
  if (!grepl("-", name, fixed = TRUE)) {
    return(grepl(rules$pattern, name) && !name %in% reserved)
  }
  if (endsWith(name, "-") || startsWith(name, "-")) {
    return(FALSE)
  }
  parts <- strsplit(name, "-", fixed = TRUE)[[1L]]
  if (any(!nzchar(parts))) {
    return(FALSE)
  }
  prefixes <- parts[-length(parts)]
  base <- parts[[length(parts)]]
  all(grepl("^[A-Za-z0-9_]+$", prefixes)) && grepl(rules$pattern, base) && !base %in% reserved
}

# The block types the engine has and this package can make: what a message may offer.
block_types <- function(rules) intersect(names(rules$blocks), names(block_makers()))

# A block given as a plain list, `list(type = "text", text = "...")`, made through its constructor so it is checked the
# same way. `where` says which one it is, for the messages.
as_block <- function(x, where, call) {
  rules <- engine_rules()
  if (inherits(x, "hc_block")) {
    return(x)
  }
  if (is_html(x)) {
    # `where` starts a sentence elsewhere ("Slot `body`"); after "The HTML of" its first letter is lowered.
    what <- paste0("The HTML of ", tolower(substr(where, 1L, 1L)), substring(where, 2L))
    return(html_block(x, as = "text", what = what, call = call))
  }
  if (!is.list(x) || !is.character(x$type) || length(x$type) != 1L) {
    hc_abort(
      c(
        "{where} is not a block.",
        i = paste0(
          "Make one with {.fn tip_title}, {.fn tip_text}, {.fn tip_badge}, {.fn tip_fields} or {.fn tip_code}, ",
          "or give HTML such as {.code tags$b()}."
        )
      ),
      class = "hc_error_block",
      call = call
    )
  }
  if (identical(x$type, "output")) {
    unknown <- setdiff(names(x), c("type", "output", "keep_alive"))
    if (length(unknown)) {
      hc_abort(
        paste0(
          "{where} has fields an {.val output} block does not take: {.val {unknown}}. ",
          "It takes {.val {c('output', 'keep_alive')}}."
        ),
        class = "hc_error_block",
        call = call
      )
    }
    return(do.call(tip_output, x[names(x) != "type"]))
  }
  # The engine's block types that have no constructor here yet (a group, a host) wait for a later version too.
  makers <- block_makers()
  if (x$type %in% unlist(rules$blocks_later) || (x$type %in% names(rules$blocks) && is.null(makers[[x$type]]))) {
    hc_abort(
      "{where} is a {.val {x$type}} block, which comes with a later version.",
      class = "hc_error_later",
      call = call
    )
  }
  if (!x$type %in% names(rules$blocks)) {
    hc_abort(
      "{where} has the type {.val {x$type}}, which is not a block. The types are {.val {block_types(rules)}}.",
      class = "hc_error_block",
      call = call
    )
  }
  maker <- makers[[x$type]]
  known <- names(rules$blocks[[x$type]]$fields)
  # What the constructor takes now; a `fields` block's list of pairs is one engine field, `fields`.
  # A badge's `status` is the engine's `tone`.
  args <- sub("^status$", "tone", setdiff(names(formals(maker)), "call"))
  takes <- intersect(known, c(args, if (x$type == "fields") "fields"))
  unknown <- setdiff(names(x), c("type", known))
  if (length(unknown)) {
    hc_abort(
      "{where} has fields a {.val {x$type}} block does not take: {.val {unknown}}. It takes {.val {takes}}.",
      class = "hc_error_block",
      call = call
    )
  }
  # A field the engine takes but the constructor does not yet (`parent`) waits for a later version.
  later <- setdiff(intersect(names(x), known), takes)
  if (length(later)) {
    hc_abort(
      "{where} has {.val {later}}, which a {.val {x$type}} block takes in the engine but comes with a later version.",
      class = "hc_error_later",
      call = call
    )
  }
  rest <- x[names(x) != "type"]
  if (x$type == "fields") {
    rest <- stats::setNames(
      lapply(rest$fields, function(pair) pair$value),
      vapply(rest$fields, function(pair) pair$label, "")
    )
  }
  if (x$type == "badge") {
    names(rest)[names(rest) == "tone"] <- "status" # the engine's word for what R calls `status`
  }
  # An html block's constructor is internal: its errors name the function the user called.
  if (x$type == "html") {
    rest$call <- call
  }
  do.call(maker, rest)
}

#' A template: the blocks a tip is drawn from
#'
#' A template is a list of blocks, shown in order. Name it with [tip_define()] and use the name in [tip_on()], or give
#' the template itself to `template =` of [tip_on()]. A block can be made with [tip_title()] and the other block
#' functions, or written as a plain list such as `list(type = "text", text = "...")`; both are checked in the same way.
#'
#' Blocks can be given in order through `...`, or placed into the named slots `head`, `body` and `foot`. Each slot
#' takes one block, HTML, or a list mixing them; `foot` is drawn below a thin divider in muted text, suited for a source
#' line or footnote. Do not pass both positional blocks in `...` and `body`.
#'
#' HTML given directly in `...`, in a slot, or inside a slot's list (`htmltools::HTML()` text, a tag, a tag list, or
#' Shiny layout such as `fluidRow()`) is shorthand for [tip_text()] with that HTML, under the same rules (see "HTML" in
#' [tip_text()]): drawn as given, `{{ field }}` placeholders filled as text between the tags only, no scripts run, and
#' Shiny inputs not bound. Empty HTML such as `htmltools::HTML("")` or an empty tag list counts as no words and is left
#' out. Anything that is neither a block nor HTML is an error.
#'
#' @param ... One or more blocks or HTML objects in order (cannot be named; use `head`, `body` and `foot` for slots).
#' @param head Optional block, HTML, or list of blocks and HTML drawn at the top of the tip (for example a [tip_title()]
#'   and a [tip_badge()]).
#' @param body Optional block, HTML, or list of blocks and HTML drawn in the middle of the tip. Cannot be combined with
#'   `...`.
#' @param foot Optional block, HTML, or list of blocks and HTML drawn at the bottom of the tip below a subtle divider.
#'
#' @returns A template, to give to [tip_define()] or to `template =` of [tip_on()].
#' @family tooltips
#' @examples
#' tip_template(
#'   tip_title("{{ label }}"),
#'   tip_text("{{ differences | number:0 }} differences"),
#'   list(type = "badge", text = "{{ status }}")
#' )
#'
#' tip_template(
#'   head = list(tip_title("{{ label }}"), tip_badge("{{ status }}", status = "{{ tone }}")),
#'   body = tip_fields(Records = "{{ records | number:0 }}"),
#'   foot = tip_text("Source: {{ source }}")
#' )
#'
#' # HTML in a slot is short for tip_text(<the HTML>)
#' tip_template(
#'   head = tip_title("{{ label }}"),
#'   body = list(htmltools::HTML("With <b>{{ owner }}</b>."), tip_text("Since {{ opened }}"))
#' )
#' @examplesIf rlang::is_installed("shiny")
#' # Shiny layout in a slot: drawn as given, its inputs not bound
#' tip_template(
#'   head = tip_title("{{ label }}"),
#'   body = shiny::fluidRow(
#'     shiny::column(6, htmltools::tags$b("{{ owner }}")),
#'     shiny::column(6, "{{ region }}")
#'   )
#' )
#' @export
tip_template <- function(..., head = NULL, body = NULL, foot = NULL) {
  call <- rlang::current_env()
  dots <- list(...)
  dot_names <- names(dots)
  if (!is.null(dot_names) && any(nzchar(dot_names))) {
    bad <- dot_names[nzchar(dot_names)]
    known <- c("head", "body", "foot")
    hc_abort(
      c(
        "Unknown template slot{?s}: {.val {bad}}.",
        i = paste0("The slots are {.arg head}, {.arg body} and {.arg foot}.", did_you_mean(bad[[1L]], known))
      ),
      class = "hc_error_template",
      call = call
    )
  }
  # Empty HTML is no words, so it does not count as blocks given.
  has_dots <- length(dots) && !items_empty(dots)
  if (has_dots && !is.null(body) && !items_empty(body)) {
    hc_abort(
      c(
        "Blocks were given in both {.arg ...} and {.arg body}.",
        i = "Pass blocks either positionally in {.arg ...}, or in {.arg head}, {.arg body} and {.arg foot}."
      ),
      class = "hc_error_template",
      call = call
    )
  }
  use_slots <- !is.null(head) || !is.null(body) || !is.null(foot)
  if (!use_slots) {
    blocks <- items_blocks(dots, function(i) paste0("Block ", i), call)
    if (!length(blocks)) {
      hc_abort("A template needs at least one block.", class = "hc_error_template", call = call)
    }
    template_title_icon(blocks, call = call)
    return(structure(blocks, class = "hc_template"))
  }
  head_blocks <- slot_blocks(head, "head", call)
  body_blocks <- if (has_dots) {
    items_blocks(dots, function(i) paste0("Block ", i), call)
  } else {
    slot_blocks(body, "body", call)
  }
  foot_blocks <- slot_blocks(foot, "foot", call)
  blocks <- c(head_blocks, body_blocks, foot_blocks)
  if (!length(blocks)) {
    hc_abort("A template needs at least one block.", class = "hc_error_template", call = call)
  }
  template_title_icon(blocks, call = call)
  n_head <- length(head_blocks)
  n_body <- length(body_blocks)
  n_foot <- length(foot_blocks)
  slots <- list(
    head = seq_len(n_head),
    body = if (n_body) n_head + seq_len(n_body) else integer(),
    foot = if (n_foot) n_head + n_body + seq_len(n_foot) else integer()
  )
  structure(blocks, slots = slots, class = "hc_template")
}

#' @export
print.hc_template <- function(x, ...) {
  slots <- attr(x, "slots")
  if (is.null(slots)) {
    cli::cat_line("<tip template: ", paste(vapply(x, function(block) block$type, ""), collapse = ", "), ">")
  } else {
    parts <- character()
    for (slot in c("head", "body", "foot")) {
      idx <- slots[[slot]]
      if (length(idx)) {
        types <- paste(vapply(x[idx], function(block) block$type, ""), collapse = ", ")
        parts <- c(parts, paste0(slot, "(", types, ")"))
      }
    }
    cli::cat_line("<tip template: ", paste(parts, collapse = ", "), ">")
  }
  invisible(x)
}

#' Name the templates for a page
#'
#' Puts named templates on the page, so a tag can use one with `tip_on(tag, template =
#' "name")`. Put the result in the page's UI, once. Names are page-wide. A name is lower-case letters, digits and `_`,
#' starting with a letter; inside a Shiny module, prefix it with `ns()` (for example `tip_define(!!ns("row") :=
#' tip_template(...))`) so two copies of the module keep their own templates without overwriting each other. Defining
#' the same name again replaces the earlier template under it, with a warning when the blocks differ.
#'
#' The templates are also kept in R, so that [tip_on()] can check a record against them. Defined in a Shiny session (in
#' `renderUI()` or a module's server), they belong to that session: two sessions of one app may define one name with
#' different fields and each is checked against its own. Defined where the UI is built, they belong to the process and
#' every session is checked against them; a session may define the name again for itself, without a warning. A
#' `renderUI()` that is cached with `bindCache()` does not run again for the next session, so a template it defines is
#' known in R only to the session that ran it: define a template that sessions share where the UI is built.
#'
#' @param ... Templates, each with a name: `tip_define(diff = tip_template(...))`, or in a Shiny module
#'   `tip_define(!!ns("diff") := tip_template(...))`. A template may also be one block, HTML (as one block), or a
#'   list of blocks and HTML, as [tip_template()] takes them in `...`. Supports dynamic dots (`rlang::list2()`).
#'
#' @returns Tags to put in the page's UI.
#' @family tooltips
#' @examples
#' tip_define(
#'   diff = tip_template(
#'     tip_title("{{ label }}"),
#'     tip_text("{{ differences | number:0 }} differences")
#'   )
#' )
#' @export
tip_define <- function(...) {
  templates <- rlang::list2(...)
  arg_list(
    templates,
    "...",
    min.len = 1L,
    fix = "Give each template a name: {.code tip_define(name = tip_template(...))}."
  )
  rules <- engine_contract()$names
  ops <- list()
  built <- list()
  for (name in names(templates)) {
    if (!template_name_ok(name, rules)) {
      hc_abort(
        c(
          "The template name {.val {name}} is not allowed.",
          i = "Use lower-case letters, digits and {.code _}, starting with a letter (not an R keyword)."
        ),
        class = "hc_error_name"
      )
    }
    template <- templates[[name]]
    if (!inherits(template, "hc_template")) {
      # Bare HTML is one block, as in a slot; a tag or tag list is a list too, so it is checked before unpacking.
      if (!is.list(template) && !is_html(template)) {
        hc_abort(
          c(
            "{.val {name}} is not a template.",
            i = "Give {.fn tip_template}, or one block or a list of them, such as {.code tip_title()}."
          ),
          class = "hc_error_template"
        )
      }
      template <- if (is_html(template) || (is.list(template) && !is.null(template$type))) {
        tip_template(template)
      } else {
        do.call(tip_template, unname(template))
      }
    }
    built[[name]] <- template
    title_icon <- template_title_icon(template)
    body <- to_json(blocks_plain(template))
    before <- known_scope()[[name]]
    if (!is.null(before) && (!identical(before$body, body) || !identical(before$title_icon$html, title_icon$html))) {
      hc_warn(
        c(
          "The template {.val {name}} was already defined with different blocks; this one replaces it.",
          i = paste0(
            "Templates are shared by the whole page. Put a module's id in the names it defines, ",
            "such as {.val {paste0(\"<id>_\", name)}}."
          )
        ),
        class = "hc_warning_template"
      )
    }
    known_set(
      name,
      list(
        fields = template_fields(template),
        body = body,
        outputs = output_ids(list(template)),
        title_icon = title_icon
      )
    )
    ops <- c(ops, list(list(op = "define", name = name, blocks = blocks_plain(template))))
  }
  for (out_id in output_ids(built)) {
    ops <- c(ops, list(list(op = "park", id = out_id)))
  }
  park_tags <- output_tags(built)
  ui <- list(ops_script(ops))
  if (length(park_tags)) {
    ui <- c(
      ui,
      list(htmltools::tags$div(
        class = output_park_class(),
        hidden = NA,
        `aria-hidden` = "true",
        `data-hc-keep` = "",
        park_tags
      ))
    )
  }
  htmltools::attachDependencies(
    htmltools::tagList(ui),
    c(base_dependencies(), html_dependencies(built)),
    append = TRUE
  )
}

# Where tip_define() keeps what it has seen, so that tip_on() can check a record against a template. Inside a Shiny
# session the templates are that session's own (in the session's `userData`), so two sessions of one app that define one
# name with different fields do not change each other's checks. Outside a session, at the page's UI and in tests, they
# are the process's, which every session also sees: the UI of an app is built once and serves all its sessions.
session_templates <- function(create = FALSE, session = current_session()) session_env("hc_templates", create, session)

# The templates defined so far, by name: their fields. The session's own come over the process's.
known_templates <- function(session = current_session()) {
  known <- if (is.null(package_state$templates)) list() else package_state$templates
  own <- session_templates(session = session)
  if (is.null(own)) {
    return(known)
  }
  for (name in ls(own, all.names = TRUE)) {
    known[[name]] <- own[[name]]
  }
  known
}

# The templates that a definition in `session` can replace: the session's own, or, outside a session, the process's. One
# defined page-wide that a session defines again for itself is not a replacement in the session's scope.
known_scope <- function(session = current_session()) {
  own <- session_templates(session = session)
  if (is.null(own)) {
    if (is.null(package_state$templates)) list() else package_state$templates
  } else {
    as.list(own, all.names = TRUE)
  }
}

# Keeps one template's fields and body in the registry of the running session, or the process's outside one.
known_set <- function(name, value, session = current_session()) {
  own <- session_templates(create = TRUE, session = session)
  if (is.null(own)) {
    package_state$templates[[name]] <- value
  } else {
    own[[name]] <- value
  }
  invisible()
}

# Forgets the templates: the process's, and those of the running session. For tests, and a session that starts a page
# again.
reset_templates <- function() {
  package_state$templates <- NULL
  own <- session_templates()
  if (!is.null(own)) {
    rm(list = ls(own, all.names = TRUE), envir = own)
  }
  invisible()
}
