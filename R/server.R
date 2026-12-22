# Server calls and the hint input: hovercraft's own layer for Shiny, on top of the hovercraft tip engine. A server call
# sends one custom message; inst/runtime/shiny.js finds the element by its tip id and uses only the engine's public
# doors (`Hovercraft.show()` and `Hovercraft.hide()`) and its public attributes. A tag asks for an input with the
# attribute this file writes (`events =` on tip_on()); the same file names the message, so R and the script agree.

# The events a tag can ask for: "hint" sends `input$<id>_hint`, "pin" sends `input$<id>_pin` and "copy" sends
# `input$<id>_copy`.
event_names <- function() c("hint", "pin", "copy")

# The attribute that lists the inputs a tag sends, named after the engine's own prefix like the marker's.
shiny_attribute <- function() paste0("data-", engine_names()$prefix, "-shiny-events")

# The name of the custom message a server call sends; inst/runtime/shiny.js listens on the same names.
message_name <- function(what) paste0(engine_names()$prefix, "-tip-", what)

# What the runtime script (inst/runtime/runtime.js) and the Shiny layer (inst/runtime/shiny.js) are told, as one JSON
# object in a `<meta>` of the runtime dependency: the names they use. It is data, so a page whose policy allows no
# inline script runs the same files.
runtime_config <- function() {
  list(
    attributes = list(
      id = engine_attribute("id"),
      pins = engine_contract()$attributes$pins,
      pin = engine_attribute("pin"),
      keysOff = keys_off_attribute(),
      labels = labels_attribute(),
      icons = icons_attribute(),
      motion = motion_attribute_name(),
      placement = engine_attribute("placement"),
      disabled = disabled_attribute(),
      open = engine_contract()$attributes$open,
      events = shiny_attribute(),
      address = table_address_attribute(),
      kind = engine_attribute("kind"),
      more = engine_attribute("more"),
      moreTemplate = engine_attribute("more_template"),
      held = more_attribute("held"),
      heldTemplate = more_attribute("held-template")
    ),
    global = engine_names()$global,
    css = engine_names()$css,
    labels = as.list(label_defaults()),
    pinnedType = pinned_input_type(),
    parkClass = output_park_class(),
    statuses = as.list(badge_statuses),
    # The engine's `open` attribute holds the kind of tip that is open; tip.json lists "hint" first, then "pin".
    states = list(hint = engine_rules()$open$values[[1]], pin = engine_rules()$open$values[[2]]),
    events = list(
      hint = engine_contract()$events$hint$name,
      tip = engine_contract()$events$tip$name,
      copy = engine_contract()$events$copy$name
    ),
    messages = list(show = message_name("show"), hide = message_name("hide"), update = message_name("update"))
  )
}

# The type of the input `_pinned` of a table: Shiny turns an unnamed JSON array into one flat vector (a list of
# addresses would lose its fields, an empty one would be NULL), so the page names a type and this handler gives the
# list back as it was sent: one named list per pinned tip, oldest first, and `list()` once nothing is pinned.
pinned_input_type <- function() paste0(engine_names()$prefix, ".pinned")

# What the handler gives Shiny for `_pinned`: the list as it was sent, one named list per pinned tip.
pinned_value <- function(value, session, name) as.list(value)

# Registers the handler. It is registered when the package loads, or when Shiny does if it comes later (`.onLoad`), so a
# table built in another process or read from a cache still finds it; `force` because a package that is loaded again
# (pkgload) registers it again.
register_pinned_input <- function() {
  shiny::registerInputHandler(pinned_input_type(), pinned_value, force = TRUE)
  invisible()
}

# `events` as the attribute value, or NULL: a subset of "hint", "pin" and "copy".
check_events <- function(events, call = rlang::caller_env()) {
  if (is.null(events)) {
    return(NULL)
  }
  all <- event_names()
  check_argument(
    # check_subset() has an error of its own for what is no vector, such as a function.
    if (is.vector(events) || is.factor(events)) {
      checkmate::check_subset(events, all, empty.ok = FALSE)
    } else {
      "Must be a character vector."
    },
    "events",
    paste0("Give one or more of ", paste0("\"", all, "\"", collapse = ", "), ", or {.code NULL}."),
    call
  )
  paste(unique(events), collapse = " ")
}

# The pin and copy inputs belong to a pinned tip: without a pin there is nothing to send.
check_events_pin <- function(events, pin_value, call = rlang::caller_env()) {
  if (is.null(events) || !is.null(pin_value)) {
    return(invisible())
  }
  asked <- intersect(strsplit(events, " ", fixed = TRUE)[[1]], c("pin", "copy"))
  if (length(asked)) {
    hc_abort(
      c(
        "{.arg events} asks for {.val {asked}}, and the tip has no pin.",
        i = "Give {.arg pin} as {.code TRUE} or {.code \"click\"}, or ask only for {.val hint}."
      ),
      class = "hc_error_events",
      call = call
    )
  }
  invisible()
}

# A server call needs a Shiny session: the one given, or the one the call runs in. Outside a server function there is
# none, and the message says so instead of failing deep inside Shiny.
check_session <- function(session, fn, call = rlang::caller_env()) {
  # A Shiny session is an environment or a list; `$` on anything else is an error of base R.
  if (
    !(is.list(session) || is.environment(session)) ||
      !is.function(session$sendCustomMessage) ||
      !is.function(session$ns)
  ) {
    hc_abort(
      c(
        "{.fn {fn}} needs a Shiny session, and there is none.",
        i = "Call it from a server function, an observer or a reactive; inside a module, from the module's server."
      ),
      class = "hc_error_session",
      call = call
    )
  }
  session
}

# The columns of the tables this session has drawn with `tip_table(id = )`, by the table's id, so a server call can
# turn a column name into the position the tip's id holds. They are the session's own, as the templates are.
session_tables <- function(create = FALSE, session = current_session()) {
  if (is.null(session) || !is.environment(session$userData)) {
    return(NULL)
  }
  key <- "hc_tables"
  if (is.null(session$userData[[key]]) && create) {
    session$userData[[key]] <- new.env(parent = emptyenv())
  }
  session$userData[[key]]
}

# Keeps the data columns of a table, under its id as the Shiny inputs know it. Outside a session nothing is kept.
table_register <- function(id, columns, session = current_session()) {
  own <- session_tables(create = TRUE, session = session)
  if (!is.null(own)) {
    own[[id]] <- columns
  }
  invisible()
}

# The tip id of a table's tip, as inst/table/table.js writes it: `<table>/row/<n>`, `<table>/cell/<n>/<column>` and
# `<table>/header/<column>`, with `<n>` the 1-based data row and `<column>` the position of the data column. The
# string is this layer's own and not API: the server calls take `row` and `column`.
table_tip_id <- function(table, row, position) {
  if (is.null(row)) {
    paste0(table, "/header/", position)
  } else if (is.null(position)) {
    paste0(table, "/row/", row)
  } else {
    paste0(table, "/cell/", row, "/", position)
  }
}

check_table_error <- function(message, ..., call, .envir = parent.frame()) {
  hc_abort(message, class = "hc_error_table", ..., call = call, .envir = .envir)
}

# What a server call addresses, checked at the call: a tag by its id, or a table's tip by the table, `row` and `column`.
# `row` is the 1-based row of the data the widget has now; `column` the data column's name or its 1-based position,
# without the row-names column. A name is turned into a position from the columns `tip_table()` kept for the session:
# when the table is not known yet (it is drawn after this call, in the same flush or later) the name waits and is
# resolved when the message is sent. Everything that can be wrong is stopped here, in the caller's own call.
server_target <- function(id, row, column, session, call) {
  if (is.null(row) && is.null(column)) {
    return(list(tag = session$ns(id)))
  }
  check_position <- function(x, arg) {
    ok <- checkmate::test_count(x, positive = TRUE) && length(x) == 1L
    check_argument(
      if (ok) TRUE else "Must be one whole number from 1.",
      arg,
      "Give the row's position in the data the table has now, counting from 1.",
      call
    )
  }
  if (!is.null(row)) {
    check_position(row, "row")
  }
  target <- list(table = table_id(id, session), id = id, row = if (!is.null(row)) as.integer(row))
  if (is.null(column)) {
    return(target)
  }
  by_name <- is.character(column) && length(column) == 1L && !is.na(column)
  if (!by_name) {
    check_position(column, "column")
  }
  known <- session_tables(session = session)[[target$table]]
  if (by_name && is.null(known)) {
    target$name <- column
    return(target)
  }
  position <- if (by_name) match(column, known) else column
  if (is.na(position) || (!is.null(known) && position > length(known))) {
    check_table_error(
      c(
        "{.arg column} is not a column of the table {.val {id}}: {.val {column}}.",
        i = paste0("The data columns are ", paste0("\"", known, "\"", collapse = ", "), ". A position counts these."),
        i = "A column is the data's own, not the header's words, and the row names are not one."
      ),
      call = call
    )
  }
  target$position <- as.integer(position)
  target
}

# The tip id of a target, when the message is sent. A tag, or a position, is known; a column name that waited for its
# table is read now, from the columns the table has kept since. A name that is still not a column of a table is a
# warning and no message: this runs in a callback of the flush, where an error would end the R process.
server_id <- function(target, session, call = NULL) {
  if (!is.null(target$tag)) {
    return(target$tag)
  }
  position <- target$position
  if (is.null(position) && !is.null(target$name)) {
    known <- session_tables(session = session)[[target$table]]
    position <- if (is.null(known)) NA_integer_ else match(target$name, known)
    if (is.na(position)) {
      hc_warn(
        c(
          "{.arg column} {.val {target$name}} is not a column of a table {.val {target$id}} that has been drawn.",
          i = "The call was not sent. A column's name is read from the table that {.fn tip_table} drew.",
          i = "Call this after the table is drawn, or give the column's position."
        ),
        class = "hc_warning_table",
        call = call
      )
      return(NULL)
    }
  }
  table_tip_id(target$table, target$row, position)
}

# Sends one message after the flush. The message is built from `build()` when it is sent, so the call itself has already
# been checked and only reads what the flush has drawn since. Every call waits for a flush and asks for one, so it also
# reaches the page from a callback where none is due (a `later` callback, `isolate()` outside a flush); a tag that
# `renderUI()` draws in the flush of the call is there by then. A session that cannot say when it flushes gets the
# message at once.
send_after_flush <- function(session, what, build) {
  send <- function() {
    message <- build()
    if (!is.null(message)) {
      session$sendCustomMessage(message_name(what), message)
    }
  }
  if (is.function(session$onFlushed)) {
    session$onFlushed(send, once = TRUE)
    # A real session takes the request; a mock one (shiny::testServer()) says it is for internal use only, and a flush
    # is not due there anyway.
    if (is.function(session$requestFlush)) {
      suppressWarnings(tryCatch(session$requestFlush(), error = function(e) NULL))
    }
  } else {
    send()
  }
  invisible()
}

#' Show, hide and change a tip from the server
#'
#' `tip_show()` opens the tip of a tag, `tip_hide()` closes it, and `tip_update()` changes what the tip says, from a
#' Shiny server function. The tag is found by the `id` given to [tip_on()], or, when [tip_on()] had none, by the tag's
#' own `id`. For a tip of a [tip_table()] give the table's `id` and the address of the tip: `row` alone is a row, `row`
#' and `column` a cell, and `column` alone a header cell. For a tip on a tag, leave both out.
#'
#' `row` is the position of the row in the data the table has now, counting from 1: after `replaceData()` or a redraw
#' with other data, row 3 is whatever is third. It is not a record's id, so do not keep it to find a record later.
#' `column` is the data column, by its name in the data frame (not the header's words) or its position among the data
#' columns, without the row-names column. A name is read from the table that [tip_table()] drew in this session, so the
#' table has to have been drawn: a name that is not a column of a table already drawn stops with an error that lists the
#' columns; a name given before the table's first draw is read when the call is sent, and if it is still not a column
#' then, the call warns (class `hc_warning_table`) and sends nothing. A position needs no table. A column that
#' the widget hides has no tip. A row that is not on the table's current page has no element yet, in any paged table
#' (`DT` in client or server mode, `reactable`), so nothing happens until it is on the page.
#'
#' A call reaches only a tag that is on the page and drawn at that moment; nothing is queued, and a tag in a hidden tab
#' opens nothing. On a page without Shiny (R Markdown, Quarto, a static page) the calls stop with an error. Every call
#' is sent when the flush that follows it is done, and asks for that flush, so `tip_show()` in the same observer as a
#' `renderUI()` that draws the tag reaches the new tag, and a call from a callback of `later` is sent too.
#'
#' A tip opened by `tip_show()` stays open until `tip_hide()` closes it, or until the reader opens another tip, presses
#' Escape or clicks away. `tip_hide()` closes a hint, the tip that shows on hover or focus, and never a pin: when the
#' tip of this id is not the hint that is open (another tip's hint is, or this one is pinned or closed), it does
#' nothing. No server call pins a tip or closes a pin.
#'
#' `tip_update()` rewrites the tag's tip attributes. It takes the values of [tip_on()] that change a tip (`text`,
#' `template`, `record` and `placement`) and changes only what is named: `NULL` leaves a value as it is, `NA` takes it
#' away, and for `text`, `""` clears the words. `template` is the name of a template or a [tip_template()], which is
#' sent with the call (not one that holds a [tip_output()], which needs the tag's own [tip_on()]); `text` with
#' `{{ field }}` placeholders is filled from `record`, as in [tip_on()]. An open tip draws its new words, template or
#' record at once; a new `placement` is used the next time the tip opens. A `record` needs a `template`, or `text` with
#' placeholders, in the same call, so that only the columns it names are sent to the page; to change the template
#' alone, leave `record` out and the tag keeps the record it has. A `template` given without `text` also takes the
#' tag's plain text away, since plain text beats a template. `text` and `template` in
#' one call: the text beats the template, so the tip shows the words and the template is not used, and the words are
#' plain text, with their braces as written; to fill `{{ field }}` placeholders from `record`, give the words alone.
#' `tip_update()` leaves a `style` or `marker` alone, and it leaves the tag's `aria-label` as it is, so a button named
#' from its tip keeps the old name; give such a button its own `aria-label`. The new tip lasts until the tag is drawn
#' again, for example by `renderUI()`.
#'
#' On a control that has `when_disabled`, `tip_update()` changes the control's own tip, also while the control is
#' disabled. A disabled control still says only "Not available:" and its reason, in the new `placement`; the new `text`,
#' `template` and `record` show once the control is enabled.
#'
#' Inside a module, give the id as the module's own (`"save"`); the call adds the module's namespace, as the `update*()`
#' functions of Shiny do. In the module's UI, give [tip_on()] the id as `ns("save")`.
#'
#' @param id The tip's id: the `id` given to [tip_on()], or, with `row` or `column`, the `id` given to [tip_table()],
#'   without the module's namespace. One non-empty string with no whitespace and no `:`.
#' @param text,template,record,placement For `tip_update()`: the new values, as in [tip_on()]. `NULL` (the default)
#'   leaves a value as it is and `NA` takes it away; `""` clears the `text`. Give at least one. For a `template` that R
#'   has not seen in this process (it was defined in another session or process), `record` sends every column, since R
#'   cannot know which ones the template names: choose the columns yourself. `text` may be HTML
#'   `r lifecycle::badge("experimental")`, as in [tip_on()], drawn as given (see "HTML" in [tip_text()]; never wrap a
#'   reader's input or data in `HTML()`): it is sent as a template of its own, which beats `template`, and the
#'   dependencies of its tags (a style sheet they need) are sent with it and loaded by the page before the tip changes.
#'   Its placeholders need `record` in the same call, as in [tip_on()]. Empty HTML is no words, as `""` is.
#' @param ... Must be empty. It makes a misspelt argument an error.
#' @param row,column The address of a table's tip: `row` the row's position in the data, `column` a data column's name
#'   or position. Both `NULL` (the default) for a tip on a tag.
#' @param session The Shiny session; the default is the one the call runs in.
#'
#' @returns `NULL`, invisibly. These functions are called for their effect on the page.
#' @family tooltips
#' @examples
#' if (interactive() && requireNamespace("shiny", quietly = TRUE)) {
#'   ui <- shiny::fluidPage(
#'     tip_on(shiny::actionButton("run", "Run"), "Runs the **check**", id = "run_tip"),
#'     shiny::actionButton("show", "Show the tip"),
#'     shiny::actionButton("hide", "Hide it"),
#'     shiny::actionButton("change", "Change it")
#'   )
#'   server <- function(input, output, session) {
#'     shiny::observeEvent(input$show, tip_show("run_tip"))
#'     shiny::observeEvent(input$hide, tip_hide("run_tip"))
#'     shiny::observeEvent(input$change, tip_update("run_tip", text = "Runs the **new check**"))
#'   }
#'   shiny::shinyApp(ui, server)
#' }
#' @name tip_server
NULL

#' @rdname tip_server
#' @export
tip_show <- function(id, ..., row = NULL, column = NULL, session = shiny::getDefaultReactiveDomain()) {
  call <- rlang::current_env()
  check_dots(..., args = c("id", "row", "column", "session"))
  check_id(id, null_ok = FALSE)
  session <- check_session(session, "tip_show")
  target <- server_target(id, row, column, session, call)
  send_after_flush(session, "show", function() {
    id <- server_id(target, session, call)
    if (!is.null(id)) list(id = id)
  })
  invisible(NULL)
}

#' @rdname tip_server
#' @export
tip_hide <- function(id, ..., row = NULL, column = NULL, session = shiny::getDefaultReactiveDomain()) {
  call <- rlang::current_env()
  check_dots(..., args = c("id", "row", "column", "session"))
  check_id(id, null_ok = FALSE)
  session <- check_session(session, "tip_hide")
  target <- server_target(id, row, column, session, call)
  send_after_flush(session, "hide", function() {
    id <- server_id(target, session, call)
    if (!is.null(id)) list(id = id)
  })
  invisible(NULL)
}

#' @rdname tip_server
#' @export
tip_update <- function(
  id,
  text = NULL,
  ...,
  template = NULL,
  record = NULL,
  placement = NULL,
  row = NULL,
  column = NULL,
  session = shiny::getDefaultReactiveDomain()
) {
  call <- rlang::current_env()
  check_dots(
    ...,
    args = c("id", "text", "template", "record", "placement", "row", "column", "session")
  )
  check_id(id, null_ok = FALSE)
  # Empty HTML (`tagList()`, `HTML("")`) is no words, as `""` is.
  if (html_empty(text)) {
    text <- ""
  }
  values <- list(text = text, template = template, record = record, placement = placement)
  # NULL leaves a value alone; NA takes it away, and for the text "" clears the words.
  given <- names(values)[!vapply(values, is.null, NA)]
  removed <- given[vapply(values[given], function(x) is.atomic(x) && length(x) == 1L && is.na(x), NA)]
  if (!length(given)) {
    hc_abort(
      c(
        "{.fn tip_update} was given nothing to change.",
        i = "Give at least one of {.arg text}, {.arg template}, {.arg record} and {.arg placement}.",
        i = "{.code NULL} leaves a value as it is, {.code NA} takes it away."
      ),
      class = "hc_error_argument"
    )
  }
  arg_text(text)
  # What tip_on() takes: a template's name, or a tip_template() made here, which travels with the message; and words
  # with {{ field }} placeholders when a record is given, which are made into a template of their own.
  inline <- NULL
  if (is_html(text) && !html_empty(text)) {
    # HTML words are an html block of their own, as in tip_on(); they beat a template given beside them, and the text
    # attribute goes, since the words are in the template.
    inline <- list(template = tip_template(tip_text(text)), what = "{.arg text}", html = TRUE)
    template <- NULL
    given <- setdiff(given, "template")
    removed <- union(setdiff(removed, "template"), "text")
  } else if (inherits(template, "hc_template")) {
    inline <- list(template = template, what = "The {.arg template}")
  } else {
    arg_string(template, "template", null_ok = TRUE, na_ok = TRUE)
    holds_record <- "record" %in% given && !"record" %in% removed
    has_words <- is.character(text) && length(text) == 1L && !is.na(text) && nzchar(text)
    if (holds_record && is.null(template) && has_words && length(check_text(text, "The words of `text`"))) {
      inline <- list(template = tip_template(tip_text(text)), what = "{.arg text}")
    }
  }
  if (!is.null(inline) && length(output_ids(list(inline$template)))) {
    hc_abort(
      c(
        "A template with {.fn tip_output} cannot be sent from the server.",
        i = "The output's place is made when the tag is drawn: give the template to {.fn tip_on}."
      ),
      class = "hc_error_template"
    )
  }
  if (!"placement" %in% removed) {
    check_placement(placement)
  }
  if (
    is.null(inline) &&
      "record" %in% given &&
      !"record" %in% removed &&
      (is.null(template) || "template" %in% removed)
  ) {
    hc_abort(
      c(
        "{.arg record} needs {.arg template} in the same call.",
        i = "Give the template's name too, so only the columns it names are sent to the page.",
        i = "To change the words only, give {.arg text}."
      ),
      class = "hc_error_record"
    )
  }
  session <- check_session(session, "tip_update")
  target <- server_target(id, row, column, session, call)
  attrs <- on_attribute_names()
  ask <- c(
    text = attrs[["text"]],
    template = attrs[["template"]],
    record = attrs[["record"]],
    placement = engine_attribute("placement")
  )
  set <- list()
  define <- list()
  fields <- NULL
  if (!is.null(inline)) {
    body <- blocks_plain(inline$template)
    name <- paste0("inline_", substr(rlang::hash(to_json(body)), 1L, 12L))
    define <- list(list(name = name, blocks = body))
    fields <- unique(template_fields(inline$template))
    values$template <- name
    # The words became the template: the text attribute would win over it, so it goes.
    if (is.null(template)) {
      removed <- union(removed, "text")
    }
    # HTML placeholders need the record that fills them, as in tip_on(): without one the engine would show a dash.
    if (!is.null(record) || isTRUE(inline$html)) {
      check_more_fields(fields, names(record) %||% character(), id, call, what = inline$what)
    }
  }
  # A template given without words: the tag's plain text would beat it, so the text goes (as for words that became one).
  if ("template" %in% given && !"template" %in% removed && !"text" %in% given) {
    removed <- union(removed, "text")
  }
  for (name in setdiff(union(given, if (!is.null(inline)) "template"), removed)) {
    value <- values[[name]]
    set[[ask[[name]]]] <- if (identical(name, "record")) {
      to_json(as_record(value, fields %||% known_templates(session)[[template]]$fields))
    } else {
      value
    }
  }
  # A template given without a record is checked for its name only: the tag may already hold the record it reads.
  if (is.null(inline) && !is.null(template) && !"template" %in% removed) {
    if (is.null(record)) {
      template_seen(template, rlang::current_env(), session)
    } else {
      check_use(template, names(record), id, rlang::current_env(), session)
    }
  }
  send_after_flush(session, "update", function() {
    id <- server_id(target, session, call)
    if (!is.null(id)) {
      # The dependencies of HTML words, for the page to load before it changes the tip.
      deps <- if (!is.null(inline)) html_web_dependencies(html_dependencies(list(inline$template)))
      list(id = id, set = set, remove = as.list(unname(ask[removed])), define = define, deps = deps)
    }
  })
  invisible(NULL)
}
