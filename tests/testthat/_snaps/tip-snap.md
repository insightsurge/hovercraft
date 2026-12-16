# the tip_on() errors / say a tag with no focus gives keyboard users no way to the tip

    Code
      invisible(tip_on(htmltools::tags$tr("x"), "Row"))
    Condition
      Warning in `tip_on()`:
      A `<tr>` tag cannot take keyboard focus, so a keyboard user will not reach its tip.
      i Give `focusable = TRUE`, add `tabindex = "0"`, or put the tip on a button or a link.
      i `tip_on()` adds a tab stop only when asked.
      This warning is displayed once per session.

# the tip_on() errors / say a tag given a tab stop needs a role and a name

    Code
      invisible(tip_on(htmltools::tags$span("x"), "Cell", focusable = TRUE))
    Condition
      Warning in `tip_on()`:
      `focusable = TRUE` made a `<span>` tag a tab stop, but it has no role or no name.
      i Give it a role, such as `role = "button"`, and a name: words inside it or an `aria-label`.
      i Without both, a screen reader cannot say what the tab stop is.
      This warning is displayed once per session.

# the tip_on() errors / say a template name is already taken

    Code
      invisible(tip_define(demo = tip_template(tip_text("two"))))
    Condition
      Warning in `tip_define()`:
      The template "demo" was already defined with different blocks; this one replaces it.
      i Templates are shared by the whole page. Put a module's id in the names it defines, such as "<id>_demo".

# the tip_on() errors / say what a bad argument was

    Code
      tip_on(button(), 1)
    Condition
      Error in `tip_on()`:
      ! `text` is not right: Must be of type 'string' (or 'NULL'), not 'double'
      i Give one string, or `NULL`.

---

    Code
      tip_define(tip_template(tip_text("a")))
    Condition
      Error in `tip_define()`:
      ! `...` is not right: Must have names
      i Give each template a name: `tip_define(name = tip_template(...))`.

# the tip_on() errors / say the words are markdown, not a tag

    Code
      tip_on(button(), htmltools::tags$b("x"))
    Condition
      Error in `tip_on()`:
      ! `text` is not right: it is HTML, and the words of a tip are one string of markdown.
      i Write the marks in the string, such as `"**bold**"`; HTML tags are not taken.
      i For a tip with more structure, use a template: `tip_template()` with `tip_title()` and `tip_text()`.

# the tip_on() errors / say a tag list is not a tag

    Code
      tip_on(htmltools::tagList(button(), button()), "x")
    Condition
      Error in `tip_on()`:
      ! `tag` must be one HTML tag, not a list of tags.
      i Call `tip_on()` on each tag, or wrap the content in one tag such as `span()`.
      i For a tab, tip the tag that is its title: `nav_panel(title = tip_on(span("Data"), "..."), value = "data")`. The `value` is needed: without it bslib writes the tag's HTML into the tab's value.

---

    Code
      tip_on("x", "x")
    Condition
      Error in `tip_on()`:
      ! `tag` must be one HTML tag, not a string.
      i For a tab, tip the tag that is its title: `nav_panel(title = tip_on(span("Data"), "..."), value = "data")`. The `value` is needed: without it bslib writes the tag's HTML into the tab's value.

# the tip_on() errors / say there is nothing to show

    Code
      tip_on(button())
    Condition
      Error in `tip_on()`:
      ! Give `text` or `template`; there is nothing to show.

# the tip_on() errors / say a misspelt argument is not taken

    Code
      tip_on(button(), "x", tmplate = "a")
    Condition
      Error in `tip_on()`:
      ! `...` must be empty.
      x Not an argument: "tmplate".
      i The arguments are `tag`, `text`, `template`, `record`, `style`, `placement`, `marker`, `id`, `events`, `when_disabled`, `more`, `pin`, `labels`, and `focusable`.

# the tip_on() errors / say what a record lacks, and what it holds

    Code
      tip_on(button(), template = "diff", record = list(label = "x"))
    Condition
      Error in `tip_on()`:
      ! The template "diff" names fields the record does not hold.
      x Missing: "n" and "m".
      i The record holds "label".

---

    Code
      tip_on(button(), template = "diff")
    Condition
      Error in `tip_on()`:
      ! The template "diff" names fields the record does not hold.
      x Missing: "label", "n", and "m".
      i No record was given.

# the tip_on() errors / warn about a name not defined, and an engine name

    Code
      invisible(tip_on(button(), template = "dif", record = list(label = "x")))
    Condition
      Warning in `tip_on()`:
      No template "dif" has been defined with `tip_define()`.
      i Did you mean "demo" or "diff"?
      i If it is defined later in the page, ignore this.
      This warning is displayed once per session.

---

    Code
      invisible(tip_on(button(), template = "withid", record = list(label = "x",
        tip_id = "u")))
    Condition
      Warning in `tip_on()`:
      The record has "tip_id", which the engine also fills in.
      i The record's own value is shown; rename the column if you meant the engine's.

---

    Code
      invisible(tip_on(button(), "x", record = list(a = 1)))
    Condition
      Warning in `tip_on()`:
      `record` is ignored without a `template`.
      i A plain text tip has no placeholders to fill in.

# the tip_on() errors / say what the long form needs

    Code
      tip_on(button(), "x", more = tip_more("y", on = "pin"))
    Condition
      Error in `tip_on()`:
      ! `more` with `tip_more(on = "pin")` opens on a pin, but the tag cannot pin and has no `id`.
      i Allow the tip to pin and give it an `id`, or use `on = "hover"` or `"button"`.

---

    Code
      tip_more("y", on = "hover", label = "Details")
    Condition
      Error in `tip_more()`:
      ! `label` names the words of the buttons, but `on = "hover"` has no button.
      i Take `label` out, or use `on = "button"`.

---

    Code
      tip_more("y", label = c(more = "a", other = "b"))
    Condition
      Error in `tip_more()`:
      ! `label` is not right: Must be a string, or a named character vector with the names "more" and "less".
      i Give one string, or `c(more = "...", less = "...")`, or `NULL` for the built-in words.

---

    Code
      tip_more("y", on = "tap")
    Condition
      Error in `tip_more()`:
      ! `on` is not right: Must be element of set {'button','hover','pin','click'}, but is 'tap'
      i Give one of "button", "hover", "pin", "click", or `NULL` for "button".

---

    Code
      tip_more("y", on = "hover", pin = TRUE)
    Condition
      Error in `tip_more()`:
      ! `pin` makes the button pin the tip, but `on = "hover"` has no button.
      i Take `pin` out, or use `on = "button"`.

---

    Code
      tip_on(button(), "x", more = tip_more("y", on = "click"))
    Condition
      Error in `tip_on()`:
      ! `tip_more(on = "click")` cannot go on a tag that is a control: a click would open the long form, not use it.
      i Use the default `on = "button"`: the More button and the M key open it, and a click still works.

---

    Code
      tip_on(button(), "x", more = tip_more("y", pin = TRUE))
    Condition
      Error in `tip_on()`:
      ! `more` with `tip_more(pin = TRUE)` pins on the button, but the tag cannot pin and has no `id`.
      i Allow the tip to pin and give it an `id`, or take `pin = TRUE` out of `tip_more()`.

---

    Code
      tip_on(htmltools::tags$span("x", tabindex = "0"), "x", id = "x", pin = "click",
      more = tip_more("y", on = "click"))
    Condition
      Error in `tip_on()`:
      ! `pin = "click"` and `tip_more(on = "click")` both take a click on the item.
      i Use `pin = TRUE`: the pin button and the pin key pin it, and the click opens the long form.

# the tip_on() errors / say what a placement and an id must be

    Code
      tip_on(button(), "x", placement = "above")
    Condition
      Error in `tip_on()`:
      ! `placement` is not right: Must be element of set {'auto','top','bottom','left','right'}, but is 'above'
      i Give one of "auto", "top", "bottom", "left", "right", or `NULL`.

---

    Code
      tip_on(button(), "x", id = "two words")
    Condition
      Error in `tip_on()`:
      ! `id` is not right: Must be one non-empty string without whitespace or a colon.
      i Give one non-empty string with no spaces and no `:` (Shiny reads what follows a colon as the type of an input), such as `"scores"`, or `NULL`.

