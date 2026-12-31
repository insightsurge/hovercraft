# the block errors / say what a bad argument was

    Code
      tip_title(1)
    Condition
      Error in `tip_title()`:
      ! `text` is not right: Must be of type 'string', not 'double'
      i Give one non-empty string.

---

    Code
      tip_fields(A = 1)
    Condition
      Error in `tip_fields()`:
      ! `A` is not right: Must be of type 'string', not 'double'
      i Give one non-empty string.

# the block errors / say where a bad placeholder is

    Code
      tip_text("{{ x | nope }}")
    Condition
      Error in `tip_text()`:
      ! The text of `tip_text()` has a placeholder the engine cannot use.
      x {{ x | nope }}: no filter "nope"; the filters are number, percent
      i A placeholder is `{{ field }}` or `{{ field | number:2 }}`, with one filter at most.

---

    Code
      tip_fields(Records = "{{ records")
    Condition
      Error in `tip_fields()`:
      ! The value of "Records" in `tip_fields()` has a placeholder the engine cannot use.
      x "{{" at character 1 never closes; add "}}", or write the words without it
      i A placeholder is `{{ field }}` or `{{ field | number:2 }}`, with one filter at most.

# the block errors / say which statuses a badge takes

    Code
      tip_badge("a", status = "ok")
    Condition
      Error in `tip_badge()`:
      ! `status` is "ok", which is not a status.
      i Give one of "success", "warning", "danger", and "info", a placeholder such as `"{{ status }}"`, or leave it out for a plain badge.

# the block errors / warn about a placeholder in a label

    Code
      tip_fields(`{{ a }}` = "b")
    Condition
      Warning in `tip_fields()`:
      The label "{{ a }}" in `tip_fields()` holds a placeholder mark.
      i Labels are plain text; only the values are filled in.
    Output
      <tip block: fields>

# the block errors / say what tip_title(icon = ) takes and why two title icons fail

    Code
      tip_title("a", icon = "graph-up")
    Condition
      Error in `tip_title()`:
      ! `icon` must be an icon tag, `FALSE` for no icon, or `NULL`, not a string.
      i Give an icon tag such as `bsicons::bs_icon("graph-up")` or `htmltools::HTML("<svg>...</svg>")`, `FALSE` for no icon, or `NULL` to leave the preset's icon.

---

    Code
      tip_title("a", icon = htmltools::HTML(""))
    Condition
      Error in `tip_title()`:
      ! `icon` draws nothing, which would leave the title icon blank.
      i Give an icon tag such as `bsicons::bs_icon("graph-up")` or `htmltools::HTML("<svg>...</svg>")`, `FALSE` for no icon, or `NULL` to leave the preset's icon.

---

    Code
      tip_template(tip_title("a", icon = star), tip_title("b", icon = FALSE))
    Condition
      Error in `tip_template()`:
      ! A template can set only one title icon per tip; found 2 `tip_title()` blocks with `icon`.
      i Give `icon` to one `tip_title()` block in the template.

