# tip_style(icons = ) / refuses what is not a named list of icon tags, and says what it takes

    Code
      tip_style(icons = list(pim = star))
    Condition
      Error in `tip_style()`:
      ! `icons` has a name that is no button with an icon: "pim".
      i Give a named list of icon tags, such as `list(pin = bsicons::bs_icon("pin"))`, keyed "pin", "close", and "more", or `NULL` for the built-in icons.
    Code
      tip_style(icons = list(pin = "info"))
    Condition
      Error in `tip_style()`:
      ! The "pin" icon is a string, not a tag.
      i Give a named list of icon tags, such as `list(pin = bsicons::bs_icon("pin"))`, keyed "pin", "close", and "more", or `NULL` for the built-in icons.
    Code
      tip_style(icons = star)
    Condition
      Error in `tip_style()`:
      ! `icons` must be a named list of icon tags, not a <shiny.tag> object.
      i Give a named list of icon tags, such as `list(pin = bsicons::bs_icon("pin"))`, keyed "pin", "close", and "more", or `NULL` for the built-in icons.

