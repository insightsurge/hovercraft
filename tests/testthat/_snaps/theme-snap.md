# the theme errors and warnings / say a role is misspelt, and what the roles are

    Code
      tip_theme(light = list(bgg = "red"))
    Condition
      Error in `tip_theme()`:
      ! `light` has "bgg", which is not a role.
      i The roles are "bg", "text", "border", "code_bg", "pulse", "radius", "shadow", "font". Did you mean "bg" or "border" or "code_bg"?

# the theme errors and warnings / say what a role takes

    Code
      tip_theme(light = list(bg = "notacolour"))
    Condition
      Error in `tip_theme()`:
      ! The bg role in `light` is not valid: "notacolour".
      i It takes a colour name, hex, `rgb()` or `rgba()` text, three numbers from 0 to 255, or a CSS variable.

---

    Code
      tip_theme(dark = list(radius = "1;}"))
    Condition
      Error in `tip_theme()`:
      ! The radius role in `dark` is not valid: "1;}".
      i It takes a number of pixels from 0 up (text of whole digits is pixels too), text with a unit, "px", "em", "rem" or "%", or a CSS variable.

---

    Code
      tip_theme(dark = list(font = "a; b"))
    Condition
      Error in `tip_theme()`:
      ! The font role in `dark` is not valid: "a; b".
      i It takes CSS `font-family` text (letters, digits, spaces and , . ' " ( ) # % _ + * - only), or a CSS variable.

# the theme errors and warnings / say ... must be empty, and what the arguments are

    Code
      tip_theme(bg = "red")
    Condition
      Error in `tip_theme()`:
      ! `...` must be empty.
      x `bg` is a role, not an argument of `tip_theme()`.
      i Give it as `light = list(bg = )` and `dark = list(bg = )`.
      i The arguments are `light`, `dark`, `pulse`, `mode`, `base`, `heading`, `kicker`, `title`, `meta`, `text`, `badge`, `label`, `value`, `code`, `output`, `foot`, `more`, and `buttons`.

# the theme errors and warnings / say a mode is not one

    Code
      tip_theme(mode = "x")
    Condition
      Error in `tip_theme()`:
      ! `mode` is "x".
      i It is "auto", "light" or "dark".

# the theme errors and warnings / say a mix of roles and CSS variables is not a theme

    Code
      tip_as_theme(list(bg = "red", `--a` = "1"))
    Condition
      Error:
      ! `theme` mixes roles and CSS variables: "bg" and "--a".
      i Use roles (such as "bg") or CSS variables (names that start with "--"), not both.

---

    Code
      tip_as_theme(3)
    Condition
      Error:
      ! `theme` is not a theme.
      i Give `tip_theme()`, a `bslib::bs_theme()`, or a named list of roles or CSS variables.

# the theme errors and warnings / warn about low contrast with the pair and the ratio

    Code
      invisible(tip_theme(light = list(bg = "#ffffff", text = "#dddddd")))
    Condition
      Warning in `tip_theme()`:
      In light and dark mode the tip's text `#dddddd` on its bg `#ffffff` has contrast 1.36:1.
      i Text needs 4.5:1. The colours are kept; change one of them.

---

    Code
      invisible(tip_theme(light = list(bg = "#1b3a6b", text = "#ffffff", code_bg = "#7a9cc6")))
    Condition
      Warning in `tip_theme()`:
      In light and dark mode the tip's text `#ffffff` on its code_bg `#7a9cc6` has contrast 2.84:1.
      i Text needs 4.5:1. The colours are kept; change one of them.

# the theme errors and warnings / print a theme

    Code
      tip_theme(light = list(bg = "navy", text = "white", radius = 8), dark = list(
        bg = "#9ec5fe", text = "#0b1f3a"))
    Output
      tip_theme(light = list(bg = "#000080", text = "#ffffff", radius = "8px"), dark = list(bg = "#9ec5fe", text = "#0b1f3a"))

---

    Code
      tip_theme()
    Output
      tip_theme()

# the theme's errors and warnings with the helpers / say a block takes another helper

    Code
      tip_theme(label = tip_box())
    Condition
      Error in `tip_theme()`:
      ! `label` styles the label block and takes a `tip_font()`; this is a `tip_box()`.

---

    Code
      tip_theme(text = "#fff")
    Condition
      Error in `tip_theme()`:
      ! `text` styles the text block and takes a `tip_font()`; this is not one.
      i For the colour of the words, give `base = tip_base(colour = )`, or the "text" role in `light`.

---

    Code
      tip_theme(code = tip_box(bleed = TRUE))
    Condition
      Error in `tip_theme()`:
      ! `code` has `bleed`, which is for `heading` only.
      i Leave it out here.

# the theme's errors and warnings with the helpers / say one thing is given both ways

    Code
      tip_theme(light = list(bg = "#fff"), base = tip_base(fill = "#000"))
    Condition
      Error in `tip_theme()`:
      ! `light = list(bg = )` and `base = tip_base(fill = )` set the same thing.
      i Give each one way: with the helpers, or as a role in `light` and `dark`.

# the theme's errors and warnings with the helpers / say + adds two themes

    Code
      tip_theme() + 1
    Condition
      Error:
      ! `+` adds two themes.
      i Give a `tip_theme()` on each side.

# the theme's errors and warnings with the helpers / warn about low contrast in a block and in a shared colour

    Code
      invisible(tip_theme(base = tip_base(fill = "#ffffff", colour = "#dddddd")))
    Condition
      Warning in `tip_theme()`:
      In light and dark mode the tip's colour `#dddddd` on its fill `#ffffff` has contrast 1.36:1.
      i Text needs 4.5:1. The colours are kept; change one of them.

---

    Code
      invisible(tip_theme(heading = tip_box(fill = "#0f766e", colour = "#ffffff"),
      title = tip_font(colour = "#134e4a"), base = tip_base(muted = "#dddddd")))
    Condition
      Warning in `tip_theme()`:
      In light mode the muted colour `#dddddd` on the tip's fill `#f8f8f8` has contrast 1.28:1.
      i Text needs 4.5:1. The colours are kept; change one of them.
      Warning in `tip_theme()`:
      In light and dark mode the title words `#134e4a` on the heading fill `#0f766e` have contrast 1.73:1.
      i Text needs 4.5:1. The colours are kept; change one of them.

---

    Code
      invisible(tip_theme(badge = tip_box(fill = "#dddddd", colour = "#ffffff"),
      mode = "light"))
    Condition
      Warning in `tip_theme()`:
      In light mode the badge words `#ffffff` on its fill `#dddddd` have contrast 1.36:1.
      i Text needs 4.5:1. The colours are kept; change one of them.

---

    Code
      invisible(tip_theme(light = list(code_bg = "#f1f5f9", text = "#111111"), code = tip_box(
        colour = "#e2e8f0"), mode = "light"))
    Condition
      Warning in `tip_theme()`:
      In light mode the code words `#e2e8f0` on the tip's code_bg `#f1f5f9` have contrast 1.13:1.
      i Text needs 4.5:1. The colours are kept; change one of them.

---

    Code
      invisible(tip_theme(label = tip_font(colour = "#eeeeee"), mode = "light"))
    Condition
      Warning in `tip_theme()`:
      In light mode the label words `#eeeeee` on the tip's fill `#f8f8f8` have contrast 1.09:1.
      i Text needs 4.5:1. The colours are kept; change one of them.

# the theme's errors and warnings with the helpers / warn about the quiet words, the code background and the focus ring the engine draws (#433)

    Code
      invisible(tip_theme(light = list(bg = "#ffffff", text = "#6b6b6b"), mode = "light"))
    Condition
      Warning in `tip_theme()`:
      In light mode the quiet words `#8c8c8c` (the text at 78% over the bg) on the bg `#ffffff` have contrast 3.36:1.
      i Text needs 4.5:1. Labels and other quiet words are mixed this way when no muted colour is given. The colours are kept; give one in `tip_theme(base = tip_base(muted = ))`, or change the words or the fill.

---

    Code
      invisible(tip_theme(light = list(bg = "#ffffff", text = "#767676"), base = tip_base(
        muted = "#595959"), mode = "light"))
    Condition
      Warning in `tip_theme()`:
      In light mode the tip's text `#767676` on its code background `#efefef` (the text at 12% over the bg) has contrast 3.95:1.
      i Text needs 4.5:1. The colours are kept; give a code background in `tip_theme(code = tip_box(fill = ))`, or change the words or the fill.

---

    Code
      invisible(tip_theme(base = tip_base(focus = "#dddddd"), mode = "light"))
    Condition
      Warning in `tip_theme()`:
      In light mode the focus ring `#dddddd` on the tip's fill `#f8f8f8` has contrast 1.28:1.
      i A focus ring needs 3:1. The colours are kept; change `tip_theme(base = tip_base(focus = ))` or the fill.

---

    Code
      invisible(tip_style("modern", theme = tip_theme(light = list(bg = "#101418",
        text = "#f2f2f2"), base = tip_base(muted = "#cbd5e1", link = "#ffffff",
        accent = "#ffffff"), mode = "light")))
    Condition
      Warning in `tip_style()`:
      In light mode the preset's focus ring `#1D4ED8` on the tip's fill `#101418` has contrast 2.76:1.
      i A focus ring needs 3:1. The colours are kept; give `tip_theme(base = tip_base(focus = ))`, or change the fill.

# the theme's errors and warnings with the helpers / print a theme with the helpers

    Code
      tip_theme(light = list(radius = 4), base = tip_base(fill = c("#ffffff", dark = "#1e293b"),
      colour = c("#111111", dark = "#f1f5f9")), code = tip_box(fill = c("#f1f5f9",
        dark = "#0f172a"), font = tip_font(family = "Menlo, monospace")))
    Output
      tip_theme(light = list(radius = "4px"), base = tip_base(fill = c(light = "#ffffff", dark = "#1e293b"), colour = c(light = "#111111", dark = "#f1f5f9")), code = tip_box(fill = c(light = "#f1f5f9", dark = "#0f172a"), font = tip_font(family = "Menlo, monospace")))

