# the helpers' errors and printing / say what a value takes

    Code
      tip_font(size = "110%")
    Condition
      Error in `tip_font()`:
      ! `size` is not valid: `"110%"`.
      i It takes a number of pixels from 12 to 40 (text of whole digits is pixels too), text with a unit, "px" (12 to 40), "em" or "rem" (0.5 to 3), such as "14px" or "0.85em", or a CSS variable.

---

    Code
      tip_base(fill = c("#fff", "#000"))
    Condition
      Error in `tip_base()`:
      ! `fill` is not valid: `c("#fff", "#000")`.
      i It takes a colour name, hex, `rgb()` or `rgba()` text, three numbers from 0 to 255, or a CSS variable; or a light and dark pair such as `c(light = "#0f766e", dark = "#5eead4")`.

---

    Code
      tip_font(case = "UPPER")
    Condition
      Error in `tip_font()`:
      ! `case` is not valid: `"UPPER"`.
      i It takes "upper", "lower", "title" or "none".

---

    Code
      tip_box(padding = "50%")
    Condition
      Error in `tip_box()`:
      ! `padding` is not valid: `"50%"`.
      i It takes a number of pixels from 0 up (text of whole digits is pixels too), text with a unit, "px", "em" or "rem", or a CSS variable.

---

    Code
      tip_font(weight = 750)
    Condition
      Error in `tip_font()`:
      ! `weight` is not valid: `750`.
      i It takes a number from 100 to 900 in steps of 100, or "normal" or "bold".

---

    Code
      tip_font(style = "oblique")
    Condition
      Error in `tip_font()`:
      ! `style` is not valid: `"oblique"`.
      i It takes "normal" or "italic".

---

    Code
      tip_font(tracking = 1)
    Condition
      Error in `tip_font()`:
      ! `tracking` is not valid: `1`.
      i It takes a number of em from -0.05 to 0.3.

---

    Code
      tip_font(lineheight = 3)
    Condition
      Error in `tip_font()`:
      ! `lineheight` is not valid: `3`.
      i It takes a number from 1 to 2.

---

    Code
      tip_font(family = "a; b")
    Condition
      Error in `tip_font()`:
      ! `family` is not valid: `"a; b"`.
      i It takes CSS `font-family` text (letters, digits, spaces and , . ' " ( ) # % _ + * - only) or a CSS variable.

---

    Code
      tip_base(shadow = "url(x)")
    Condition
      Error in `tip_base()`:
      ! `shadow` is not valid: `"url(x)"`.
      i It takes CSS `box-shadow` text or "none" (letters, digits, spaces and , . ' " ( ) # % _ + * - only) or a CSS variable.

---

    Code
      tip_box(bleed = "yes")
    Condition
      Error in `tip_box()`:
      ! `bleed` is not valid: `"yes"`.
      i It takes `TRUE` or `FALSE`.

# the helpers' errors and printing / say ... must be empty, and colour and color are one

    Code
      tip_box(bleeds = TRUE)
    Condition
      Error in `tip_box()`:
      ! `...` must be empty.
      x Not an argument: "bleeds".
      i The arguments are `fill`, `colour`, `border`, `radius`, `padding`, `bleed`, `font`, and `color`.

---

    Code
      tip_font(colour = "red", color = "blue")
    Condition
      Error in `tip_font()`:
      ! `colour` and `color` are both given.
      i They are the same argument: give one.

# the helpers' errors and printing / say what a rect's font takes

    Code
      tip_box(font = "Menlo")
    Condition
      Error in `tip_box()`:
      ! `font` takes a `tip_font()`.
      i Give `font = tip_font(family = "Menlo, monospace")`.

---

    Code
      tip_box(colour = "red", font = tip_font(colour = "blue"))
    Condition
      Error in `tip_box()`:
      ! `colour` is given twice: in `tip_box()` and in its `font = tip_font()`.
      i Give it once.

# the helpers' errors and printing / print each helper

    Code
      tip_base(fill = c("#ffffff", dark = "#1e293b"), size = 14)
    Output
      tip_base(fill = c(light = "#ffffff", dark = "#1e293b"), size = "14px")

---

    Code
      tip_font(weight = 700, case = "upper")
    Output
      tip_font(weight = 700, case = "upper")

---

    Code
      tip_box(fill = "#f1f5f9", font = tip_font(family = "Menlo, monospace"))
    Output
      tip_box(fill = "#f1f5f9", font = tip_font(family = "Menlo, monospace"))

