# the join's errors and warning / say which size a join takes

    Code
      tip_join("arrow", size = 9.5)
    Condition
      Error in `tip_join()`:
      ! `size` is 9.5, which a join of "arrow" cannot take.
      i A size for "arrow" is a whole number from 8 to 12 (px).

---

    Code
      tip_join("curve", size = 6)
    Condition
      Error in `tip_join()`:
      ! `size` is 6, which a join of "curve" cannot take.
      i A size for "curve" is a number (decimals allowed) from 1 to 4 (px).

# the join's errors and warning / say which anchors there are

    Code
      tip_join(anchor = "middle")
    Condition
      Error in `tip_join()`:
      ! `anchor` is "middle", which is not an anchor.
      i The choices are "center", "start", "end", "auto".

# the join's errors and warning / say which size fits when type is left out

    Code
      tip_join(size = 6)
    Condition
      Error in `tip_join()`:
      ! `size` is 6, which no join can take.
      i Give 8 to 12 (whole) for an arrow, 1 to 4 for a line, leader or curve (px).

# the join's errors and warning / say which colours are valid

    Code
      tip_join(colour = "not-a-colour")
    Condition
      Error in `tip_join()`:
      ! `colour` is not valid: `"not-a-colour"`.
      i It takes a colour name, hex, `rgb()` or `rgba()` text, three numbers from 0 to 255, or a CSS variable; or a light and dark pair such as `c(light = "#0f766e", dark = "#5eead4")`.

# the join's errors and warning / warn when a join colour has low contrast on the tip fill

    Code
      tip_join("line", colour = "#eeeeee")
    Condition
      Warning in `tip_join()`:
      In light mode the join's colour `#eeeeee` on the tip's fill `#f8f8f8` has contrast 1.09:1.
      i A join needs 3:1. The colours are kept; change the join colour or the fill.
    Output
      tip_join("line", colour = "#eeeeee")

# the join's errors and warning / say a join of none has no size

    Code
      tip_join("none", size = 3)
    Condition
      Warning in `tip_join()`:
      `size` is ignored: a join of "none" has no size.
      i Give a size with a join of "arrow", "line", "leader", "curve".
    Output
      tip_join("none")

# the join's errors and warning / print as the call that makes it

    Code
      print(tip_join("leader", size = 2.5, anchor = "auto"))
    Output
      tip_join("leader", size = 2.5, anchor = "auto")

---

    Code
      print(tip_join(colour = c(light = "#1D4ED8", dark = "#93C5FD")))
    Output
      tip_join(colour = c(light = "#1d4ed8", dark = "#93c5fd"))

