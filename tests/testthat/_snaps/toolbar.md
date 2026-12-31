# tip_toolbar() / says what it takes and where the range comes from

    Code
      tip_toolbar(offset = 20)
    Condition
      Error in `tip_toolbar()`:
      ! `offset` is 20, which is not a whole number from -16 to 8.
      i How far the button area sits in from the tip's top and end edges, in px. Below 0 it sits over the edge (half outside at about minus half a button), and a floating tip keeps that much more room from the window's top and end edges.
    Code
      tip_toolbar(chip = "yes")
    Condition
      Error in `tip_toolbar()`:
      ! `chip` is not right: Must be of type 'logical flag', not 'character'
      i Give `TRUE`, `FALSE` or `NULL`.
    Code
      tip_toolbar(shape = "round")
    Condition
      Error in `tip_toolbar()`:
      ! `...` must be empty.
      x Not an argument: "shape".
      i The arguments are `offset`, `chip`, `rounded`, and `icons`.
    Code
      tip_style(toolbar = TRUE)
    Condition
      Error in `tip_style()`:
      ! `toolbar` must be made with `tip_toolbar()`, not `TRUE`.
      i Give `tip_toolbar(offset = , chip = , rounded = , icons = )`, or `NULL` to inherit.

