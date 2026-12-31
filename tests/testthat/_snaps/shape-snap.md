# the shape's error / says which shapes there are, and the close one

    Code
      tip_style(shape = "pil")
    Condition
      Error in `tip_style()`:
      ! `shape` is "pil", which is not a shape.
      i The choices are "card", "cut", "pill", "offset", "edge". Did you mean "pill"?

---

    Code
      tip_shape("block")
    Condition
      Error in `tip_shape()`:
      ! `type` is "block", which is not a shape.
      i The choices are "card", "cut", "pill", "offset", "edge".

---

    Code
      tip_shape("card", intensity = 0.5)
    Condition
      Error in `tip_shape()`:
      ! Shape "card" has no `intensity`.
      i Leave `intensity` out (`NULL`), or choose one of "offset", "cut", "edge", "pill".

---

    Code
      tip_shape(intensity = 2)
    Condition
      Error in `tip_shape()`:
      ! `intensity` is 2, which is outside -1 to 1.
      i Give a number from -1 (subtlest) through 0 (the engine's usual size) to 1 (boldest).

