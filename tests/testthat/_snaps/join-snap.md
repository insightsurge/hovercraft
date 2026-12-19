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

