# a tip that holds an output and cannot pin / names the fix for rows, and for cells, which cannot pin

    Code
      warning(rows)
    Condition
      Warning in `tip_table()`:
      The tip holds the Shiny output "chart" but cannot pin, and a click in a tip that is not pinned closes it.
      i Give the rows `tip_spec(pin = TRUE)`, and the table an `id`: the tip then pins once the pointer rests in it.
      i Or give `tip_spec(pin = FALSE)` if the output is only to look at.
      This warning is displayed once per session.

