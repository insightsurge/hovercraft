# What the package keeps between calls: the process's own environment, and the running Shiny session, whose `userData`
# holds what one session defines or draws.

package_state <- new.env(parent = emptyenv())

#' The Shiny session that is running, or NULL outside one (and when Shiny is not installed).
#' @noRd
current_session <- function() {
  # nocov start: Shiny is installed wherever the package is tested; without it there is no session to find
  if (!requireNamespace("shiny", quietly = TRUE)) {
    return(NULL)
  }
  # nocov end
  shiny::getDefaultReactiveDomain()
}
