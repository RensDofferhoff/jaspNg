# Sandbox-safe execution guards for external CRAN routines:
# single-core scoping, leak-free null graphics device, and quiet output capture.

#' Evaluate `expr` under sandbox-safe guards for external CRAN calls.
#'
#' @param expr Expression to evaluate in the caller's lexical frame (forced via `force(expr)`).
#' @param single_core Logical; when `TRUE`, scopes `options(mc.cores = 1L)` and restores
#'   the previous value on exit.
#' @param null_device Logical; when `TRUE`, opens a temporary `grDevices::pdf(file = NULL)`
#'   device so incidental base-R plotting calls never create `Rplots.pdf` or touch the
#'   caller's active graphics device. On exit, closes ONLY the temporary device opened
#'   here (if still open) and restores the previous active device if it was open.
#' @param quiet Logical; when `TRUE`, suppresses standard output via
#'   `utils::capture.output(..., type = "output")` and messages via `suppressMessages()`
#'   while returning the evaluated value of `expr` (including `NULL` and visibility).
#' @param suppress_warnings Logical; when `TRUE`, wraps evaluation in `suppressWarnings()`
#'   while preserving `NULL`, visibility, caller-frame lexical scoping, and errors.
#' @return The evaluated value of `expr` (preserving visibility).
#' @export
jasp_with_sandbox_guards <- function(expr,
                                     single_core = TRUE,
                                     null_device = TRUE,
                                     quiet = FALSE,
                                     suppress_warnings = FALSE) {
  if (isTRUE(single_core)) {
    old_mc <- options(mc.cores = 1L)
    on.exit(options(old_mc), add = TRUE)
  }

  if (isTRUE(null_device)) {
    prev_dev <- as.integer(grDevices::dev.cur())
    grDevices::pdf(file = NULL)
    null_dev <- as.integer(grDevices::dev.cur())
    on.exit({
      devs <- grDevices::dev.list()
      if (!is.null(devs) && null_dev > 1L && null_dev != prev_dev &&
          (null_dev %in% as.integer(devs))) {
        try(grDevices::dev.off(which = null_dev), silent = TRUE)
      }
      devs_after <- grDevices::dev.list()
      if (prev_dev > 1L && !is.null(devs_after) &&
          (prev_dev %in% as.integer(devs_after))) {
        try(grDevices::dev.set(which = prev_dev), silent = TRUE)
      }
    }, add = TRUE)
  }

  if (isTRUE(quiet)) {
    res_box <- new.env(parent = emptyenv())
    res_box$value <- NULL
    res_box$visible <- TRUE
    utils::capture.output(
      suppressMessages({
        vis <- if (isTRUE(suppress_warnings)) {
          suppressWarnings(withVisible(force(expr)))
        } else {
          withVisible(force(expr))
        }
        res_box$value <- vis$value
        res_box$visible <- isTRUE(vis$visible)
      }),
      type = "output"
    )
    if (res_box$visible) return(res_box$value)
    return(invisible(res_box$value))
  }

  vis <- if (isTRUE(suppress_warnings)) {
    suppressWarnings(withVisible(force(expr)))
  } else {
    withVisible(force(expr))
  }
  if (isTRUE(vis$visible)) vis$value else invisible(vis$value)
}
