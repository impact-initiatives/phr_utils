#' @title Register a Log Sink for phrutils Events
#' @description
#' A log sink is a function that receives every event recorded by
#' [phr_error()], [phr_warning()], [phr_message()] and failed [phr_try()] /
#' [phr_try_step()] calls. The sink is called synchronously, at the moment the
#' event happens, so the destination (e.g. an application session log) is
#' updated in real time. Without a sink nothing extra happens.
#'
#' The sink is stored per R process. Applications serving several concurrent
#' users should have the sink resolve its target per call (e.g. through
#' `shiny::getDefaultReactiveDomain()`).
#'
#' @param fn A function with signature
#'   `function(level, origin, message, hint, source)`, or `NULL` to remove the
#'   current sink. `level` is `"error"`, `"warning"` or `"info"`; `source` is
#'   `"error"`, `"warning"`, `"message"` or `"try_return"` (a failure returned
#'   by `phr_try(on_error = "return")`, e.g. from `phr_try_step()`).
#'
#' @return Invisibly returns the previously registered sink (or `NULL`).
#' @export
phr_set_log_sink <- function(fn = NULL) {
  if (!is.null(fn) && !is.function(fn)) {
    stop("`fn` must be a function or NULL.", call. = FALSE)
  }
  previous <- .phr_env$log_sink
  .phr_env$log_sink <- fn
  invisible(previous)
}

#' Dispatch an event to the registered log sink
#'
#' Never throws: a failing sink must not disturb error handling. Events raised
#' while the sink itself is running are ignored.
#' @noRd
phr_log <- function(level, message, origin = NULL, hint = NULL, source = level) {
  sink_fn <- .phr_env$log_sink
  if (is.null(sink_fn) || isTRUE(.phr_env$log_sink_busy)) {
    return(invisible(NULL))
  }
  .phr_env$log_sink_busy <- TRUE
  on.exit(.phr_env$log_sink_busy <- FALSE, add = TRUE)
  try(
    sink_fn(level = level, origin = origin, message = message, hint = hint, source = source),
    silent = TRUE
  )
  invisible(NULL)
}
