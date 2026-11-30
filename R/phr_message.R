#' @title Emit a Shiny-Aware IPHRA Message
#' @description
#' Displays an informational message in the console or via a Shiny notification
#' and records it in the session log.
#'
#' @param message Informational message text.
#' @param origin Optional name of the originating function.
#'
#' @return Invisibly returns `NULL`.
#' @export
phr_message <- function(message, origin = NULL) {

  message <- paste(as.character(message), collapse = " ")

  full_msg <- paste0(
    "[PHR::Message] ",
    if (!is.null(origin)) paste0("In `", origin, "`: ") else "",
    message
  )
  if (isTRUE(getOption("phrutils.log_messages", FALSE))) {
    phr_log("info", full_msg, origin, source = "message")
  }
  phr_notify(full_msg, type = "message")
  invisible(NULL)
}
