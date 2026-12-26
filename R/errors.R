# Every condition the package raises inherits from "biolab_error", so a caller
# can catch all of them at once or one kind at a time.

biolab_condition <- function(subclass, message, ..., call = NULL) {
  structure(
    class = c(subclass, "biolab_error", "error", "condition"),
    list(message = message, call = call, ...)
  )
}

#' Errors raised by biolabrun
#'
#' Every error the package raises is an R condition that inherits from
#' `biolab_error`, so `tryCatch(..., biolab_error = ...)` catches all of them.
#'
#' * `biolab_api_error`: the API answered with a status that is not 2xx. The
#'   condition has `status` (HTTP status), `code` (for example `not_found`),
#'   `message`, `field` (the request field at fault, or `NULL`) and
#'   `request_id` (from the body, or the `X-Request-Id` header when the body
#'   has none). Quote the request id when asking for support.
#' * `biolab_network_error`: no answer arrived (connection refused, DNS
#'   failure). A timeout is a `biolab_timeout_error`, which is also a
#'   `biolab_network_error`.
#' * `biolab_config_error`: the client was made without an API key, or an
#'   argument is not usable.
#' * `biolab_integrity_error`: a downloaded file's size or CRC32C does not
#'   match what the API reported.
#' * `biolab_webhook_error`: a webhook delivery failed verification.
#'
#' The API key is never part of any error message.
#'
#' @name biolab_errors
#' @aliases biolab_error biolab_api_error biolab_network_error
#'   biolab_timeout_error biolab_config_error biolab_integrity_error
#'   biolab_webhook_error
#' @examples
#' \dontrun{
#' client <- biolab_client()
#' tryCatch(
#'   get_workspace(client, "ws_missing"),
#'   biolab_api_error = function(e) {
#'     message(e$status, " ", e$code, " (request ", e$request_id, ")")
#'   }
#' )
#' }
NULL

api_error <- function(status, code = NULL, message = NULL, field = NULL,
                      request_id = NULL) {
  if (is.null(code) || !nzchar(code)) code <- paste0("http_", status)
  if (is.null(message) || !nzchar(message)) message <- paste("HTTP status", status)
  # `message` holds the API's own words, as the contract names it;
  # conditionMessage() below adds the status, code and request id for printing.
  biolab_condition(
    "biolab_api_error", message,
    status = as.integer(status), code = code, field = field,
    request_id = request_id
  )
}

#' @export
conditionMessage.biolab_api_error <- function(c) {
  text <- sprintf("BioLab.run API error %s %s: %s", c$status, c$code, c$message)
  if (!is.null(c$field)) text <- paste0(text, " (field ", c$field, ")")
  if (!is.null(c$request_id)) text <- paste0(text, " [request ", c$request_id, "]")
  text
}

config_error <- function(message) biolab_condition("biolab_config_error", message)

`%||%` <- function(x, y) if (is.null(x)) y else x
