sdk_version <- "0.1.0"
user_agent <- paste0("biolab-sdk-r/", sdk_version)
live_url <- "https://api.biolab.run/v1"
test_url <- "https://test.biolab.run/api/public/v1"

#' Make a BioLab.run API client
#'
#' The client holds the API key, the address and the retry settings that
#' every other function in the package takes as its first argument. A client
#' made without a key is an error here rather than at the first call.
#'
#' @param api_key An API key (`blr_...`). By default read from the
#'   `BIOLAB_API_KEY` environment variable, or `BIOLAB_TEST_API_KEY` when
#'   `test = TRUE`.
#' @param test `TRUE` to use the test platform,
#'   `https://test.biolab.run/api/public/v1`, instead of
#'   `https://api.biolab.run/v1`.
#' @param base_url Overrides the address chosen by `test`, for example a
#'   local stand-in server.
#' @param timeout Seconds to wait for each answer.
#' @param max_retries How many times a call answered with 429, 500, 502, 503
#'   or 504 is tried again. `0` turns retries off.
#' @return A `biolab_client` object. Printing it never shows the key.
#' @seealso [biolab_errors] for what the functions raise.
#' @export
#' @examples
#' \dontrun{
#' client <- biolab_client()                 # reads BIOLAB_API_KEY
#' test <- biolab_client(test = TRUE)        # reads BIOLAB_TEST_API_KEY
#' }
biolab_client <- function(api_key = Sys.getenv(if (isTRUE(test)) "BIOLAB_TEST_API_KEY" else "BIOLAB_API_KEY"),
                          test = FALSE, base_url = NULL, timeout = 60,
                          max_retries = 3) {
  env_name <- if (isTRUE(test)) "BIOLAB_TEST_API_KEY" else "BIOLAB_API_KEY"
  if (is.null(api_key) || length(api_key) != 1 || is.na(api_key) ||
      !is.character(api_key) || !nzchar(api_key)) {
    stop(config_error(paste0(
      "No BioLab.run API key: pass api_key or set ", env_name, "."
    )))
  }
  if (!is.numeric(timeout) || length(timeout) != 1 || is.na(timeout) || timeout <= 0) {
    stop(config_error("timeout must be a positive number of seconds."))
  }
  if (!is.numeric(max_retries) || length(max_retries) != 1 || is.na(max_retries) ||
      max_retries < 0) {
    stop(config_error("max_retries must be 0 or more."))
  }
  url <- base_url %||% if (isTRUE(test)) test_url else live_url
  url <- sub("/+$", "", url)
  structure(
    list(
      base_url = url,
      timeout = timeout,
      max_retries = as.integer(max_retries),
      # The key lives in a closure so that print(), str() and a saved
      # workspace dump of the client do not show it.
      key = key_holder(api_key)
    ),
    class = "biolab_client"
  )
}

key_holder <- function(key) {
  force(key)
  function() key
}

#' @export
print.biolab_client <- function(x, ...) {
  cat("<biolab_client>\n")
  cat("  base_url:    ", x$base_url, "\n", sep = "")
  cat("  timeout:     ", x$timeout, " s\n", sep = "")
  cat("  max_retries: ", x$max_retries, "\n", sep = "")
  invisible(x)
}

check_client <- function(client) {
  if (!inherits(client, "biolab_client")) {
    stop(config_error("client must be made with biolab_client()."))
  }
}
