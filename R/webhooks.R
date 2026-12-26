#' Verify a webhook delivery
#'
#' Checks a delivery's Standard Webhooks signature as BioLab.run makes it
#' and returns the parsed event. The signed content is
#' `<webhook-id>.<webhook-timestamp>.<raw body>`, signed with HMAC-SHA256
#' using the base64 key after `whsec_`. The `webhook-signature` header may
#' hold several `v1,<base64>` signatures separated by spaces (after a secret
#' is rotated); one match is enough. Comparison is constant-time.
#'
#' Pass the body exactly as received, before any JSON parsing: re-encoding
#' it changes the bytes and the signature no longer matches.
#'
#' @param secret The endpoint's signing secret, `whsec_...`.
#' @param headers The request headers, as a named list or named character
#'   vector. Names are matched without regard to case.
#' @param body The raw request body, as a raw vector or a single string.
#' @param tolerance Seconds the `webhook-timestamp` may differ from `now`.
#' @param now The current time, as `POSIXct` or seconds since 1970.
#' @return The event as a `biolab_event` record (`id`, `type`, `created_at`,
#'   `workspace_id`, `project_id`, `data`). Raises a `biolab_webhook_error`
#'   when the delivery does not verify.
#' @export
#' @examples
#' \dontrun{
#' event <- verify_webhook(Sys.getenv("BIOLAB_WEBHOOK_SECRET"), headers, body)
#' if (event$type == "run.finished") message("Run done: ", event$data$runId)
#' }
verify_webhook <- function(secret, headers, body, tolerance = 300, now = Sys.time()) {
  fail <- function(msg) stop(biolab_condition("biolab_webhook_error", msg))

  if (!is.character(secret) || length(secret) != 1 || !nzchar(secret)) {
    fail("The webhook secret is missing.")
  }
  key <- tryCatch(
    openssl::base64_decode(sub("^whsec_", "", secret)),
    error = function(e) NULL
  )
  if (is.null(key) || length(key) == 0) fail("The webhook secret is not valid base64 after whsec_.")

  h <- as.list(headers)
  names(h) <- tolower(names(h))
  get <- function(name) {
    v <- h[[name]]
    if (is.null(v) || length(v) == 0 || is.na(v[[1]]) || !nzchar(v[[1]])) {
      fail(paste0("The ", name, " header is missing."))
    }
    as.character(v[[1]])
  }
  id <- get("webhook-id")
  ts_text <- get("webhook-timestamp")
  sig_header <- get("webhook-signature")

  if (!grepl("^[0-9]+$", ts_text)) fail("The webhook-timestamp header is not a number of seconds.")
  ts <- as.numeric(ts_text)
  if (abs(as.numeric(now) - ts) > tolerance) {
    fail("The webhook-timestamp is outside the tolerance; the delivery may be replayed.")
  }

  body_raw <- if (is.raw(body)) body else charToRaw(enc2utf8(paste(body, collapse = "")))
  signed <- c(charToRaw(paste0(id, ".", ts_text, ".")), body_raw)
  expected <- as.raw(openssl::sha256(signed, key = key))

  matched <- FALSE
  for (part in strsplit(trimws(sig_header), " +")[[1]]) {
    comma <- regexpr(",", part, fixed = TRUE)
    if (comma < 1) next
    if (substr(part, 1, comma - 1) != "v1") next
    given <- tryCatch(openssl::base64_decode(substring(part, comma + 1)),
                      error = function(e) raw(0))
    if (constant_time_equal(given, expected)) matched <- TRUE
  }
  if (!matched) fail("No webhook signature matched.")

  event <- tryCatch(jsonlite::fromJSON(rawToChar(body_raw), simplifyVector = FALSE),
                    error = function(e) fail("The webhook body is not JSON."))
  as_record(event, "event")
}

# Compares every byte whatever the first difference, so timing does not show
# how much of a forged signature was right.
constant_time_equal <- function(a, b) {
  if (length(a) != length(b) || length(a) == 0) return(FALSE)
  sum(as.integer(xor(a, b))) == 0
}
