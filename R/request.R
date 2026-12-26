retry_statuses <- c(429L, 500L, 502L, 503L, 504L)

# Percent-encodes everything outside RFC 3986's unreserved set, so a "/" or
# a space in an id stays inside its own path segment.
encode_segment <- function(x) {
  if (is.null(x) || length(x) != 1 || is.na(x)) {
    stop(config_error("A path parameter is missing."))
  }
  bytes <- charToRaw(enc2utf8(as.character(x)))
  keep <- bytes %in% unreserved_bytes
  out <- character(length(bytes))
  out[keep] <- rawToChar(bytes[keep], multiple = TRUE)
  out[!keep] <- paste0("%", toupper(as.character(bytes[!keep])))
  paste(out, collapse = "")
}

unreserved_bytes <- charToRaw(
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-._~"
)

build_path <- function(...) {
  parts <- list(...)
  paste0(vapply(seq_along(parts), function(i) {
    p <- parts[[i]]
    if (inherits(p, "AsIs")) as.character(p) else encode_segment(p)
  }, character(1)), collapse = "")
}

query_value <- function(x) {
  if (is.logical(x)) return(if (isTRUE(x)) "true" else "false")
  if (is.numeric(x)) return(format(x, scientific = FALSE, trim = TRUE))
  as.character(x)
}

compact <- function(x) x[!vapply(x, is.null, logical(1))]

# One API call: retries, error conditions and JSON decoding. `retry_post`
# says whether a POST or PATCH may be repeated (an idempotency key was given
# or the API documents the operation as safe to repeat).
biolab_request <- function(client, method, path, query = list(), body = NULL,
                           headers = list(), retry_post = FALSE,
                           raw = FALSE) {
  check_client(client)
  query <- compact(query)
  url <- paste0(client$base_url, path)
  req <- httr2::request(url)
  req <- httr2::req_method(req, method)
  req <- httr2::req_headers(
    req,
    Authorization = paste("Bearer", client$key()),
    Accept = if (raw) "application/octet-stream" else "application/json"
  )
  req <- httr2::req_user_agent(req, user_agent)
  if (length(headers)) req <- do.call(httr2::req_headers, c(list(req), headers))
  if (length(query)) {
    req <- do.call(httr2::req_url_query, c(list(req), lapply(query, query_value)))
  }
  if (!is.null(body)) {
    req <- httr2::req_body_raw(req, to_json(body), type = "application/json")
  } else if (method %in% c("POST", "PATCH", "PUT")) {
    req <- httr2::req_body_raw(req, "", type = "application/json")
  }
  req <- httr2::req_timeout(req, client$timeout)
  # Status codes are judged below, so httr2 must not turn them into errors.
  req <- httr2::req_error(req, is_error = function(resp) FALSE)

  may_retry <- method %in% c("GET", "PUT", "DELETE", "HEAD") || isTRUE(retry_post)
  attempt <- 0L
  repeat {
    resp <- perform(req)
    status <- httr2::resp_status(resp)
    if (status %in% retry_statuses && may_retry && attempt < client$max_retries) {
      Sys.sleep(retry_delay(resp, attempt))
      attempt <- attempt + 1L
      next
    }
    break
  }
  if (status >= 400) stop(error_from(resp))
  if (raw) return(resp_bytes(resp))
  bytes <- resp_bytes(resp)
  if (status == 204 || length(bytes) == 0) return(NULL)
  jsonlite::fromJSON(rawToChar(bytes), simplifyVector = FALSE)
}

perform <- function(req) {
  tryCatch(
    httr2::req_perform(req),
    error = function(e) {
      text <- conditionMessage(e)
      timed_out <- grepl("timeout|timed out", text, ignore.case = TRUE)
      cls <- if (timed_out) c("biolab_timeout_error", "biolab_network_error") else "biolab_network_error"
      stop(structure(
        class = c(cls, "biolab_error", "error", "condition"),
        list(
          message = paste0(
            if (timed_out) "BioLab.run API call timed out: " else "BioLab.run API could not be reached: ",
            text
          ),
          call = NULL, parent = e
        )
      ))
    }
  )
}

resp_bytes <- function(resp) {
  if (!httr2::resp_has_body(resp)) return(raw(0))
  httr2::resp_body_raw(resp)
}

retry_delay <- function(resp, attempt) {
  after <- suppressWarnings(as.numeric(httr2::resp_header(resp, "Retry-After") %||% NA))
  if (!is.na(after) && after >= 0) return(min(after, 60))
  base <- min(8, 0.5 * 2^attempt)
  base * stats::runif(1, 0.5, 1)
}

error_from <- function(resp) {
  status <- httr2::resp_status(resp)
  body <- tryCatch(
    jsonlite::fromJSON(rawToChar(resp_bytes(resp)), simplifyVector = FALSE),
    error = function(e) NULL
  )
  err <- if (is.list(body)) body$error else NULL
  if (!is.list(err)) err <- list()
  api_error(
    status,
    code = scalar_or_null(err$code),
    message = scalar_or_null(err$message),
    field = scalar_or_null(err$field),
    request_id = scalar_or_null(err$requestId) %||% httr2::resp_header(resp, "X-Request-Id")
  )
}

scalar_or_null <- function(x) if (is.null(x) || length(x) == 0) NULL else as.character(x[[1]])

to_json <- function(x) {
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null",
                                digits = NA))
}
