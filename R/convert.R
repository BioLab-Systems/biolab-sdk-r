# Turning the API's JSON into R values. The API's camelCase names become
# snake_case, except inside an event's `data`, whose keys are the sender's
# own and are kept as sent.

preserved_fields <- c("data")

to_snake <- function(x) {
  if (is.null(x)) return(x)
  x <- gsub("([a-z0-9])([A-Z])", "\\1_\\2", x, perl = TRUE)
  x <- gsub("([A-Z]+)([A-Z][a-z])", "\\1_\\2", x, perl = TRUE)
  tolower(x)
}

to_camel <- function(x) {
  if (is.null(x)) return(x)
  gsub("_([a-z0-9])", "\\U\\1", x, perl = TRUE)
}

snake_names <- function(x) {
  if (!is.list(x)) return(x)
  nm <- names(x)
  for (i in seq_along(x)) {
    if (is.null(nm) || !(nm[[i]] %in% preserved_fields)) {
      if (!is.null(x[[i]])) x[[i]] <- snake_names(x[[i]])
    }
  }
  if (!is.null(nm)) names(x) <- to_snake(nm)
  x
}

camel_names <- function(x) {
  if (!is.list(x)) return(x)
  for (i in seq_along(x)) if (!is.null(x[[i]])) x[[i]] <- camel_names(x[[i]])
  if (!is.null(names(x))) names(x) <- to_camel(names(x))
  x
}

# The parsed JSON (lists only) goes back through jsonlite once, so arrays of
# scalars become vectors and arrays of objects become data frames exactly as
# jsonlite would have made them from the text.
simplify <- function(x) {
  jsonlite::fromJSON(to_json(x), simplifyVector = TRUE)
}

as_record <- function(x, kind) {
  if (is.null(x)) return(invisible(NULL))
  out <- snake_names(simplify(x))
  if (is.list(out) && !is.data.frame(out)) {
    class(out) <- c(paste0("biolab_", kind), "biolab_record")
  }
  out
}

items_frame <- function(items) {
  if (length(items) == 0) return(data.frame())
  df <- simplify(unname(items))
  if (!is.data.frame(df)) df <- as.data.frame(df, stringsAsFactors = FALSE)
  snake_names(df)
}

as_page <- function(x) {
  page <- list(
    data = items_frame(x$data),
    next_cursor = scalar_or_null(x[["next"]])
  )
  if (!is.null(x$last) || "last" %in% names(x)) page$last <- scalar_or_null(x$last)
  class(page) <- "biolab_page"
  page
}

#' @export
print.biolab_record <- function(x, ...) {
  cat("<", class(x)[[1]], ">\n", sep = "")
  utils::str(unclass(x), give.attr = FALSE, no.list = TRUE)
  invisible(x)
}

#' @export
print.biolab_page <- function(x, ...) {
  cat("<biolab_page> ", nrow(x$data), " item(s); next_cursor: ",
      x$next_cursor %||% "NULL (last page)", "\n", sep = "")
  if (!is.null(x$last)) cat("last: ", x$last, "\n", sep = "")
  if (nrow(x$data) > 0) print(x$data)
  invisible(x)
}

# Fetches one page as parsed JSON.
fetch_page <- function(client, path, query) {
  biolab_request(client, "GET", path, query = query)
}

list_page <- function(client, path, query) {
  as_page(fetch_page(client, path, query))
}

# Follows `next` as `after` until it is null and returns every item as one
# data frame. Items are kept as parsed JSON until the end so pages whose
# records carry different optional fields still bind into one frame.
list_all <- function(client, path, query) {
  items <- list()
  after <- query$after
  seen <- character()
  repeat {
    query$after <- after
    page <- fetch_page(client, path, query)
    items <- c(items, page$data)
    nxt <- scalar_or_null(page[["next"]])
    if (is.null(nxt) || !nzchar(nxt)) break
    if (nxt %in% seen) {
      stop(config_error(paste0("The API returned the cursor '", nxt, "' twice; stopping.")))
    }
    seen <- c(seen, nxt)
    after <- nxt
  }
  items_frame(items)
}
