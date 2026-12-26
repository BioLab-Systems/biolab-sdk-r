max_range <- 16 * 1024^2

#' Download a whole project file with checks
#'
#' Reads the file's size, generation and CRC32C with [stat_file()], then
#' fetches it with [download_file()] in ranges of at most 16 MiB, all pinned
#' to that generation, and compares the CRC32C at the end. A file changed on
#' the server during the download fails with a 412 `biolab_api_error`
#' rather than mixing two versions.
#'
#' When `dest` is a path the bytes go to `<dest>.part`, which is renamed to
#' `dest` only after the size and CRC32C match; on a failure the `.part` file
#' is left for you to inspect or remove.
#'
#' @inheritParams stat_file
#' @param dest A file path, or a connection opened for binary writing (an
#'   unopened connection is opened with `"wb"` and closed again).
#' @param chunk_size Bytes per range, at most 16 MiB.
#' @return Invisibly, the `biolab_project_file` record from [stat_file()].
#' @export
#' @examples
#' \dontrun{
#' download_file_to(client, "ws_1", "prj_1", "result", "out/sample.vcf.gz",
#'                  "sample.vcf.gz")
#' }
download_file_to <- function(client, ws_id, prj_id, area, path, dest,
                             chunk_size = max_range) {
  if (!is.numeric(chunk_size) || chunk_size < 1 || chunk_size > max_range) {
    stop(config_error("chunk_size must be between 1 byte and 16 MiB."))
  }
  st <- stat_file(client, ws_id, prj_id, area, path)
  size <- as.numeric(st$size)
  expected <- tolower(st$crc32c)

  to_path <- is.character(dest)
  if (to_path) {
    part <- paste0(dest, ".part")
    con <- file(part, "wb")
  } else if (inherits(dest, "connection")) {
    con <- dest
    if (!isOpen(con)) {
      open(con, "wb")
      on.exit(close(con), add = TRUE)
    }
  } else {
    stop(config_error("dest must be a file path or a connection."))
  }

  state <- crc32c_init()
  offset <- 0
  tryCatch({
    while (offset < size) {
      end <- min(offset + chunk_size, size) - 1
      bytes <- download_file(client, ws_id, prj_id, area, st$path, st$generation, offset, end)
      if (length(bytes) == 0) break
      writeBin(bytes, con)
      state <- crc32c_update(state, bytes)
      offset <- offset + length(bytes)
    }
  }, finally = if (to_path) close(con))

  got <- crc32c_hex(state)
  if (offset != size || got != expected) {
    stop(biolab_condition(
      "biolab_integrity_error",
      sprintf("Downloaded %s did not match: %.0f of %.0f bytes, CRC32C %s, expected %s.",
              st$path, offset, size, got, expected),
      expected_crc32c = expected, actual_crc32c = got,
      expected_size = size, actual_size = offset
    ))
  }
  if (to_path && !file.rename(part, dest)) {
    stop(config_error(paste0("Could not rename ", part, " to ", dest, ".")))
  }
  invisible(st)
}
