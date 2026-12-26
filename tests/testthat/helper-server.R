# The stand-in API and the webhook cases live beside the SDKs, outside this
# package, so they are found by walking up from the working directory (or
# from BIOLAB_SDK_ROOT). Tests that need them are skipped when they are not
# there, for example when the package is checked on its own.

find_sdk_root <- function() {
  env <- Sys.getenv("BIOLAB_SDK_ROOT")
  if (nzchar(env) && file.exists(file.path(env, "testserver", "server.py"))) return(env)
  dir <- normalizePath(getwd(), mustWork = FALSE)
  repeat {
    if (file.exists(file.path(dir, "testserver", "server.py")) &&
        file.exists(file.path(dir, "testdata", "webhooks.json"))) return(dir)
    parent <- dirname(dir)
    if (identical(parent, dir)) return(NULL)
    dir <- parent
  }
}

sdk_root <- find_sdk_root()

server_env <- new.env()

test_server <- function() {
  skip_if(is.null(sdk_root), "testserver/server.py not found (set BIOLAB_SDK_ROOT)")
  skip_if_not_installed("processx")
  python <- Sys.which("python3")
  skip_if(!nzchar(python), "python3 not found")
  if (is.null(server_env$proc) || !server_env$proc$is_alive()) {
    proc <- processx::process$new(python, c(file.path(sdk_root, "testserver", "server.py"), "0"),
                                  stdout = "|", stderr = "|")
    # poll_io also returns for stderr or a partial line, so keep reading until the
    # port line arrives; a busy machine can take a few seconds to start Python.
    line <- character()
    deadline <- Sys.time() + 20
    while (!length(line) && Sys.time() < deadline && proc$is_alive()) {
      proc$poll_io(1000)
      line <- proc$read_output_lines(n = 1)
    }
    port <- sub("^listening on ", "", line)
    if (!length(port) || !grepl("^[0-9]+$", port)) stop("The test server did not start.")
    server_env$proc <- proc
    server_env$url <- paste0("http://127.0.0.1:", port)
    withr::defer(proc$kill(), envir = testthat::teardown_env())
  }
  server_env$url
}

test_client <- function(...) {
  url <- test_server()
  biolab_client("blr_test_key", base_url = paste0(url, "/v1"), ...)
}

server_reset <- function() {
  httr2::req_perform(httr2::req_method(httr2::request(paste0(test_server(), "/__control/reset")), "POST"))
}

server_fail <- function(status, count) {
  url <- sprintf("%s/__control/fail?status=%d&count=%d", test_server(), status, count)
  httr2::req_perform(httr2::req_method(httr2::request(url), "POST"))
}

server_log <- function() {
  resp <- httr2::req_perform(httr2::request(paste0(test_server(), "/__log")))
  jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = FALSE)
}
