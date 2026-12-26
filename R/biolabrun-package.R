#' biolabrun: client for the BioLab.run public API
#'
#' Make a client with [biolab_client()], then call one function per API
#' operation, each taking the client first: [me()], [list_workspaces()],
#' [get_run()], [register_sample()], [create_webhook()] and so on. Every list
#' function returns one page (`data` as a data frame and `next_cursor`), and
#' has an `_all()` variant that follows the cursor and returns one data frame.
#' [download_file_to()] fetches a whole file in verified ranges and
#' [verify_webhook()] checks a delivery's signature.
#'
#' @keywords internal
"_PACKAGE"
