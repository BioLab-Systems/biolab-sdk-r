#' Parameters shared by the API functions
#'
#' @param client A client from [biolab_client()].
#' @param ws_id Workspace id, `ws_...`.
#' @param prj_id Project id, `prj_...`.
#' @param whk_id Webhook endpoint id, `whk_...`.
#' @param limit Most items on one page, or `NULL` for the API's default.
#' @param after The cursor from the previous page's `next_cursor`, or `NULL`
#'   for the first page.
#' @param area Storage area of a project: `"result"` or `"drive"` (and
#'   `"sample"` for sample uploads).
#' @param idempotency_key Optional key sent as the `Idempotency-Key` header.
#'   Giving one also lets the call be retried after a 429 or 5xx answer.
#' @name biolab_params
#' @keywords internal
NULL

# Pages ---------------------------------------------------------------------

#' Which organisation and key this is
#'
#' operationId: me
#'
#' @inheritParams biolab_params
#' @return A `biolab_me` record with `organisation` (`id`, `name`, `slug`)
#'   and `key` (`id`, `name`, `scopes`, `expires_at`, ...).
#' @export
#' @examples
#' \dontrun{
#' me(biolab_client())$organisation$name
#' }
me <- function(client) {
  as_record(biolab_request(client, "GET", "/me"), "me")
}

#' List workspaces
#'
#' operationId: listWorkspaces
#'
#' Needs the `read` scope. `list_workspaces()` returns one page;
#' `list_workspaces_all()` follows the cursor and returns every workspace.
#'
#' @inheritParams biolab_params
#' @return `list_workspaces()`: a `biolab_page`, a list with `data` (a data
#'   frame, one row per workspace) and `next_cursor` (pass it as `after`;
#'   `NULL` on the last page). `list_workspaces_all()`: one data frame.
#' @export
#' @examples
#' \dontrun{
#' client <- biolab_client()
#' page <- list_workspaces(client, limit = 50)
#' all <- list_workspaces_all(client)
#' }
list_workspaces <- function(client, limit = NULL, after = NULL) {
  list_page(client, "/workspaces", list(limit = limit, after = after))
}

#' @rdname list_workspaces
#' @export
list_workspaces_all <- function(client, limit = NULL) {
  list_all(client, "/workspaces", list(limit = limit))
}

#' Get a workspace
#'
#' operationId: getWorkspace
#'
#' Needs the `read` scope.
#'
#' @inheritParams biolab_params
#' @return A `biolab_workspace` record.
#' @export
get_workspace <- function(client, ws_id) {
  as_record(biolab_request(client, "GET", build_path(I("/workspaces/"), ws_id)), "workspace")
}

#' List a workspace's projects
#'
#' operationId: listProjects
#'
#' Needs the `read` scope.
#'
#' @inheritParams list_workspaces
#' @inheritParams biolab_params
#' @return `list_projects()`: a `biolab_page`; `list_projects_all()`: one data
#'   frame of every project.
#' @export
list_projects <- function(client, ws_id, limit = NULL, after = NULL) {
  list_page(client, build_path(I("/workspaces/"), ws_id, I("/projects")),
            list(limit = limit, after = after))
}

#' @rdname list_projects
#' @export
list_projects_all <- function(client, ws_id, limit = NULL) {
  list_all(client, build_path(I("/workspaces/"), ws_id, I("/projects")),
           list(limit = limit))
}

#' Get a project
#'
#' operationId: getProject
#'
#' Needs the `read` scope.
#'
#' @inheritParams biolab_params
#' @return A `biolab_project` record.
#' @export
get_project <- function(client, ws_id, prj_id) {
  as_record(biolab_request(client, "GET", project_path(ws_id, prj_id)), "project")
}

project_path <- function(ws_id, prj_id, rest = "") {
  build_path(I("/workspaces/"), ws_id, I("/projects/"), prj_id, I(rest))
}

#' List a project's samples
#'
#' operationId: listSamples
#'
#' Needs the `read` scope.
#'
#' @inheritParams biolab_params
#' @return `list_samples()`: a `biolab_page`; `list_samples_all()`: one data
#'   frame of every sample.
#' @export
list_samples <- function(client, ws_id, prj_id, limit = NULL, after = NULL) {
  list_page(client, project_path(ws_id, prj_id, "/samples"),
            list(limit = limit, after = after))
}

#' @rdname list_samples
#' @export
list_samples_all <- function(client, ws_id, prj_id, limit = NULL) {
  list_all(client, project_path(ws_id, prj_id, "/samples"), list(limit = limit))
}

#' Register an opaque sample accession
#'
#' operationId: registerSample
#'
#' Needs the `samples` scope. Repeating the same code returns the existing
#' sample, so the call is retried after a 429 or 5xx answer. Patient
#' information is prohibited: the code must be an opaque accession.
#'
#' @inheritParams biolab_params
#' @param code The sample's accession code.
#' @param analysis Optional: `"Exome"`, `"Genome"` or `"Re-annotation"`. It
#'   must match an existing sample's analysis.
#' @return A `biolab_sample_registration` record with `sample` and `created`
#'   (`FALSE` when the code already existed).
#' @export
register_sample <- function(client, ws_id, prj_id, code, analysis = NULL) {
  body <- compact(list(code = code, analysis = analysis))
  as_record(biolab_request(client, "POST", project_path(ws_id, prj_id, "/samples"),
                           body = body, retry_post = TRUE),
            "sample_registration")
}

#' Find a sample by exact accession
#'
#' operationId: getSampleByCode
#'
#' Needs the `read` scope.
#'
#' @inheritParams biolab_params
#' @param code The exact accession code.
#' @return A `biolab_sample` record.
#' @export
get_sample_by_code <- function(client, ws_id, prj_id, code) {
  as_record(biolab_request(client, "GET", project_path(ws_id, prj_id, "/samples/by-code"),
                           query = list(code = code)),
            "sample")
}

# Files ---------------------------------------------------------------------

#' List project files
#'
#' operationId: listFiles
#'
#' Needs both `read` and `files:list` scopes. Lists `result` or `drive`
#' objects under an optional flat path prefix.
#'
#' @inheritParams biolab_params
#' @param prefix Optional path prefix.
#' @return `list_files()`: a `biolab_page` whose rows have `area`, `path`,
#'   `size`, `generation`, `crc32c` and `updated`; `list_files_all()`: one
#'   data frame of every file.
#' @export
list_files <- function(client, ws_id, prj_id, area, prefix = NULL, limit = NULL,
                       after = NULL) {
  list_page(client, project_path(ws_id, prj_id, "/files"),
            list(area = area, prefix = prefix, limit = limit, after = after))
}

#' @rdname list_files
#' @export
list_files_all <- function(client, ws_id, prj_id, area, prefix = NULL, limit = NULL) {
  list_all(client, project_path(ws_id, prj_id, "/files"),
           list(area = area, prefix = prefix, limit = limit))
}

#' Get project file metadata
#'
#' operationId: statFile
#'
#' Needs both `read` and `files:list` scopes. Use the generation, size and
#' CRC32C to resume and verify a download.
#'
#' @inheritParams biolab_params
#' @param path Object path relative to the project's storage area.
#' @return A `biolab_project_file` record.
#' @export
stat_file <- function(client, ws_id, prj_id, area, path) {
  as_record(biolab_request(client, "GET", project_path(ws_id, prj_id, "/files/stat"),
                           query = list(area = area, path = path)),
            "project_file")
}

#' Get a signed download link for one project file
#'
#' operationId: linkFile
#'
#' Needs `read`, `files:list` and `files:download` scopes. Anyone who has the
#' link can download the file until it expires and it cannot be withdrawn,
#' so treat it like a password.
#'
#' @inheritParams stat_file
#' @param expires_minutes Optional lifetime of the link in minutes.
#' @return A `biolab_project_file_link` record with `url`, `expires_at`,
#'   `size` and `generation`.
#' @export
link_file <- function(client, ws_id, prj_id, area, path, expires_minutes = NULL) {
  as_record(biolab_request(client, "GET", project_path(ws_id, prj_id, "/files/link"),
                           query = list(area = area, path = path,
                                        expiresMinutes = expires_minutes)),
            "project_file_link")
}

#' Download a project file range
#'
#' operationId: downloadFile
#'
#' Needs `read`, `files:list` and `files:download` scopes. Asks for one
#' inclusive byte range of at most 16 MiB, pinned to the generation from
#' [stat_file()]. To fetch a whole file with checks, use [download_file_to()].
#'
#' @inheritParams stat_file
#' @param generation The generation from [stat_file()].
#' @param start First byte, counted from 0.
#' @param end Last byte, inclusive.
#' @return A raw vector of the bytes.
#' @export
#' @examples
#' \dontrun{
#' st <- stat_file(client, "ws_1", "prj_1", "result", "out/report.txt")
#' first_kib <- download_file(client, "ws_1", "prj_1", "result", st$path,
#'                            st$generation, 0, 1023)
#' }
download_file <- function(client, ws_id, prj_id, area, path, generation, start, end) {
  if (!is.numeric(start) || !is.numeric(end) || length(start) != 1 || length(end) != 1 ||
      is.na(start) || is.na(end) || start < 0 || end < start) {
    stop(config_error("start and end must be byte offsets with 0 <= start <= end."))
  }
  if (end - start + 1 > max_range) {
    stop(config_error("A range may hold at most 16 MiB."))
  }
  biolab_request(
    client, "GET", project_path(ws_id, prj_id, "/files/download"),
    query = list(area = area, path = path, generation = as.character(generation)),
    headers = list(Range = sprintf("bytes=%.0f-%.0f", start, end)),
    raw = TRUE
  )
}

# Uploads -------------------------------------------------------------------

upload_body <- function(area, size, crc32c, sha256, path, code, name, transfer_id = NULL) {
  compact(list(
    area = area, size = size, crc32c = crc32c, sha256 = sha256,
    transferId = transfer_id, path = path, code = code, name = name
  ))
}

#' Start, recover or confirm an upload
#'
#' operationId: startUpload
#'
#' Needs `read` and `files:upload` for Drive, or `read` and `samples:upload`
#' for samples. An upload never replaces an existing object. Repeating the
#' same request recovers the identical upload, so these calls are retried
#' after a 429 or 5xx answer. Sending the bytes to the storage session is not
#' part of this version of the package.
#'
#' For a Drive file give `area = "drive"` and `path`; for a sample FASTQ give
#' `area = "sample"`, `code` and `name`.
#'
#' @inheritParams biolab_params
#' @param size Size of the complete file in bytes.
#' @param crc32c CRC32C of the complete file, 8 lowercase hex digits (see
#'   [crc32c()]).
#' @param sha256 SHA-256 of the complete file, 64 lowercase hex digits.
#' @param path Drive path, for `area = "drive"`.
#' @param code Sample accession, for `area = "sample"`.
#' @param name FASTQ basename with the accession and R1 or R2, for
#'   `area = "sample"`.
#' @return A `biolab_upload_state` record: `state`, `transfer_id`,
#'   `session_url` and `offset` while in progress; `size`, `crc32c`,
#'   `generation` and `ready` once complete.
#' @export
start_upload <- function(client, ws_id, prj_id, area, size, crc32c, sha256,
                         path = NULL, code = NULL, name = NULL) {
  as_record(biolab_request(client, "POST", project_path(ws_id, prj_id, "/uploads/start"),
                           body = upload_body(area, size, crc32c, sha256, path, code, name),
                           retry_post = TRUE),
            "upload_state")
}

#' Recover upload progress
#'
#' operationId: resumeUpload
#'
#' Reauthorises a transfer and recovers its current offset, using the
#' original request and the `transfer_id` from [start_upload()].
#'
#' @inheritParams start_upload
#' @param transfer_id The `transfer_id` from [start_upload()].
#' @return A `biolab_upload_state` record.
#' @export
resume_upload <- function(client, ws_id, prj_id, area, size, crc32c, sha256,
                          transfer_id, path = NULL, code = NULL, name = NULL) {
  as_record(biolab_request(client, "POST", project_path(ws_id, prj_id, "/uploads/resume"),
                           body = upload_body(area, size, crc32c, sha256, path, code, name,
                                              transfer_id),
                           retry_post = TRUE),
            "upload_state")
}

#' Confirm a completed upload
#'
#' operationId: confirmUpload
#'
#' Checks the stored object's size and CRC32C against the original request.
#'
#' @inheritParams resume_upload
#' @return A `biolab_upload_state` record.
#' @export
confirm_upload <- function(client, ws_id, prj_id, area, size, crc32c, sha256,
                           transfer_id, path = NULL, code = NULL, name = NULL) {
  as_record(biolab_request(client, "POST", project_path(ws_id, prj_id, "/uploads/confirm"),
                           body = upload_body(area, size, crc32c, sha256, path, code, name,
                                              transfer_id),
                           retry_post = TRUE),
            "upload_state")
}

# Runs and events -------------------------------------------------------------

#' List a project's pipeline runs, newest first
#'
#' operationId: listRuns
#'
#' Needs the `read` scope.
#'
#' @inheritParams biolab_params
#' @return `list_runs()`: a `biolab_page`; `list_runs_all()`: one data frame
#'   of every run.
#' @export
list_runs <- function(client, ws_id, prj_id, limit = NULL, after = NULL) {
  list_page(client, project_path(ws_id, prj_id, "/runs"), list(limit = limit, after = after))
}

#' @rdname list_runs
#' @export
list_runs_all <- function(client, ws_id, prj_id, limit = NULL) {
  list_all(client, project_path(ws_id, prj_id, "/runs"), list(limit = limit))
}

#' Get a pipeline run by its number
#'
#' operationId: getRun
#'
#' Needs the `read` scope.
#'
#' @inheritParams biolab_params
#' @param ref The run's number, for example `"R-0003"`.
#' @return A `biolab_run` record.
#' @export
get_run <- function(client, ref) {
  as_record(biolab_request(client, "GET", build_path(I("/runs/"), ref)), "run")
}

#' List events, oldest first
#'
#' operationId: listEvents
#'
#' Needs the `read` scope. Keep the `last` id you handled and pass it as
#' `after` to catch up, for example after a webhook receiver was down.
#'
#' @inheritParams biolab_params
#' @param type Optional event type, for example `"run.finished"`.
#' @return `list_events()`: a `biolab_page` that also has `last`;
#'   `list_events_all()`: one data frame of every event.
#' @export
list_events <- function(client, limit = NULL, after = NULL, type = NULL) {
  list_page(client, "/events", list(limit = limit, after = after, type = type))
}

#' @rdname list_events
#' @export
list_events_all <- function(client, after = NULL, type = NULL, limit = NULL) {
  list_all(client, "/events", list(limit = limit, after = after, type = type))
}

# Webhooks --------------------------------------------------------------------

#' List webhook endpoints
#'
#' operationId: listWebhooks
#'
#' Needs the `webhooks` scope.
#'
#' @inheritParams biolab_params
#' @return `list_webhooks()`: a `biolab_page`; `list_webhooks_all()`: one data
#'   frame of every endpoint.
#' @export
list_webhooks <- function(client, limit = NULL, after = NULL) {
  list_page(client, "/webhooks", list(limit = limit, after = after))
}

#' @rdname list_webhooks
#' @export
list_webhooks_all <- function(client, limit = NULL) {
  list_all(client, "/webhooks", list(limit = limit))
}

links_body <- function(links) {
  if (is.null(links)) return(NULL)
  links <- camel_names(links)
  if (!is.null(links$workspaceIds)) links$workspaceIds <- as.list(links$workspaceIds)
  if (!is.null(links$projects)) {
    p <- links$projects
    if (is.data.frame(p)) p <- lapply(seq_len(nrow(p)), function(i) as.list(p[i, , drop = FALSE]))
    links$projects <- lapply(p, camel_names)
  }
  links
}

#' Add a webhook endpoint
#'
#' operationId: createWebhook
#'
#' Needs the `webhooks` scope. The answer holds the signing `secret` once;
#' keep it for [verify_webhook()].
#'
#' @inheritParams biolab_params
#' @param name A name for the endpoint.
#' @param url An https address on port 443 with a public name.
#' @param events Character vector of event types, for example
#'   `c("run.finished", "run.failed")`.
#' @param links Optional list limiting the endpoint to workspaces and
#'   projects: `list(workspace_ids = c("ws_1"), projects = list(list(workspace_id = "ws_1", project_id = "prj_1")))`.
#'   Both empty means every workspace.
#' @return A `biolab_webhook` record including `secret`.
#' @export
create_webhook <- function(client, name, url, events, links = NULL,
                           idempotency_key = NULL) {
  body <- compact(list(name = name, url = url, events = as.list(events),
                       links = links_body(links)))
  as_record(biolab_request(client, "POST", "/webhooks", body = body,
                           headers = idem(idempotency_key),
                           retry_post = !is.null(idempotency_key)),
            "webhook")
}

idem <- function(key) if (is.null(key)) list() else list(`Idempotency-Key` = key)

#' Get a webhook endpoint
#'
#' operationId: getWebhook
#'
#' Needs the `webhooks` scope.
#'
#' @inheritParams biolab_params
#' @return A `biolab_webhook` record.
#' @export
get_webhook <- function(client, whk_id) {
  as_record(biolab_request(client, "GET", build_path(I("/webhooks/"), whk_id)), "webhook")
}

#' Change a webhook endpoint
#'
#' operationId: updateWebhook
#'
#' Needs the `webhooks` scope. Only the arguments given are changed.
#'
#' @inheritParams create_webhook
#' @inheritParams biolab_params
#' @param enabled `TRUE` or `FALSE` to switch the endpoint on or off.
#' @return The changed `biolab_webhook` record.
#' @export
update_webhook <- function(client, whk_id, name = NULL, url = NULL, events = NULL,
                           enabled = NULL, links = NULL, idempotency_key = NULL) {
  body <- compact(list(
    name = name, url = url,
    events = if (!is.null(events)) as.list(events),
    enabled = enabled, links = links_body(links)
  ))
  if (length(body) == 0) body <- structure(list(), names = character())
  as_record(biolab_request(client, "PATCH", build_path(I("/webhooks/"), whk_id),
                           body = body, headers = idem(idempotency_key),
                           retry_post = !is.null(idempotency_key)),
            "webhook")
}

#' Delete a webhook endpoint
#'
#' operationId: deleteWebhook
#'
#' Needs the `webhooks` scope.
#'
#' @inheritParams biolab_params
#' @return `NULL`, invisibly.
#' @export
delete_webhook <- function(client, whk_id) {
  biolab_request(client, "DELETE", build_path(I("/webhooks/"), whk_id))
  invisible(NULL)
}

#' Send a test event now
#'
#' operationId: sendTestEvent
#'
#' Needs the `webhooks` scope.
#'
#' @inheritParams biolab_params
#' @return A list with `event_id`.
#' @export
send_test_event <- function(client, whk_id, idempotency_key = NULL) {
  as_record(biolab_request(client, "POST", build_path(I("/webhooks/"), whk_id, I("/test")),
                           headers = idem(idempotency_key),
                           retry_post = !is.null(idempotency_key)),
            "event_ref")
}

#' Make a new signing secret
#'
#' operationId: rotateWebhookSecret
#'
#' Needs the `webhooks` scope. For a while deliveries carry signatures made
#' with both the old and the new secret, so receivers can switch over.
#'
#' @inheritParams biolab_params
#' @return A `biolab_webhook` record including the new `secret`.
#' @export
rotate_webhook_secret <- function(client, whk_id, idempotency_key = NULL) {
  as_record(biolab_request(client, "POST",
                           build_path(I("/webhooks/"), whk_id, I("/rotate-secret")),
                           headers = idem(idempotency_key),
                           retry_post = !is.null(idempotency_key)),
            "webhook")
}

#' List an endpoint's deliveries, newest first
#'
#' operationId: listDeliveries
#'
#' Needs the `webhooks` scope.
#'
#' @inheritParams biolab_params
#' @return `list_deliveries()`: a `biolab_page`; `list_deliveries_all()`: one
#'   data frame of every delivery.
#' @export
list_deliveries <- function(client, whk_id, limit = NULL, after = NULL) {
  list_page(client, build_path(I("/webhooks/"), whk_id, I("/deliveries")),
            list(limit = limit, after = after))
}

#' @rdname list_deliveries
#' @export
list_deliveries_all <- function(client, whk_id, limit = NULL) {
  list_all(client, build_path(I("/webhooks/"), whk_id, I("/deliveries")),
           list(limit = limit))
}

#' Deliver an event again
#'
#' operationId: redeliver
#'
#' Needs the `webhooks` scope.
#'
#' @inheritParams biolab_params
#' @param evt_id Event id, `evt_...`.
#' @return A list with `event_id`.
#' @export
redeliver <- function(client, whk_id, evt_id, idempotency_key = NULL) {
  as_record(biolab_request(client, "POST",
                           build_path(I("/webhooks/"), whk_id, I("/deliveries/"), evt_id,
                                      I("/redeliver")),
                           headers = idem(idempotency_key),
                           retry_post = !is.null(idempotency_key)),
            "event_ref")
}
