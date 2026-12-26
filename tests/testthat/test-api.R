test_that("a client needs a key and never shows it", {
  withr::local_envvar(BIOLAB_API_KEY = "", BIOLAB_TEST_API_KEY = "")
  expect_error(biolab_client(), class = "biolab_config_error")
  expect_error(biolab_client(test = TRUE), "BIOLAB_TEST_API_KEY", class = "biolab_config_error")

  withr::local_envvar(BIOLAB_API_KEY = "blr_secret_live", BIOLAB_TEST_API_KEY = "blr_secret_test")
  live <- biolab_client()
  expect_equal(live$base_url, "https://api.biolab.run/v1")
  expect_equal(live$key(), "blr_secret_live")
  test <- biolab_client(test = TRUE)
  expect_equal(test$base_url, "https://test.biolab.run/api/public/v1")
  expect_equal(test$key(), "blr_secret_test")
  shown <- paste(capture.output(print(live), str(live)), collapse = "\n")
  expect_false(grepl("blr_secret_live", shown, fixed = TRUE))
  expect_equal(biolab_client("k", base_url = "http://x/v1/")$base_url, "http://x/v1")
})

test_that("me sends the key, the user agent and reads the record", {
  client <- test_client()
  server_reset()
  who <- me(client)
  expect_s3_class(who, "biolab_me")
  expect_equal(who$organisation$name, "Test lab")
  expect_equal(who$key$scopes, c("read", "webhooks"))
  expect_null(who$key$expires_at)
  log <- server_log()
  expect_equal(log[[1]]$authorization, "Bearer blr_test_key")
  expect_equal(log[[1]]$userAgent, "biolab-sdk-r/0.1.0")
})

test_that("a list returns one page and _all follows the cursor", {
  client <- test_client()
  server_reset()
  page <- list_workspaces(client, limit = 1)
  expect_s3_class(page, "biolab_page")
  expect_s3_class(page$data, "data.frame")
  expect_equal(page$data$id, "ws_1")
  expect_equal(page$data$sample_count, 2)
  expect_equal(page$next_cursor, "p2")

  second <- list_workspaces(client, after = page$next_cursor)
  expect_equal(second$data$id, "ws_2")
  expect_null(second$next_cursor)

  all <- list_workspaces_all(client)
  expect_equal(all$id, c("ws_1", "ws_2"))
  log <- server_log()
  expect_equal(log[[1]]$query$limit, "1")
  expect_equal(log[[2]]$query$after, "p2")
  expect_equal(log[[4]]$query$after, "p2")

  runs <- list_runs_all(client, "ws_1", "prj_1")
  expect_equal(runs$ref, c("R-0001", "R-0002"))
  expect_true("credits_charged" %in% names(runs))

  events <- list_events(client, type = "run.finished")
  expect_equal(events$last, "evt_1")
  expect_equal(events$data$data$runId, "run_1")
  expect_equal(list_events_all(client)$id, c("evt_1", "evt_2"))

  expect_equal(list_samples_all(client, "ws_1", "prj_1")$code, c("S-0001", "S-0002"))
  expect_equal(list_projects_all(client, "ws_1")$id, c("prj_1", "prj_2"))
  expect_equal(list_deliveries_all(client, "whk_1")$id, c("dlv_1", "dlv_2"))
  files <- list_files_all(client, "ws_1", "prj_1", "result", prefix = "out/")
  expect_equal(files$path, c("out/file1.txt", "out/file2.txt"))
  hooks <- list_webhooks(client)
  expect_equal(hooks$data$id, "whk_1")
  expect_null(hooks$next_cursor)
  expect_equal(nrow(list_webhooks_all(client)), 1)
})

test_that("path parameters are URL-encoded", {
  client <- test_client()
  server_reset()
  run <- get_run(client, "R 1/2")
  expect_s3_class(run, "biolab_run")
  expect_equal(run$ref, "R%201%2F2")
  expect_equal(server_log()[[1]]$path, "/v1/runs/R%201%2F2")

  expect_equal(get_workspace(client, "ws_1")$location, "us-central1")
  expect_equal(get_project(client, "ws_1", "prj_1")$workspace_id, "ws_1")
  expect_equal(get_sample_by_code(client, "ws_1", "prj_1", "S-0009")$code, "S-0009")
  expect_equal(stat_file(client, "ws_1", "prj_1", "result", "out/a b.txt")$path, "out/a b.txt")
  expect_equal(link_file(client, "ws_1", "prj_1", "result", "out/a.txt", expires_minutes = 5)$url,
               "https://storage.example.com/signed")
  log <- server_log()
  expect_equal(log[[4]]$query$code, "S-0009")
  expect_equal(log[[6]]$query$expiresMinutes, "5")
})

test_that("a POST sends its body", {
  client <- test_client()
  server_reset()
  reg <- register_sample(client, "ws_1", "prj_1", "S-0042", analysis = "Exome")
  expect_s3_class(reg, "biolab_sample_registration")
  expect_equal(reg$sample$code, "S-0042")
  expect_true(reg$created)
  log <- server_log()
  expect_equal(log[[1]]$method, "POST")
  expect_equal(log[[1]]$body, list(code = "S-0042", analysis = "Exome"))

  hook <- create_webhook(client, "LIMS", "https://lims.example.com/hook", "run.finished",
                         links = list(workspace_ids = "ws_1"), idempotency_key = "idem-1")
  expect_match(hook$secret, "^whsec_")
  log <- server_log()
  expect_equal(log[[2]]$body$events, list("run.finished"))
  expect_equal(log[[2]]$body$links$workspaceIds, list("ws_1"))
  expect_equal(log[[2]]$idempotencyKey, "idem-1")

  changed <- update_webhook(client, "whk_1", name = "Renamed", enabled = FALSE)
  expect_equal(changed$name, "Renamed")
  expect_false(changed$enabled)
  expect_equal(server_log()[[3]]$method, "PATCH")

  expect_null(delete_webhook(client, "whk_1"))
  expect_equal(send_test_event(client, "whk_1")$event_id, "evt_test")
  expect_match(rotate_webhook_secret(client, "whk_1")$secret, "^whsec_B")
  expect_equal(redeliver(client, "whk_1", "evt_7")$event_id, "evt_7")
  expect_equal(get_webhook(client, "whk_1")$health$state, "healthy")

  up <- start_upload(client, "ws_1", "prj_1", "drive", 5, "9a71bb4c", strrep("a", 64),
                     path = "in/hello.txt")
  expect_equal(up$transfer_id, "trf_1")
  expect_equal(resume_upload(client, "ws_1", "prj_1", "drive", 5, "9a71bb4c", strrep("a", 64),
                             "trf_9", path = "in/hello.txt")$offset, 2)
  done <- confirm_upload(client, "ws_1", "prj_1", "drive", 5, "9a71bb4c", strrep("a", 64),
                         "trf_9", path = "in/hello.txt")
  expect_true(done$ready)
  last <- server_log()
  last <- last[[length(last)]]
  expect_equal(last$body$transferId, "trf_9")
  expect_equal(last$body$size, 5)
})

test_that("API errors carry status, code and request id", {
  client <- test_client()
  server_reset()
  err <- expect_error(get_workspace(client, "ws_missing"), class = "biolab_api_error")
  expect_equal(err$status, 404L)
  expect_equal(err$code, "not_found")
  expect_equal(err$message, "No such record.")
  expect_equal(err$request_id, "req_test")
  expect_match(conditionMessage(err), "404 not_found")

  bad <- biolab_client("blr_wrong", base_url = client$base_url)
  err <- expect_error(me(bad), class = "biolab_api_error")
  expect_equal(err$status, 401L)
  expect_equal(err$code, "unauthorized")
  expect_false(grepl("blr_wrong", conditionMessage(err), fixed = TRUE))
})

test_that("429 is retried, and not when retries are off", {
  client <- test_client()
  server_reset()
  server_fail(429, 2)
  expect_equal(me(client)$organisation$id, "org_1")
  expect_length(server_log(), 3)

  server_reset()
  server_fail(429, 2)
  err <- expect_error(me(test_client(max_retries = 0)), class = "biolab_api_error")
  expect_equal(err$status, 429L)
  expect_equal(err$code, "rate_limited")

  # A POST without an idempotency key is not repeated.
  server_reset()
  server_fail(503, 1)
  expect_error(send_test_event(client, "whk_1"), class = "biolab_api_error")
  expect_length(server_log(), 1)
  server_reset()
  server_fail(503, 1)
  expect_equal(send_test_event(client, "whk_1", idempotency_key = "k1")$event_id, "evt_test")
  server_reset()
  server_fail(500, 1)
  expect_true(register_sample(client, "ws_1", "prj_1", "S-0001")$created)
  server_reset()
})

test_that("a network failure is its own error", {
  dead <- biolab_client("blr_test_key", base_url = "http://127.0.0.1:9/v1", timeout = 5)
  expect_error(me(dead), class = "biolab_network_error")
})

test_that("downloadFile returns the range and the helper checks the CRC32C", {
  client <- test_client()
  server_reset()
  bytes <- download_file(client, "ws_1", "prj_1", "result", "out/file1.txt",
                         "1700000000000000", 1, 3)
  expect_equal(rawToChar(bytes), "ell")
  log <- server_log()
  expect_equal(log[[1]]$range, "bytes=1-3")
  expect_equal(log[[1]]$query$generation, "1700000000000000")

  dest <- withr::local_tempfile()
  st <- download_file_to(client, "ws_1", "prj_1", "result", "out/file1.txt", dest, chunk_size = 2)
  expect_equal(readBin(dest, "raw", 100), charToRaw("hello"))
  expect_equal(st$crc32c, "9a71bb4c")
  expect_false(file.exists(paste0(dest, ".part")))
  ranges <- vapply(server_log()[-1], function(x) x$range %||% "", character(1))
  expect_equal(ranges[-1], c("bytes=0-1", "bytes=2-3", "bytes=4-4"))

  con <- rawConnection(raw(0), "wb")
  download_file_to(client, "ws_1", "prj_1", "result", "out/file1.txt", con)
  expect_equal(rawToChar(rawConnectionValue(con)), "hello")
  close(con)
  expect_error(download_file(client, "ws_1", "prj_1", "result", "x", "1", 0, 16 * 1024^2),
               class = "biolab_config_error")
})
