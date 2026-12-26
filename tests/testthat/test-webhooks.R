test_that("every case in testdata/webhooks.json verifies as expected", {
  skip_if(is.null(sdk_root), "testdata/webhooks.json not found (set BIOLAB_SDK_ROOT)")
  cases <- jsonlite::fromJSON(file.path(sdk_root, "testdata", "webhooks.json"),
                              simplifyVector = FALSE)
  expect_gt(length(cases$cases), 0)
  for (case in cases$cases) {
    headers <- list(
      `Webhook-Id` = case$id,
      `Webhook-Timestamp` = as.character(case$timestamp),
      `Webhook-Signature` = case$signature
    )
    run <- function() {
      verify_webhook(case$secret, headers, case$body,
                     tolerance = cases$toleranceSeconds, now = case$now)
    }
    if (isTRUE(case$valid)) {
      event <- run()
      expect_s3_class(event, "biolab_event")
      expect_equal(event$id, "evt_1", label = case$name)
      expect_equal(event$data$runId, "run_1", label = case$name)
      # The same body as bytes verifies too.
      expect_equal(verify_webhook(case$secret, headers, charToRaw(case$body),
                                  now = case$now)$type, "run.finished")
    } else {
      expect_error(run(), class = "biolab_webhook_error", label = case$name)
    }
  }
})

test_that("missing headers and a bad timestamp are rejected", {
  secret <- "whsec_AAECAwQFBgcICQoLDA0ODxAREhMUFRYX"
  expect_error(verify_webhook(secret, list(), "{}"), class = "biolab_webhook_error")
  expect_error(
    verify_webhook(secret, c(`webhook-id` = "e", `webhook-timestamp` = "soon",
                             `webhook-signature` = "v1,AAAA"), "{}"),
    class = "biolab_webhook_error"
  )
})
