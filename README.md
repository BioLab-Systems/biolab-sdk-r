# biolabrun: R client for the BioLab.run API

The R package for the [BioLab.run](https://biolab.run) public API: workspaces,
projects, samples, pipeline runs, events, project files, uploads and webhook
endpoints, plus checked downloads and webhook signature verification. It
behaves like [the other BioLab.run SDKs](https://docs.biolab.run/development/sdks/).

Version 0.1.0. Apache License 2.0. R 4.1 or later.

## Install

The package is not on CRAN yet. From a checkout of this repository:

```sh
Rscript -e 'install.packages(c("httr2", "jsonlite", "openssl"))'
R CMD INSTALL r        # from the repository root
```

## Example

```r
library(biolabrun)
client <- biolab_client()                       # reads BIOLAB_API_KEY
list_workspaces(client)$data                    # first page, as a data frame
runs <- list_runs_all(client, "ws_1", "prj_1")  # every run, one data frame
event <- verify_webhook(Sys.getenv("BIOLAB_WEBHOOK_SECRET"), headers, body)
```

`biolab_client(test = TRUE)` talks to the test platform and reads
`BIOLAB_TEST_API_KEY`; `base_url` points it anywhere else. The key is never
printed or put in an error message.

## How it maps the API

- One function per operation, in snake_case, the client first and path
  parameters next: `get_workspace(client, ws_id)`,
  `list_samples(client, ws_id, prj_id, limit = NULL, after = NULL)`,
  `register_sample(client, ws_id, prj_id, code, analysis = NULL)`. The API's
  `me` operation is `me(client)`.
- Field names become snake_case (`sampleCount` is `sample_count`). The keys
  inside an event's `data` are kept as sent (`event$data$runId`).
- A single record is a list with a class such as `biolab_run`.
- A list function returns one page: a list with `data` (a data frame) and
  `next_cursor`, to pass as `after`. R cannot use `next` as a field name
  with `$`, which is why it is `next_cursor` here. `list_events()` also has
  `last`. Each list has an `_all()` variant (`list_workspaces_all()`,
  `list_runs_all()`, ...) that follows the cursor and returns one data frame.
- Errors are R conditions that inherit from `biolab_error`:
  `biolab_api_error` (with `status`, `code`, `message`, `field`,
  `request_id`), `biolab_network_error` and its `biolab_timeout_error`,
  `biolab_config_error`, `biolab_integrity_error` and `biolab_webhook_error`.
  See `?biolab_errors`.
- 429, 500, 502, 503 and 504 are retried up to `max_retries` times (3 by
  default), waiting `Retry-After` or 0.5 s × 2^attempt with jitter, at most
  8 s. POST and PATCH are retried only with an `idempotency_key` or for the
  operations the API documents as safe to repeat (`register_sample()` and
  the three upload calls).
- `download_file()` fetches one byte range; `download_file_to()` fetches a
  whole file in ranges of at most 16 MiB pinned to one generation and checks
  its CRC32C. `crc32c()` computes the checksum the upload calls ask for.

## Dependencies

- **httr2**: HTTP. R has no standard HTTP client good enough for timeouts,
  headers and binary bodies; httr2 is the maintained one, on curl.
- **jsonlite**: JSON in and out, and turning lists of records into data
  frames.
- **openssl**: HMAC-SHA256 and base64 for webhook verification.

CRC32C is written in base R, so it needs nothing else. Tests also use
testthat, processx (to start the stand-in server) and withr.

## Tests

The tests start the shared stand-in API, `../testserver/server.py`, so they
need `python3`, and read the shared webhook cases from
`../testdata/webhooks.json`. They find both by walking up from the working
directory, or from `BIOLAB_SDK_ROOT`; without them those tests are skipped.

```sh
cd r
Rscript -e 'testthat::test_local()'
# or the full package check:
R CMD build . && BIOLAB_SDK_ROOT=$PWD/.. R CMD check --no-manual biolabrun_0.1.0.tar.gz
```

`roxygen2::roxygenise()` regenerates `NAMESPACE` and `man/` from the comments
in `R/`.
