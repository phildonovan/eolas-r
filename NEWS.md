# eolas 1.15.2

* **Non-UTF-8 response headers.** `eolas_get()` no longer fails with
  `Unexpected content type "NA"` when a response header contains a raw Latin-1
  byte. RBNZ attribution strings included a copyright sign that Starlette sends
  as Latin-1; under httr2 that byte made header parsing drop the whole block,
  including `Content-Type`. Header bytes that are not valid UTF-8 are read as
  Latin-1, and a missing content type falls back to the body (or the format
  that was requested) instead of aborting. The attribution text is decoded to
  UTF-8.
* **Freshness glossary.** `?eolas_freshness` defines `last_refreshed_at` (when
  eolas last wrote the table), `data_max_date` (the latest observation),
  `refresh_cadence` (how often the source publishes, not the pipeline
  schedule), `observation_frequency` (the time grain of the rows), and the
  bulk `freshness` parameter (which snapshot file, not how recent the data is).
* Package description and README now say about 2,200 datasets. The live
  catalogue is past the old "1,500+" wording.

# eolas 1.15.1

* **API key stays on the API host.** The client no longer sends your `X-API-Key` header
  when a request is redirected to a different host, or from https to http on the same
  host. libcurl, which httr2 uses, only drops `Authorization` and `Cookie` on a
  cross-host redirect, so before this fix the key would have followed a redirect
  anywhere. All eight places that build a request now go through one builder,
  `.eolas_request()`, which turns libcurl's redirect following off; the client follows
  redirects itself (up to 10) and drops the key on any hop that leaves the API origin.
  A same-host https redirect, such as the canonical bulk redirect, still carries the
  key. The key is also marked redacted, so httr2 never prints it. No eolas endpoint
  redirects off `api.eolas.nz` today, so this is a hardening fix, not a response to a
  leak.
* webfakes is now in Suggests, for the redirect tests.

# eolas 1.15.0

* Official Enterprise reader: a Postgres store behind `eolas_get()`, selected with `EOLAS_STORE=postgres` and `EOLAS_POSTGRES_URI`. If the URI is missing, the client fails clearly and does not fall back to the file library. RPostgres is in Suggests. Official reads require a live, organisation-bound Enterprise key, cached for 4 hours, and fail closed on a rolled-back wall clock. `eolas_get()` pushes down `start` / `end` / `limit` and resolves physical names through the official manifest. `eolas_official_load()` writes a snapshot (data frame) under `pg_advisory_xact_lock`, with catalog and NOTICE rows. `eolas_sync_bulk` and `eolas_get_local` are not Enterprise-gated.

# eolas 1.14.2

* Maintainer and author is now Phil Donovan <phil@eolas.nz>.

# eolas 1.14.1

* **Retries.** Requests that get HTTP 429 or a 5xx are now retried up to 3 attempts in
  total, waiting for the server's `Retry-After` when it sends one (otherwise 1s, then
  2s). A `Retry-After` longer than 30 seconds is not waited for and the error comes
  straight back. Trial-allowance refusals (`trial_soft_cap`) and 401/403/404 are never
  retried. Set `options(eolas.retry_max_tries = 1)` to turn retries off.
* **One failure, one request.** The Arrow attempt no longer re-sends as JSON after a
  401, 403, 404, 429 or 5xx. It falls back to JSON only when the server says it cannot
  serve Arrow (400, 406, 415, 422, 501).
* **Error classes.** Auth and HTTP errors now carry condition classes, all inheriting
  `eolas_error`: `eolas_auth_error` (401, 403, and a missing key),
  `eolas_not_found_error` (404), `eolas_rate_limit_error` (429, with `$retry_after`),
  and `eolas_http_error` for every other status (with `$status`). Plan errors keep
  `eolas_plan_error` and now also inherit `eolas_http_error`. Catch the lot with
  `tryCatch(..., eolas_error = function(e) ...)`.
* **Dataset-name snapshot refreshed** (1,539 names, 28 Nov 2026). Added 9 names and
  removed 7 retired ones. `scripts/regen_catalog_snapshot.R` regenerates it, and the
  pre-release and release-tag workflows now fail if it is out of date.
* **Docs and metadata.** Package title and description say "data API". Added
  `_pkgdown.yml` listing every exported function (CI checks it stays complete).
  Removed the unused `httptest2` from Suggests.

# eolas 1.14.0

* **Pro trial notices.** The server's `X-Eolas-Notice` header (trial row cap and
  end date, "large pulls are paginated and slow on trial", Free-plan sunset) is
  now shown once per R session as a warning of class `eolas_plan_notice`.
  Silence it with `suppressWarnings(..., classes = "eolas_plan_notice")`.
* **`eolas_key_save()` / `eolas_key_status()`** print your plan and any trial
  notice (via `GET /v1/me`). This is best effort: offline it is skipped
  silently, and `EOLAS_NO_NOTICE=1` turns it off.
* **`eolas_plan_error` condition.** Plan refusals now abort with class
  `eolas_plan_error`, which carries `$code`, `$status` and `$upgrade_url`.
  `bulk_not_in_plan` (403) means bulk and the changelog aren't in the trial.
  `trial_expired` (402) means the trial has ended and metadata still works.
  `trial_soft_cap` (429) means the trial allowance is used up. Catch it with
  `tryCatch(..., eolas_plan_error = function(e) ...)`.

# eolas 1.13.0

* **Default API host is `https://api.eolas.nz`.** `EOLAS_BASE_URL` still overrides
  it. `https://api.eolas.fyi` keeps serving. Signup, pricing, and docs links point
  at `eolas.nz`. `support@eolas.fyi` is unchanged. Version moves 1.11.0 -> 1.13.0
  to line up with `eolas-data`.

* **Plan-cap truncation is now visible.** `eolas_get()` / `eolas_download()` read the
  server's `X-Eolas-Truncated` / `X-Plan-Row-Cap` headers. A capped response now
  warns, stamps `eolas_meta(df)$truncated` / `$row_cap`, prints `TRUNCATED` in the
  dataset header, and says explicitly that `limit = N` on a capped slice is the
  latest N *within* that file-order slice, not the dataset's most recent N.
  Previously the 50k Free-plan slice was returned silently as if it were the whole
  table. `eolas_download()` also now actually forwards `limit` (it read a
  non-existent field and dropped it). (C22)
* **`eolas_sync_bulk()` stamps the snapshot actually received.** The sidecar and
  `current_snapshot_id` now come from `X-Snapshot-Version` on the final GET response
  (after any 302 to the monthly artifact), not from the HEAD, which reports the live
  id even when the live artifact is not materialised. A redirect that lands on the
  artifact already on disk is reported as `"unchanged"` with no body download. New
  `freshness_resolved` result field and sidecar `head_snapshot_id` /
  `freshness_resolved` fields. (C23)
* **Client mirror of the live-data 413 guard matches the server rule (2026-08-30).**
  On a >100,000-row or geometry table with no `start`/`end` date filter the API
  now serves a live pull only as a slice of `0 < limit <= 10000` rows; `NULL`,
  `0` and anything larger are refused alike (a positive `limit` was never a
  server-side back door). `.eolas_live_pull_blocked()` gains `limit =` and the new
  `.eolas_live_slice_allowed()` encodes the exception, so
  `eolas_get(name, limit = 50000)` on such a table is served from the bulk cache
  and trimmed client-side instead of erroring with 413. `eolas_download()` docs
  corrected: only `1..10000` is accepted on those tables. (C2/C3 client mirror)

# eolas 1.11.0

* **`eolas_pivot_longer()` / `eolas_pivot_wider()` — client-side long/wide reshape.**
  Explicit functions (never called automatically by `eolas_get()`). They read the new
  server-side `layout` metadata (`long`/`wide`/`feature`/`entity` plus id/value/measure
  columns) and **refuse rather than guess** -- an error when a table has no layout
  metadata, or a `feature`/`entity` layout, or a geometry column present (the discipline
  that removed `eolas_plot()`). `eolas_pivot_longer()` reattaches each measure's
  `series_id` on the melt; `eolas_pivot_wider()` aborts on non-unique
  `(id, names_from)` keys (with a `values_fn` escape hatch) instead of silently making
  list-columns. Both re-declare the reshaped frame's new layout so `longer`<->`wider`
  round-trips. Version jumps 1.9.1 -> 1.11.0 to re-align with `eolas-data`.

# eolas 1.9.1

* **`geometry = FALSE` now skips the column at READ time, not after.** Previously
  the whole Parquet was read -- including the WKT -- and the column was dropped
  afterwards, paying the full parse and peak memory for data immediately
  discarded. `eolas_get_local()` now passes a `col_select` projection to
  `arrow::read_parquet()`, so those column chunks are never decoded, and the
  entire sf/sfarrow/WKB conversion path is skipped. Geometry is typically ~95% of
  a spatial layer's bytes.
* The cached file is unchanged -- one artifact still serves both variants, so
  upgrading a non-spatial read back to spatial re-reads the same local file with
  no re-download.
* `eolas_get_local()` gains a `geometry` argument, mirroring `eolas_get()`.
* New dependency: `tidyselect` (already an indirect `arrow` dependency).

# eolas 1.9.0

Version jumps 1.4.0 -> 1.9.0 to clear a band of PyPI versions (1.5.0-1.8.0)
burned by yanked May-2026 uploads of the sibling `eolas-data` package. Yanked
filenames are permanently reserved, so those numbers can never be published
again. Both clients move together to keep their versions aligned.


* **`eolas_get(geometry = FALSE)` omits the `geometry_wkt` column.** Two-thirds
  of eolas datasets (1017/1536) carry geometry, and on TA/RC boundary tables the
  WKT dwarfs the attributes you actually wanted. The column is now projected away
  at the API's storage layer, so it is never read from S3 or transferred -- this
  cuts I/O, not just payload. Responses carry `X-Eolas-Geometry-Omitted: true`.
* **Whole-dataset pulls of small spatial tables now work.** Geometry was one of
  the two triggers for the API's large-dataset guard, so
  `eolas_get("some_boundary_table")` was diverted to a bulk download. With
  `geometry = FALSE` the client keeps such calls on the live path, matching the
  server's relaxed guard. The row-count trigger is unchanged -- dropping a column
  does not reduce row count.
* **`geometry = FALSE` is honoured on the bulk-routed path too.** A spatial table
  over the 100k-row threshold stays blocked even with `geometry = FALSE`, so the
  call routes to the bulk cache -- which has no server-side projection. The flag
  was dropped at that hand-off, so the caller silently received the full
  geometry-bearing file and, with `as_sf = NULL`, an auto-converted `sf` object.
  Found in peer review.
* `geometry = FALSE` with `as_sf = TRUE` now errors: there would be no geometry
  to convert.

# eolas 1.3.22

* **Faster failure against an unreachable API host.** `eolas_get()` first tries
  the Arrow wire format, then falls back to JSON. A transport failure (timeout /
  connection / DNS) on the Arrow attempt was swallowed and retried as JSON, so an
  unreachable host paid the request timeout **twice** (~2x latency, ~240s at the
  default budget). Transport failures are now re-raised immediately after the
  first attempt; the JSON fallback is still used when a server simply does not
  speak Arrow.

# eolas 1.3.21

* **`EOLAS_BASE_URL` environment variable is now honoured.** The default API
  base was previously a hardcoded literal, so setting `EOLAS_BASE_URL` (e.g. to
  point at a dev/staging host) had no effect. It is now read at load, so
  `EOLAS_BASE_URL=... R` or an `.Renviron` entry selects the host. A per-call
  override is still the explicit `base_url=` argument.

# eolas 1.3.20

Hotfix release addressing issues found in the 2026-07-05 client-library audit.

* **Fix broken install on distro-R (httr2 floor).** The package uses
  `httr2::req_perform_connection()` (added in httr2 1.1.0) for all streaming
  downloads, but declared only `httr2 (>= 1.0.0)`. On systems with a pre-existing
  httr2 1.0.x the install "succeeded" and then every bulk / large / geospatial
  download crashed with `'req_perform_connection' is not an exported object`. The
  dependency floor is now `httr2 (>= 1.1.0)`.
* **Request timeouts everywhere.** Added `httr2::req_timeout()` to every request
  builder (data, bulk, changelog). A black-holed connection can no longer hang the
  caller indefinitely.
* **Cleaner errors on gateway failures.** A Cloudflare / origin 5xx that returns an
  HTML error page is now reported as a short message (with the `cf-ray` when present)
  instead of dumping the multi-kilobyte HTML body into the error.
* **`eolas_download_bulk()` rejects unknown arguments.** A misspelled argument (e.g.
  `dest_dir=` instead of `path=`) now errors instead of being silently ignored.
* **Corrected bulk-download docs.** The `freshness` help and the 402 error message
  no longer claim Free plans get a monthly bulk snapshot — bulk download is a
  Pro/Enterprise feature and Free keys receive HTTP 402 (query datasets with
  `eolas_get()` instead).
* **Honest install note.** The README no longer promises "no compiler needed" on
  Linux — `arrow`/`sf` may compile from source; documents the Posit Package
  Manager / r2u binary path.
