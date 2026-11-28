# Bounded retries for 429 / 5xx with backoff, honouring Retry-After (review 2026-11-28).
# No real sleeping: Retry-After is 0 or backoff is set to 0.

# httr2's own mocking (local_mocked_responses) bypasses its retry loop, so these tests
# mock one level lower: httr2's single-attempt `req_perform1` and its `sys_sleep`.
# The retry loop, our is_transient/after/backoff callbacks and the real
# eolas_http_get() all run for real; nothing touches the network or really sleeps.
skip_if_no_httr2_internals <- function() {
  ns <- asNamespace("httr2")
  skip_if(!exists("req_perform1", ns, inherits = FALSE) || !exists("sys_sleep", ns, inherits = FALSE),
    "httr2 internals changed"
  )
}

# Serve `responses` in order (the last repeats); record calls and waits.
serve <- function(responses, env = parent.frame()) {
  skip_if_no_httr2_internals()
  withr::local_envvar(EOLAS_API_KEY = "vs_test_key", .local_envir = env)
  withr::local_options(eolas.retry_backoff = 1, eolas.retry_max_tries = 3L, .local_envir = env)
  state <- new.env()
  state$n <- 0L
  state$waits <- numeric()
  testthat::local_mocked_bindings(
    req_perform1 = function(req, ...) {
      state$n <- state$n + 1L
      responses[[min(state$n, length(responses))]]
    },
    sys_sleep = function(seconds, ...) {
      if (seconds > 0) state$waits <- c(state$waits, seconds)
      invisible()
    },
    .package = "httr2",
    .env = env
  )
  state
}

ok <- function() httr2::response_json(body = list(name = "nz_cpi", title = "NZ CPI"))
fail <- function(status, headers = list()) {
  httr2::response_json(status_code = status, headers = headers, body = list(detail = "x"))
}

test_that("a 503 is retried with exponential backoff and then succeeds", {
  s <- serve(list(fail(503L), fail(502L), ok()))
  resp <- eolas_http_get("/v1/datasets/nz_cpi", base_url = "http://x.test")
  expect_equal(httr2::resp_status(resp), 200L)
  expect_equal(s$n, 3L)
  expect_equal(s$waits, c(1, 2))
})

test_that("a 429 waits for the server's Retry-After, then succeeds", {
  s <- serve(list(fail(429L, list("Retry-After" = "7")), ok()))
  resp <- eolas_http_get("/v1/datasets/nz_cpi", base_url = "http://x.test")
  expect_equal(httr2::resp_status(resp), 200L)
  expect_equal(s$n, 2L)
  expect_equal(s$waits, 7)
})

test_that("retries are bounded at 3 attempts and then the typed error surfaces", {
  s <- serve(list(fail(500L)))
  expect_error(
    eolas_http_get("/v1/datasets/nz_cpi", base_url = "http://x.test"),
    class = "eolas_http_error"
  )
  expect_equal(s$n, 3L)
  expect_equal(s$waits, c(1, 2))
})

test_that("the retry budget can be reduced to one attempt", {
  s <- serve(list(fail(503L)))
  withr::local_options(eolas.retry_max_tries = 1L)
  expect_error(eolas_http_get("/v1/datasets/nz_cpi", base_url = "http://x.test"))
  expect_equal(s$n, 1L)
})

test_that("a Retry-After longer than 30s is not waited for: one request, typed error", {
  s <- serve(list(fail(429L, list("Retry-After" = "120"))))
  e <- tryCatch(eolas_http_get("/v1/datasets/nz_cpi", base_url = "http://x.test"),
    error = function(e) e
  )
  expect_s3_class(e, "eolas_rate_limit_error")
  expect_equal(e$retry_after, 120)
  expect_equal(s$n, 1L)
})

test_that("a trial_soft_cap 429 (plan error) is never retried", {
  s <- serve(list(fail(429L, list("X-Eolas-Error-Code" = "trial_soft_cap", "Retry-After" = "0"))))
  expect_error(
    eolas_http_get("/v1/datasets/nz_cpi", base_url = "http://x.test"),
    class = "eolas_plan_error"
  )
  expect_equal(s$n, 1L)
})

test_that("401, 403 and 404 are never retried", {
  for (status in c(401L, 403L, 404L)) {
    s <- serve(list(fail(status)))
    expect_error(eolas_http_get("/v1/datasets/nz_cpi", base_url = "http://x.test"),
      class = "eolas_http_error"
    )
    expect_equal(s$n, 1L, info = paste("status", status))
  }
})

test_that("a 200 is a single request", {
  s <- serve(list(ok()))
  eolas_http_get("/v1/datasets/nz_cpi", base_url = "http://x.test")
  expect_equal(s$n, 1L)
})

test_that("the retry classifier and backoff are as documented", {
  expect_true(.eolas_is_transient(fail(429L)))
  expect_true(.eolas_is_transient(fail(500L)))
  expect_true(.eolas_is_transient(fail(522L)))
  expect_true(.eolas_is_transient(fail(503L, list("Retry-After" = "30"))))
  expect_false(.eolas_is_transient(fail(503L, list("Retry-After" = "31"))))
  expect_false(.eolas_is_transient(fail(400L)))
  expect_false(.eolas_is_transient(fail(404L)))
  expect_false(.eolas_is_transient(httr2::response_json(status_code = 200L, body = list())))
  expect_equal(.eolas_retry_after(fail(429L, list("Retry-After" = "7"))), 7)
  expect_true(is.na(.eolas_retry_after(fail(503L))))
  withr::local_options(eolas.retry_backoff = 1)
  expect_equal(vapply(1:5, .eolas_retry_backoff, numeric(1)), c(1, 2, 4, 8, 8))
})

test_that("the changelog feed also gets retries", {
  s <- serve(list(fail(502L), httr2::response(status_code = 200L, body = charToRaw("x"))))
  resp <- .eolas_changes_get("nz_addresses", 0, 10, base_url = "http://x.test")
  expect_equal(httr2::resp_status(resp), 200L)
  expect_equal(s$n, 2L)
})
