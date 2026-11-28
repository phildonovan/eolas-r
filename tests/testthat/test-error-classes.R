# Condition classes on auth and HTTP errors (review 2026-11-28, M-R3).
# All inherit `eolas_error`, so callers can catch the whole family at once.

resp_with <- function(status, headers = list(), body = list(detail = "some detail")) {
  httr2::response_json(status_code = status, headers = headers, body = body)
}

caught <- function(resp) tryCatch(eolas_check_status(resp), error = function(e) e)

test_that("401 aborts with eolas_auth_error", {
  e <- caught(resp_with(401L))
  expect_s3_class(e, "eolas_auth_error")
  expect_s3_class(e, "eolas_http_error")
  expect_s3_class(e, "eolas_error")
  expect_equal(e$status, 401L)
  expect_match(conditionMessage(e), "Authentication error")
})

test_that("403 aborts with eolas_auth_error and keeps the server detail", {
  e <- caught(resp_with(403L, body = list(detail = "Enterprise plan required")))
  expect_s3_class(e, "eolas_auth_error")
  expect_s3_class(e, "eolas_error")
  expect_match(conditionMessage(e), "Enterprise plan required")
})

test_that("404 aborts with eolas_not_found_error", {
  e <- caught(resp_with(404L, body = list(detail = "no such dataset")))
  expect_s3_class(e, "eolas_not_found_error")
  expect_s3_class(e, "eolas_http_error")
  expect_s3_class(e, "eolas_error")
  expect_equal(e$status, 404L)
  expect_match(conditionMessage(e), "no such dataset")
})

test_that("429 aborts with eolas_rate_limit_error and exposes retry_after", {
  e <- caught(resp_with(429L, headers = list("Retry-After" = "42")))
  expect_s3_class(e, "eolas_rate_limit_error")
  expect_s3_class(e, "eolas_error")
  expect_equal(e$status, 429L)
  expect_equal(e$retry_after, 42)
  expect_match(conditionMessage(e), "Retry after 42s")
})

test_that("429 without Retry-After has retry_after NA", {
  e <- caught(resp_with(429L))
  expect_s3_class(e, "eolas_rate_limit_error")
  expect_true(is.na(e$retry_after))
})

test_that("other statuses abort with eolas_http_error and the status", {
  for (status in c(400L, 500L, 502L)) {
    e <- caught(resp_with(status))
    expect_s3_class(e, "eolas_http_error")
    expect_s3_class(e, "eolas_error")
    expect_false(inherits(e, "eolas_auth_error"))
    expect_equal(e$status, status)
  }
})

test_that("plan errors keep eolas_plan_error and also inherit eolas_http_error", {
  e <- caught(resp_with(429L, headers = list("X-Eolas-Error-Code" = "trial_soft_cap")))
  expect_s3_class(e, "eolas_plan_error")
  expect_s3_class(e, "eolas_http_error")
  expect_s3_class(e, "eolas_error")
  expect_false(inherits(e, "eolas_rate_limit_error"))
})

test_that("a missing API key aborts with eolas_auth_error", {
  withr::local_envvar(EOLAS_API_KEY = "", HOME = withr::local_tempdir())
  local_mocked_bindings(.keyring_get = function() NULL)
  old <- .eolas_env$key
  .eolas_env$key <- NULL
  withr::defer(.eolas_env$key <- old)
  expect_error(eolas_get_key_internal(), class = "eolas_auth_error")
  expect_error(eolas_get_key_internal(), class = "eolas_error")
})

test_that("catching eolas_error handles auth, not found and rate limits from eolas_info()", {
  withr::local_envvar(EOLAS_API_KEY = "vs_test_key")
  for (status in c(401L, 404L, 429L)) {
    httr2::local_mocked_responses(function(req) {
      resp_with(status, headers = list("Retry-After" = "999"))
    })
    out <- tryCatch(eolas_info("nz_cpi", base_url = "http://x.test"),
      eolas_error = function(e) "caught"
    )
    expect_equal(out, "caught", info = paste("status", status))
  }
})
