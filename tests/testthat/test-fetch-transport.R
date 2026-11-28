# Polish (2026-07-08): a transport failure on the arrow attempt in
# .eolas_fetch_df is re-raised immediately, not swallowed-and-retried as JSON
# (which paid the req_timeout budget twice -> ~2x latency on an unreachable host).

test_that(".eolas_fetch_df re-raises a transport failure without a JSON retry", {
  skip_if_not_installed("arrow")
  # NULL = "arrow support unknown", so the arrow attempt actually runs.
  withr::defer(assign("arrow_supported", NULL, envir = .eolas_runtime))
  assign("arrow_supported", NULL, envir = .eolas_runtime)

  calls <- 0L
  transport_err <- structure(
    class = c("httr2_failure", "httr2_error", "rlang_error", "error", "condition"),
    list(message = "Timeout was reached", call = NULL)
  )
  local_mocked_bindings(
    eolas_http_get = function(...) {
      calls <<- calls + 1L
      stop(transport_err)
    }
  )

  expect_error(
    .eolas_fetch_df("worksafe_fatalities", list(limit = 1L), "http://10.255.255.1:1"),
    class = "httr2_failure"
  )
  # Exactly ONE call: the arrow attempt re-raised immediately, with no
  # fall-through JSON retry that would pay the timeout budget a second time.
  expect_identical(calls, 1L)
})

test_that(".eolas_fetch_df falls through to JSON only on an Arrow format problem", {
  skip_if_not_installed("arrow")
  withr::defer(assign("arrow_supported", NULL, envir = .eolas_runtime))
  assign("arrow_supported", NULL, envir = .eolas_runtime)

  urls <- list()
  local_mocked_bindings(
    eolas_http_get = function(path, ..., base_url) {
      args <- list(...)
      urls[[length(urls) + 1L]] <<- args$format %||% "json"
      if (!is.null(args$format)) {
        rlang::abort("Unsupported format", class = c("eolas_http_error", "eolas_error"), status = 415L)
      }
      httr2::response_json(body = list(data = list(list(a = 1))))
    }
  )
  out <- .eolas_fetch_df("worksafe_fatalities", list(limit = 1L), "http://x.test")
  expect_equal(unlist(urls), c("arrow", "json"))
  expect_equal(nrow(out$df), 1L)
})

# One failure must cost ONE request: 401 / 403 / 404 / 429 / 5xx and plan errors
# are not format problems, so they must not be re-sent as JSON.
test_that(".eolas_fetch_df does not re-send as JSON on 401, 403, 404, 429 or 500", {
  skip_if_not_installed("arrow")
  withr::defer(assign("arrow_supported", NULL, envir = .eolas_runtime))
  for (status in c(401L, 403L, 404L, 429L, 500L)) {
    assign("arrow_supported", NULL, envir = .eolas_runtime)
    calls <- 0L
    local_mocked_bindings(
      eolas_http_get = function(...) {
        calls <<- calls + 1L
        rlang::abort("nope", class = c("eolas_http_error", "eolas_error"), status = status)
      }
    )
    expect_error(
      .eolas_fetch_df("nz_cpi", list(limit = 1L), "http://x.test"),
      class = "eolas_http_error"
    )
    expect_identical(calls, 1L, info = paste("status", status))
  }
})

test_that(".eolas_fetch_df does not re-send a plan error or a plain error as JSON", {
  skip_if_not_installed("arrow")
  withr::defer(assign("arrow_supported", NULL, envir = .eolas_runtime))
  errs <- list(
    rlang::error_cnd(c("eolas_plan_error", "eolas_http_error", "eolas_error"),
      message = "plan", status = 429L
    ),
    simpleError("boom")
  )
  for (e in errs) {
    assign("arrow_supported", NULL, envir = .eolas_runtime)
    calls <- 0L
    local_mocked_bindings(
      eolas_http_get = function(...) {
        calls <<- calls + 1L
        stop(e)
      }
    )
    expect_error(.eolas_fetch_df("nz_cpi", list(limit = 1L), "http://x.test"))
    expect_identical(calls, 1L)
  }
})
