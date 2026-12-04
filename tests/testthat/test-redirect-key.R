# EO-23 (1.15.1): the API key never follows a redirect off the API origin.
#
# libcurl (under httr2) only drops `Authorization` and `Cookie` on a cross-host
# redirect, so a custom `X-API-Key` header would follow a redirect anywhere.
# Every eolas request is built by .eolas_request() and redirects are followed by
# .eolas_follow_redirects(), which drops the key when a hop leaves the origin.

KEY <- "vs_test_secret_key_do_not_leak_123"

# A fake perform() that records the request each hop sees and replays `resps`.
recording_perform <- function(resps) {
  env <- new.env(parent = emptyenv())
  env$reqs <- list()
  env$i <- 0L
  env$perform <- function(req) {
    env$i <- env$i + 1L
    env$reqs[[env$i]] <- req
    resps[[env$i]]
  }
  env
}

redirect_to <- function(location, status = 302L) {
  httr2::response(status_code = status, headers = list(Location = location))
}

# The key header as it would be sent. httr2 >= 1.2 stores redacted headers as
# weak references and exposes req_get_headers(); older httr2 stores them plain.
sent_key <- function(req) {
  if ("req_get_headers" %in% getNamespaceExports("httr2")) {
    return(httr2::req_get_headers(req, redacted = "reveal")[["X-API-Key"]])
  }
  v <- req$headers[["X-API-Key"]]
  if (rlang::is_weakref(v)) rlang::wref_key(v) else v
}

# ---- the decision function --------------------------------------------------

test_that(".eolas_should_strip_key keeps the key only on the API origin", {
  strip <- eolas:::.eolas_should_strip_key
  api <- "https://api.eolas.nz/v1/bulk/linz/nz_parcels"
  expect_false(strip(api, "https://api.eolas.nz/v1/bulk/linz/nz_parcels?freshness=monthly&format=parquet"))
  expect_false(strip(api, "https://API.EOLAS.NZ/v1/x"))
  expect_false(strip("http://api.eolas.nz/v1/x", "https://api.eolas.nz/v1/x"))
  expect_true(strip(api, "https://evil.example.com/x"))
  expect_true(strip(api, "https://eolas-bulk.s3.amazonaws.com/x"))
  expect_true(strip(api, "https://api.eolas.fyi/v1/x"))
  expect_true(strip(api, "http://api.eolas.nz/v1/x")) # https -> http downgrade
  expect_true(strip(api, "https://api.eolas.nz:8443/v1/x")) # port change
  expect_true(strip("http://api.eolas.nz:8080/v1/x", "https://api.eolas.nz/v1/x"))
})

test_that(".eolas_resolve_location handles absolute, rooted and relative Locations", {
  res <- eolas:::.eolas_resolve_location
  base <- "https://api.eolas.nz/v1/bulk/linz/nz_parcels?format=parquet"
  expect_equal(res("https://x.example/a", base), "https://x.example/a")
  expect_equal(res("//x.example/a", base), "https://x.example/a")
  expect_equal(res("/v1/bulk/linz/nz_parcels?freshness=monthly", base),
               "https://api.eolas.nz/v1/bulk/linz/nz_parcels?freshness=monthly")
  expect_equal(res("?freshness=monthly", base),
               "https://api.eolas.nz/v1/bulk/linz/nz_parcels?freshness=monthly")
  expect_equal(res("other", base), "https://api.eolas.nz/v1/bulk/linz/other")
})

# ---- the follower, with a fake transport ------------------------------------

test_that("cross-host redirect drops the key", {
  rec <- recording_perform(list(
    redirect_to("https://cdn.example.net/f.parquet"),
    httr2::response(status_code = 200L)
  ))
  req <- eolas:::.eolas_request("https://api.eolas.nz/v1/bulk/linz/nz_parcels", KEY)
  resp <- eolas:::.eolas_follow_redirects(req, rec$perform)
  expect_equal(httr2::resp_status(resp), 200L)
  expect_equal(sent_key(rec$reqs[[1]]), KEY)
  expect_null(sent_key(rec$reqs[[2]]))
  expect_equal(rec$reqs[[2]]$url, "https://cdn.example.net/f.parquet")
})

test_that("same-host https redirect keeps the key (canonical bulk redirect)", {
  rec <- recording_perform(list(
    redirect_to("/v1/bulk/linz/nz_parcels?freshness=monthly&format=parquet"),
    httr2::response(status_code = 200L)
  ))
  req <- eolas:::.eolas_request("https://api.eolas.nz/v1/bulk/linz/nz_parcels", KEY)
  eolas:::.eolas_follow_redirects(req, rec$perform)
  expect_equal(sent_key(rec$reqs[[1]]), KEY)
  expect_equal(sent_key(rec$reqs[[2]]), KEY)
  expect_equal(rec$reqs[[2]]$url,
               "https://api.eolas.nz/v1/bulk/linz/nz_parcels?freshness=monthly&format=parquet")
})

test_that("https-to-http downgrade on the same host drops the key", {
  rec <- recording_perform(list(
    redirect_to("http://api.eolas.nz/v1/me", 301L),
    httr2::response(status_code = 200L)
  ))
  req <- eolas:::.eolas_request("https://api.eolas.nz/v1/me", KEY)
  eolas:::.eolas_follow_redirects(req, rec$perform)
  expect_equal(sent_key(rec$reqs[[1]]), KEY)
  expect_null(sent_key(rec$reqs[[2]]))
})

test_that("once dropped, the key stays off when the chain returns to the API host", {
  rec <- recording_perform(list(
    redirect_to("https://other.example.com/bounce"),
    redirect_to("https://api.eolas.nz/v1/me"),
    httr2::response(status_code = 200L)
  ))
  req <- eolas:::.eolas_request("https://api.eolas.nz/v1/me", KEY)
  eolas:::.eolas_follow_redirects(req, rec$perform)
  expect_equal(sent_key(rec$reqs[[1]]), KEY)
  expect_null(sent_key(rec$reqs[[2]]))
  expect_null(sent_key(rec$reqs[[3]]))
})

test_that("HEAD stays HEAD across a redirect, and redirect loops are capped", {
  rec <- recording_perform(list(redirect_to("/v1/x", 303L), httr2::response(status_code = 200L)))
  req <- eolas:::.eolas_request("https://api.eolas.nz/v1/y", KEY) |> httr2::req_method("HEAD")
  eolas:::.eolas_follow_redirects(req, rec$perform)
  expect_equal(rec$reqs[[2]]$method, "HEAD")

  loop <- function(req) redirect_to("https://api.eolas.nz/v1/loop")
  expect_error(
    eolas:::.eolas_follow_redirects(eolas:::.eolas_request("https://api.eolas.nz/v1/loop", KEY), loop),
    class = "eolas_error"
  )
})

test_that("the builder turns libcurl redirect following off", {
  req <- eolas:::.eolas_request("https://api.eolas.nz/v1/me", KEY)
  expect_identical(req$options$followlocation, 0L)
})

# ---- key never logged ---------------------------------------------------------

test_that("the key is redacted when a request is printed or dry-run", {
  req <- eolas:::.eolas_request("https://api.eolas.nz/v1/me", KEY)
  printed <- paste(utils::capture.output(print(req)), collapse = "\n")
  expect_false(grepl(KEY, printed, fixed = TRUE))
  # httr2::req_dry_run() needs httpuv, which is not a dependency of this package
  # and is not installed in CI. The print() check above still runs everywhere.
  skip_if_not_installed("httpuv")
  dry <- paste(utils::capture.output(httr2::req_dry_run(req, quiet = FALSE)), collapse = "\n")
  expect_false(grepl(KEY, dry, fixed = TRUE))
})

# ---- end to end over real HTTP with libcurl -----------------------------------
# 127.0.0.1 and localhost are different hostnames to libcurl, so a redirect
# between them is a genuine cross-host redirect.

test_that("over real HTTP: cross-host redirect drops the key, same-host keeps it", {
  skip_if_not_installed("webfakes")
  echo_key <- function(req, res) {
    h <- req$headers
    names(h) <- tolower(names(h))
    res$send(if (is.null(h[["x-api-key"]])) "<none>" else h[["x-api-key"]])
  }
  other <- webfakes::new_app()
  other$get("/land", echo_key)
  other_proc <- webfakes::local_app_process(other)

  api <- webfakes::new_app()
  api$locals$cross <- sub("127.0.0.1", "localhost", other_proc$url("/land"), fixed = TRUE)
  api$get("/land", echo_key)
  api$get("/same", function(req, res) res$redirect("/land", 302L))
  api$get("/cross", function(req, res) res$redirect(req$app$locals$cross, 302L))
  api_proc <- webfakes::local_app_process(api)

  same <- eolas:::eolas_http_perform(eolas:::.eolas_request(api_proc$url("/same"), KEY))
  expect_equal(httr2::resp_body_string(same), KEY)

  cross <- eolas:::eolas_http_perform(eolas:::.eolas_request(api_proc$url("/cross"), KEY))
  expect_equal(httr2::resp_body_string(cross), "<none>")
  expect_match(httr2::resp_url(cross), "^http://localhost:")

  # Streaming path (bulk downloads) follows the same rule.
  conn <- eolas:::.eolas_perform_connection(eolas:::.eolas_request(api_proc$url("/cross"), KEY))
  on.exit(close(conn), add = TRUE)
  expect_equal(rawToChar(httr2::resp_body_raw(conn)), "<none>")
})

test_that("over real HTTP: eolas_http_get drops the key on a cross-host redirect", {
  skip_if_not_installed("webfakes")
  set_test_key()
  test_key <- get("key", envir = asNamespace("eolas")$.eolas_env)
  other <- webfakes::new_app()
  other$get("/v1/datasets", function(req, res) {
    h <- req$headers
    names(h) <- tolower(names(h))
    res$send_json(list(key = if (is.null(h[["x-api-key"]])) "<none>" else h[["x-api-key"]]), auto_unbox = TRUE)
  })
  other_proc <- webfakes::local_app_process(other)
  api <- webfakes::new_app()
  api$locals$cross <- sub("127.0.0.1", "localhost", other_proc$url("/v1/datasets"), fixed = TRUE)
  api$get("/v1/datasets", function(req, res) res$redirect(req$app$locals$cross, 307L))
  api_proc <- webfakes::local_app_process(api)

  resp <- eolas:::eolas_http_get("/v1/datasets", base_url = sub("/$", "", api_proc$url("")))
  body <- httr2::resp_body_json(resp)
  expect_equal(body$key, "<none>")
  expect_false(grepl(test_key, httr2::resp_body_string(resp), fixed = TRUE))
})
