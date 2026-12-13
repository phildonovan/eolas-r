# A raw Latin-1 copyright byte (0xA9) in X-Eolas-Attribution makes
# curl::parse_headers() / strsplit() drop the whole header block. httr2 then
# reports content type NA and resp_body_json() aborts with
# Unexpected content type "NA". RBNZ tables hit this.

latin1_header_bytes <- function() {
  c(
    charToRaw("HTTP/1.1 200 OK\r\n"),
    charToRaw("Content-Type: application/json\r\n"),
    charToRaw("X-Eolas-Attribution: Source: Reserve Bank of New Zealand. "),
    as.raw(0xa9),
    charToRaw(" RBNZ\r\n\r\n")
  )
}

json_body <- function() {
  charToRaw('{"data":[{"date":"2024-01-02","value":1.25}]}')
}

reset_arrow_for_header_test <- function() {
  ns <- getNamespace("eolas")
  rm(list = ls(ns$.eolas_runtime), envir = ns$.eolas_runtime)
}

test_that("a Latin-1 byte in a header does not stop eolas_get", {
  reset_arrow_for_header_test()
  set_test_key()
  raw_headers <- latin1_header_bytes()
  body <- json_body()

  # What httr2 returns today: the copyright byte discards every header.
  broken <- suppressWarnings(
    httr2::response(status_code = 200L, headers = raw_headers, body = body)
  )
  expect_true(is.na(httr2::resp_content_type(broken)))
  expect_null(httr2::resp_header(broken, "X-Eolas-Attribution"))

  # The body is still the rows. Missing content type must not abort.
  with_mocked_bindings(
    {
      df <- eolas_get(
        "rbnz_b2_wholesale_rates_daily",
        limit = 5L, meta = FALSE, as_sf = FALSE
      )
      expect_s3_class(df, "eolas_dataset")
      expect_equal(nrow(df), 1L)
      expect_equal(df$value, 1.25)
    },
    eolas_http_perform = function(req) broken,
    .package = "eolas"
  )

  # The same bytes, decoded as Latin-1, keep content type and the copyright.
  # Assign into the env. `ns$.eolas_runtime$x <-` reassigns the locked binding.
  rt <- getNamespace("eolas")$.eolas_runtime
  rt$header_raw <- raw_headers
  fixed <- eolas:::.eolas_restore_response_headers(broken)
  expect_equal(httr2::resp_content_type(fixed), "application/json")
  attribution <- httr2::resp_header(fixed, "X-Eolas-Attribution")
  expect_true(validUTF8(attribution))
  expect_match(attribution, "\u00a9", fixed = TRUE)

  reset_arrow_for_header_test()
  with_mocked_bindings(
    {
      df <- eolas_get(
        "rbnz_b2_wholesale_rates_daily",
        limit = 5L, meta = FALSE, as_sf = FALSE
      )
      expect_equal(df$value, 1.25)
      expect_match(eolas_meta(df)$attribution_text, "\u00a9", fixed = TRUE)
    },
    eolas_http_perform = function(req) fixed,
    .package = "eolas"
  )

  # Restoring headers does not change how httr2 itself parses the bytes.
  broken_again <- suppressWarnings(
    httr2::response(status_code = 200L, headers = raw_headers, body = body)
  )
  expect_true(is.na(httr2::resp_content_type(broken_again)))
})

test_that("an attribution header that is already Latin-1 decodes to UTF-8", {
  raw_val <- rawToChar(c(
    charToRaw("Source: RBNZ. "),
    as.raw(0xa9),
    charToRaw(" RBNZ")
  ))
  expect_false(validUTF8(raw_val))
  decoded <- eolas:::.eolas_bytes_to_utf8(raw_val)
  expect_true(validUTF8(decoded))
  expect_match(decoded, "\u00a9", fixed = TRUE)

  resp <- httr2::response(
    status_code = 200L,
    headers = list(
      "content-type" = "application/json",
      "X-Eolas-Attribution" = raw_val
    ),
    body = json_body()
  )
  prov <- eolas:::.eolas_provenance_from_headers(resp)
  expect_match(prov$attribution_text, "\u00a9", fixed = TRUE)
  expect_true(validUTF8(prov$attribution_text))
})
