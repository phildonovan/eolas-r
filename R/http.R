# Default API base. Read from the EOLAS_BASE_URL env var so a dev/staging host
# can be selected with `EOLAS_BASE_URL=... R` or an .Renviron entry (previously
# this was a hardcoded literal, so the env var was silently inert). Read at load;
# a per-call override is still the explicit `base_url=` argument.
.eolas_default_base_url <- function() {
  Sys.getenv("EOLAS_BASE_URL", unset = "https://api.eolas.nz")
}
EOLAS_BASE_URL <- .eolas_default_base_url()

# Per-session runtime memo (R has no client object):
#   $arrow_supported  NULL = unknown (try it), TRUE = server speaks Arrow,
#                      FALSE = server ignored format=arrow (old; skip retry)
#   $arrow_nagged      TRUE once we've told a no-arrow user about the speedup
.eolas_runtime <- new.env(parent = emptyenv())

.eolas_user_agent <- function() {
  ver <- tryCatch(as.character(utils::packageVersion("eolas")),
    error = function(e) "1.0.0"
  )
  # Explicit UA: good API-client hygiene + insulation against the Cloudflare
  # edge tightening bot rules (raw default UAs can be 403'd; custom always OK).
  paste0("eolas-r/", ver, " (r; +https://eolas.nz)")
}

# ---- Retries ---------------------------------------------------------------
# Every request goes through eolas_http_perform(), which adds a bounded retry
# for rate limits and server errors. All eolas requests are idempotent GET/HEAD.
#
#   * Retried: HTTP 429 and any 5xx (Cloudflare 52x included).
#   * NOT retried: a 429 that carries an X-Eolas-Error-Code plan header
#     (`trial_soft_cap` means the allowance is used up, waiting will not help),
#     and any 429/503 whose Retry-After is longer than `.EOLAS_RETRY_MAX_WAIT`
#     seconds -- that is surfaced straight away with its "Retry after Ns" message.
#   * Waits: the server's Retry-After when it sends one, otherwise exponential
#     backoff of 1s, 2s (capped at 8s). At most 3 attempts in total.
#   * Transport failures (timeout, DNS, connection) are not retried here.
#
# Tunables, mainly for tests: options(eolas.retry_max_tries = 3,
# eolas.retry_backoff = 1). Set eolas.retry_max_tries = 1 to turn retries off.
.EOLAS_RETRY_MAX_WAIT <- 30

.eolas_retry_after_secs <- function(resp) {
  ra <- tryCatch(httr2::resp_retry_after(resp), error = function(e) NA_real_)
  if (length(ra) != 1L || is.na(ra)) NA_real_ else as.numeric(ra)
}

.eolas_is_transient <- function(resp) {
  status <- httr2::resp_status(resp)
  if (status != 429L && status < 500L) {
    return(FALSE)
  }
  code <- tryCatch(httr2::resp_header(resp, "X-Eolas-Error-Code"), error = function(e) NULL)
  if (!is.null(code) && code %in% .EOLAS_PLAN_ERROR_CODES) {
    return(FALSE)
  }
  wait <- .eolas_retry_after_secs(resp)
  is.na(wait) || wait <= .EOLAS_RETRY_MAX_WAIT
}

.eolas_retry_after <- function(resp) {
  .eolas_retry_after_secs(resp) # NA -> httr2 falls back to the backoff below
}

.eolas_retry_backoff <- function(i) {
  min(8, as.numeric(getOption("eolas.retry_backoff", 1)) * 2^(i - 1))
}

.eolas_with_retry <- function(req) {
  httr2::req_retry(
    req,
    max_tries = as.integer(getOption("eolas.retry_max_tries", 3L)),
    is_transient = .eolas_is_transient,
    after = .eolas_retry_after,
    backoff = .eolas_retry_backoff
  )
}

# ---- Requests and redirects (EO-23, 1.15.1) ---------------------------------
# Every eolas request is built by .eolas_request() and performed by
# eolas_http_perform() (buffered, with retry) or .eolas_perform_connection()
# (streaming). libcurl, which httr2 uses, only drops `Authorization` and
# `Cookie` on a cross-host redirect; a custom header such as `X-API-Key` is
# sent to whatever host the redirect names. So .eolas_request() turns curl's
# own redirect following off and .eolas_follow_redirects() follows them here,
# dropping the key on any hop that leaves the API origin:
#
#   * kept:     same host, same scheme and port; or http -> https on the
#               default ports (80 -> 443) on the same host
#   * dropped:  a different host, an https -> http downgrade, a port change,
#               or any other scheme. Once dropped it stays off for the rest
#               of the chain.
#
# The key header is also marked redacted so httr2 never prints it.

.EOLAS_REDIRECT_STATUSES <- c(301L, 302L, 303L, 307L, 308L)
.EOLAS_MAX_REDIRECTS <- 10L

# The one request builder. `key` is sent as X-API-Key on the first hop.
.eolas_request <- function(url, key, timeout = NULL) {
  req <- httr2::request(url)
  req <- httr2::req_headers(req, "X-API-Key" = key, .redact = "X-API-Key")
  req <- httr2::req_user_agent(req, .eolas_user_agent())
  # Redirects are followed by .eolas_follow_redirects(), never by libcurl.
  # verbose + debugfunction records raw header lines (CURLINFO_HEADER_IN = 1)
  # so a Latin-1 byte can be decoded after httr2's parser drops the block.
  # libcurl invokes the callback instead of writing the verbose log. The
  # callback looks the buffer up in the package namespace: curl does not
  # keep a closure's environment, so a local `cap` would stay empty.
  req <- httr2::req_options(
    req,
    followlocation = 0L,
    verbose = TRUE,
    debugfunction = .eolas_debug_header
  )
  if (!is.null(timeout)) req <- httr2::req_timeout(req, timeout)
  httr2::req_error(req, is_error = \(r) FALSE)
}

.eolas_default_port <- function(scheme) {
  switch(tolower(scheme %||% ""), http = 80L, https = 443L, NA_integer_)
}

# TRUE when a redirect from `old_url` to `new_url` must not carry the key.
.eolas_should_strip_key <- function(old_url, new_url) {
  old <- tryCatch(httr2::url_parse(old_url), error = function(e) NULL)
  new <- tryCatch(httr2::url_parse(new_url), error = function(e) NULL)
  if (is.null(old) || is.null(new)) {
    return(TRUE) # unparseable: fail closed
  }
  old_host <- tolower(old$hostname %||% "")
  new_host <- tolower(new$hostname %||% "")
  if (!nzchar(old_host) || old_host != new_host) {
    return(TRUE)
  }
  old_scheme <- tolower(old$scheme %||% "")
  new_scheme <- tolower(new$scheme %||% "")
  old_port <- suppressWarnings(as.integer(old$port %||% .eolas_default_port(old_scheme)))
  new_port <- suppressWarnings(as.integer(new$port %||% .eolas_default_port(new_scheme)))
  if (is.na(old_port) || is.na(new_port)) {
    return(TRUE)
  }
  if (old_scheme == new_scheme) {
    return(old_port != new_port)
  }
  if (old_scheme == "http" && new_scheme == "https") {
    return(!(old_port == 80L && new_port == 443L))
  }
  TRUE # https -> http, or any other scheme change
}

# Resolve a Location header against the URL that returned it.
.eolas_resolve_location <- function(location, base_url) {
  if (grepl("^[A-Za-z][A-Za-z0-9+.-]*://", location)) {
    return(location)
  }
  b <- httr2::url_parse(base_url)
  if (startsWith(location, "//")) {
    return(paste0(b$scheme, ":", location))
  }
  origin <- paste0(b$scheme, "://", b$hostname, if (!is.null(b$port)) paste0(":", b$port) else "")
  path <- b$path %||% "/"
  if (!nzchar(path)) path <- "/"
  if (startsWith(location, "/")) {
    return(paste0(origin, location))
  }
  if (startsWith(location, "?")) {
    return(paste0(origin, path, location))
  }
  paste0(origin, sub("[^/]*$", "", path), location)
}

# Perform `req` with `perform`, following up to .EOLAS_MAX_REDIRECTS redirects
# and dropping the key per .eolas_should_strip_key(). `close_resp` releases an
# intermediate streaming response before the next hop.
.eolas_follow_redirects <- function(req, perform, close_resp = function(resp) invisible(NULL)) {
  hops <- 0L
  repeat {
    resp <- perform(req)
    status <- httr2::resp_status(resp)
    if (!(status %in% .EOLAS_REDIRECT_STATUSES)) {
      return(resp)
    }
    location <- tryCatch(httr2::resp_header(resp, "Location"), error = function(e) NULL)
    if (is.null(location) || !nzchar(location)) {
      return(resp)
    }
    if (hops >= .EOLAS_MAX_REDIRECTS) {
      close_resp(resp)
      cli::cli_abort(paste0("Too many redirects (more than ", .EOLAS_MAX_REDIRECTS, ")."),
        class = c("eolas_http_error", "eolas_error"), call = NULL
      )
    }
    old_url <- req$url
    new_url <- .eolas_resolve_location(location, old_url)
    close_resp(resp)
    req <- httr2::req_url(req, new_url)
    if (.eolas_should_strip_key(old_url, new_url)) {
      req <- httr2::req_headers(req, "X-API-Key" = NULL)
    }
    if (status == 303L && !identical(toupper(req$method %||% "GET"), "HEAD")) {
      req <- httr2::req_method(req, "GET")
    }
    hops <- hops + 1L
  }
}

# curl::parse_headers() does rawToChar() then strsplit(). A response header
# that is not valid UTF-8 -- RBNZ's X-Eolas-Attribution carried a raw Latin-1
# copyright byte (0xA9), which Starlette sends because it encodes headers as
# Latin-1 -- makes strsplit discard the whole block. httr2 then reports
# content type NA, and resp_body_json() aborts with Unexpected content type
# "NA" even though the body is fine. HTTP obs-text is ISO-8859-1. The request
# records the raw header lines; when the parsed content type is missing we
# decode those bytes as Latin-1 and put the headers back. ASCII is unchanged.
.eolas_bytes_to_utf8 <- function(x) {
  if (is.raw(x)) {
    if (!length(x)) return("")
    x <- rawToChar(x)
  }
  if (!is.character(x) || length(x) != 1L || is.na(x)) return("")
  if (isTRUE(validUTF8(x))) return(x)
  y <- x
  Encoding(y) <- "latin1"
  y <- enc2utf8(y)
  if (length(y) != 1L || is.na(y) || !isTRUE(validUTF8(y))) {
    y <- iconv(x, from = "latin1", to = "UTF-8", sub = "")
  }
  if (length(y) != 1L || is.na(y)) "" else y
}

# CURLINFO_HEADER_IN. Package-level buffer: see .eolas_request().
.eolas_debug_header <- function(type, msg) {
  if (is.raw(msg) && identical(as.integer(type), 1L)) {
    rt <- get(".eolas_runtime", envir = asNamespace("eolas"), inherits = FALSE)
    prev <- rt$header_raw
    rt$header_raw <- if (is.null(prev)) msg else c(prev, msg)
  }
  TRUE
}

# Last header block in `raw` (redirects and retries append; the final response
# is the last blank-line-separated block). Returns an httr2_headers list, or
# NULL when there is nothing to restore.
.eolas_headers_from_raw <- function(raw) {
  if (!is.raw(raw) || !length(raw)) return(NULL)
  txt <- .eolas_bytes_to_utf8(raw)
  if (!nzchar(txt)) return(NULL)
  blocks <- strsplit(txt, "\r\n\r\n|\n\n|\r\r", perl = FALSE)[[1]]
  blocks <- blocks[nzchar(blocks)]
  if (!length(blocks)) return(NULL)
  lines <- strsplit(blocks[[length(blocks)]], "\r\n|\n|\r", perl = FALSE)[[1]]
  lines <- lines[grepl(":", lines, fixed = TRUE)]
  if (!length(lines)) return(NULL)
  pos <- regexpr(":", lines, fixed = TRUE)
  nm <- trimws(substr(lines, 1L, pos - 1L))
  val <- trimws(substr(lines, pos + 1L, nchar(lines)))
  httr2::response(headers = as.list(stats::setNames(val, nm)))$headers
}

.eolas_restore_response_headers <- function(resp) {
  if (is.null(resp) || !inherits(resp, "httr2_response")) return(resp)
  raw <- .eolas_runtime$header_raw
  .eolas_runtime$header_raw <- NULL
  if (nzchar(.eolas_content_type(resp))) return(resp)
  if (!is.raw(raw) || !length(raw)) return(resp)
  headers <- .eolas_headers_from_raw(raw)
  if (is.null(headers) || !length(headers)) return(resp)
  resp$headers <- headers
  resp
}

# Content-Type is NA (or the string "NA") when header parsing discarded the
# block. Treat that as "unknown" so callers can sniff the body or use the
# format they asked for, instead of trusting the missing type.
.eolas_content_type <- function(resp) {
  ct <- tryCatch(httr2::resp_content_type(resp), error = function(e) NA_character_)
  if (length(ct) != 1L || is.na(ct) || !nzchar(ct) || identical(ct, "NA")) {
    ""
  } else {
    ct
  }
}

# Prefer a real Content-Type. When it is missing, sniff the body, then the
# format the caller requested.
.eolas_sniff_body_format <- function(resp, requested = NULL) {
  ct <- tolower(.eolas_content_type(resp))
  if (nzchar(ct)) {
    if (grepl("arrow", ct, fixed = TRUE)) return("arrow")
    if (grepl("json", ct, fixed = TRUE)) return("json")
    if (grepl("parquet", ct, fixed = TRUE)) return("parquet")
    if (grepl("csv", ct, fixed = TRUE)) return("csv")
  }
  body <- tryCatch(httr2::resp_body_raw(resp), error = function(e) raw())
  if (length(body) >= 4L && identical(body[1:4], charToRaw("PAR1"))) return("parquet")
  # Arrow IPC stream: continuation marker, then the schema message.
  if (length(body) >= 4L && identical(as.integer(body[1:4]), c(255L, 255L, 255L, 255L))) {
    return("arrow")
  }
  if (length(body)) {
    ws <- as.raw(c(0x20, 0x09, 0x0a, 0x0d))
    keep <- !(body %in% ws)
    if (any(keep) && body[keep][1L] %in% charToRaw("{[")) return("json")
  }
  if (is.character(requested) && length(requested) == 1L && !is.na(requested) && nzchar(requested)) {
    requested
  } else {
    ""
  }
}

# Skip httr2's content-type check when the type is missing. A present type is
# still checked, so an HTML error page does not get parsed as JSON.
.eolas_resp_json <- function(resp, simplifyVector = FALSE) {
  httr2::resp_body_json(
    resp,
    check_type = nzchar(.eolas_content_type(resp)),
    simplifyVector = simplifyVector
  )
}

# httr2's header parser warns ("unable to translate" / "input string is
# invalid") on the same Latin-1 byte we then decode ourselves.
.eolas_muffle_header_warnings <- function(expr) {
  withCallingHandlers(force(expr), warning = function(w) {
    msg <- conditionMessage(w)
    if (grepl("unable to translate|input string [0-9]+ is invalid", msg)) {
      invokeRestart("muffleWarning")
    }
  })
}

eolas_http_perform <- function(req) {
  .eolas_follow_redirects(req, function(r) {
    .eolas_runtime$header_raw <- raw()
    resp <- .eolas_muffle_header_warnings(httr2::req_perform(.eolas_with_retry(r)))
    .eolas_restore_response_headers(resp)
  })
}

# Streaming counterpart of eolas_http_perform(): same redirect rule, no retry
# (a partly read stream can't be replayed).
.eolas_perform_connection <- function(req) {
  .eolas_follow_redirects(req, function(r) {
    .eolas_runtime$header_raw <- raw()
    resp <- .eolas_muffle_header_warnings(httr2::req_perform_connection(r))
    .eolas_restore_response_headers(resp)
  }, close_resp = function(resp) tryCatch(close(resp), error = function(e) NULL))
}

# Sanitise an error `detail` before it reaches cli_abort. A CF 5xx / origin error
# often delivers a multi-KB HTML page as the body; resp_body_string() then puts the
# whole page into `detail`, and cli_abort dumps thousands of chars of HTML at the
# user. Detect an HTML/Cloudflare body and replace it with a short message (+ cf-ray
# when present); cap any other runaway detail. Mirrors the Python client's
# _sanitize_error_detail. (2026-07-05 client audit EH-8.)
.eolas_sanitize_detail <- function(detail, resp) {
  if (!is.character(detail) || length(detail) != 1L || is.na(detail)) {
    return("Unknown error")
  }
  looks_html <- grepl("<html|<!doctype|<head|cloudflare|just a moment|_incapsula",
    detail,
    ignore.case = TRUE
  )
  if (looks_html) {
    cfray <- httr2::resp_header(resp, "cf-ray")
    msg <- "upstream returned an HTML error page (likely a Cloudflare or gateway error) -- retry"
    if (!is.null(cfray)) msg <- paste0(msg, " (cf-ray ", cfray, ")")
    return(msg)
  }
  if (nchar(detail) > 500L) {
    return(paste0(substr(detail, 1L, 500L), "... (truncated)"))
  }
  detail
}

# Server plan refusals, keyed by the X-Eolas-Error-Code response header.
.EOLAS_PLAN_ERROR_CODES <- c("bulk_not_in_plan", "trial_expired", "trial_soft_cap")

# Show each distinct X-Eolas-Notice (trial row cap / end date / Free sunset) once
# per R session as a warning of class `eolas_plan_notice`.
.eolas_plan_notice <- function(resp) {
  notice <- tryCatch(httr2::resp_header(resp, "X-Eolas-Notice"), error = function(e) NULL)
  if (is.null(notice) || !nzchar(notice)) {
    return(invisible(NULL))
  }
  seen <- .eolas_runtime$notices_seen %||% character()
  if (notice %in% seen) {
    return(invisible(NULL))
  }
  .eolas_runtime$notices_seen <- c(seen, notice)
  rlang::warn(notice, class = "eolas_plan_notice")
  invisible(notice)
}

# Abort with class `eolas_plan_error` when `resp` is a plan refusal.
# Fields: $code, $status, $upgrade_url. `tryCatch(..., eolas_plan_error = )`.
.eolas_abort_plan_error <- function(resp, detail) {
  code <- tryCatch(httr2::resp_header(resp, "X-Eolas-Error-Code"), error = function(e) NULL)
  status <- httr2::resp_status(resp)
  if (is.null(code) || !(code %in% .EOLAS_PLAN_ERROR_CODES) ||
        !(status %in% c(402L, 403L, 429L))) {
    return(invisible(NULL))
  }
  upgrade <- "https://eolas.nz/pricing"
  # HEAD probes (eolas_sync_bulk / eolas_get_local) carry no body: use the
  # plan notice header, else a plain reason, never the "CF gateway" fallback.
  if (!nzchar(detail) || grepl("^Empty response body", detail)) {
    notice <- tryCatch(httr2::resp_header(resp, "X-Eolas-Notice"), error = function(e) NULL)
    detail <- if (!is.null(notice) && nzchar(notice)) notice else switch(code,
      bulk_not_in_plan = "Bulk downloads and the /changes feed are not included in your plan.",
      trial_expired = "Your eolas trial has ended. Metadata stays available.",
      trial_soft_cap = "Your trial request allowance is used up."
    )
  }
  msg <- if (grepl("pricing", detail, fixed = TRUE)) detail else paste0(detail, " Upgrade: ", upgrade)
  rlang::abort(msg,
    class = c("eolas_plan_error", "eolas_http_error", "eolas_error"),
    code = code, status = status, upgrade_url = upgrade, call = NULL
  )
}

eolas_check_status <- function(resp) {
  status <- httr2::resp_status(resp)
  if (status == 200L) {
    .eolas_plan_notice(resp)
    return(invisible(resp))
  }

  # Double-tryCatch: first try JSON, then plain string, then synthesise a
  # message from the status code alone. The innermost fallback is critical for
  # CF 504/521/522 and origin-timeout responses that deliver an empty body --
  # resp_body_string() calls resp_body_raw() which cli_abort()s on 0-byte bodies,
  # producing a confusing internal traceback instead of a clear "retry" message.
  body <- tryCatch(
    .eolas_resp_json(resp),
    error = function(e) {
      tryCatch(
        list(detail = httr2::resp_body_string(resp)),
        error = function(e2) {
          list(detail = sprintf(
            "Empty response body (status %d). Likely CF gateway or origin timeout -- retry.",
            httr2::resp_status(resp)
          ))
        }
      )
    }
  )
  detail <- .eolas_sanitize_detail(body$detail %||% "Unknown error", resp)
  .eolas_abort_plan_error(resp, detail)

  if (status == 401L) {
    cli::cli_abort(
      c(
        "Authentication error: invalid or missing API key.",
        "i" = "Check the key, or set a new one with {.fn eolas_key_save} or the {.envvar EOLAS_API_KEY} environment variable.",
        "i" = "Get a free key at {.url https://eolas.nz/signup}"
      ),
      class = c("eolas_auth_error", "eolas_http_error", "eolas_error"),
      status = status, call = NULL
    )
  }
  # 403 detail is passed through verbatim. Used for Enterprise-only endpoints
  # (e.g. `eolas_integration()`) where the server's message tells the caller
  # exactly which upgrade they need.
  if (status == 403L) {
    cli::cli_abort("Authentication error: {detail}",
      class = c("eolas_auth_error", "eolas_http_error", "eolas_error"),
      status = status, call = NULL
    )
  }
  if (status == 429L) {
    retry <- httr2::resp_header(resp, "Retry-After")
    limit <- httr2::resp_header(resp, "X-RateLimit-Limit")
    reset <- httr2::resp_header(resp, "X-RateLimit-Reset")
    cfray <- httr2::resp_header(resp, "cf-ray")
    msg <- "Rate limit reached."
    if (!is.null(limit)) msg <- paste0(msg, " Plan limit: ", limit, " requests.")
    if (!is.null(retry)) {
      msg <- paste0(msg, " Retry after ", retry, "s.")
    } else if (!is.null(reset)) {
      msg <- paste0(msg, " Resets at ", reset, ".")
    }
    # A 429 with our X-RateLimit-* headers came from the API; one with only a
    # cf-ray was thrown at the Cloudflare edge before reaching the origin.
    if (!is.null(cfray) && is.null(limit)) {
      msg <- paste0(msg, " (Blocked at the Cloudflare edge -- cf-ray ", cfray, ".)")
    }
    retry_secs <- suppressWarnings(as.numeric(retry))
    cli::cli_abort(paste0(msg, " Upgrade for higher limits: https://eolas.nz/pricing"),
      class = c("eolas_rate_limit_error", "eolas_http_error", "eolas_error"),
      status = status,
      retry_after = if (length(retry_secs) == 1L) retry_secs else NA_real_,
      call = NULL
    )
  }
  if (status == 404L) {
    cli::cli_abort("Not found: {detail}",
      class = c("eolas_not_found_error", "eolas_http_error", "eolas_error"),
      status = status, call = NULL
    )
  }
  cli::cli_abort("API error (HTTP {status}): {detail}",
    class = c("eolas_http_error", "eolas_error"),
    status = status, call = NULL
  )
}

eolas_http_get <- function(path, ..., base_url = EOLAS_BASE_URL) {
  key <- eolas_get_key_internal()
  url <- paste0(base_url, path)
  req <- .eolas_request(url, key) |>
    # Total-request timeout so a black-holed connection can't hang the caller forever
    # (2026-07-05 client audit EH-1). 120s is ample for JSON metadata/data calls; the
    # bulk streaming builders set their own, larger budget.
    httr2::req_timeout(120) |>
    httr2::req_url_query(...)
  resp <- eolas_http_perform(req)
  eolas_check_status(resp)
  resp
}
