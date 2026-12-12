#' List available datasets
#'
#' Returns a tibble (or data frame) with one row per dataset, including name,
#' title, source, namespace, and description.
#'
#' @param source Optional source filter, e.g. `"Stats NZ"` or `"OECD"`.
#'   Use [eolas_list_statsnz()], [eolas_list_oecd()] etc. as convenient shortcuts.
#' @param base_url Override the API base URL (useful for testing).
#' @return A tibble.
#' @export
#' @examples
#' \dontrun{
#' eolas_key("your_key")
#' eolas_list()
#' eolas_list("Stats NZ")
#' }
eolas_list <- function(source = NULL, base_url = EOLAS_BASE_URL) {
  resp <- eolas_http_get("/v1/datasets", base_url = base_url)
  body <- .eolas_resp_json(resp, simplifyVector = TRUE)
  df <- as.data.frame(body$datasets %||% body)

  if (!is.null(source)) {
    df <- df[!is.na(df$source) & df$source == source, ]
    rownames(df) <- NULL
  }

  tibble::as_tibble(df)
}


.eolas_search_aliases <- list(
  hlfs = c(
    "hlfs", "household labour", "labour force survey", "labour force",
    "labour market", "unemployment rate"
  ),
  ocr = c("ocr", "official cash rate", "cash rate"),
  cpi = c("cpi", "consumer price", "inflation", "prices"),
  kapiti = c("kapiti", "kcdc_", "kapiti coast"),
  porirua = c("porirua", "pcc_")
)

.eolas_search_name_only <- c("hlfs", "kapiti", "porirua")

.eolas_search_rank <- list(
  cpi = c(rbnz_m1_prices = 0L, rbnz_m1_prices_longrun = 1L, nz_cpi = 2L),
  hlfs = c(
    nz_unemployment = 0L, rbnz_m9_labour_market = 1L,
    poppr_lab_national = 2L, poppr_lab_national_chars = 3L
  )
)

.eolas_cpi_guidance <- function() {
  paste0(
    "nz_cpi is OECD annual % change (quarterly). ",
    "For CPI index levels use rbnz_m1_prices (RBNZ, quarterly index)."
  )
}

.eolas_search_terms <- function(query) {
  q <- tolower(trimws(query))
  if (!nzchar(q)) {
    return(character(0))
  }
  aliases <- .eolas_search_aliases[[q]]
  if (!is.null(aliases)) aliases else q
}

.eolas_search_mask <- function(df, needles, search_description = TRUE) {
  if (!nrow(df) || !length(needles)) {
    return(rep(FALSE, nrow(df)))
  }
  cols <- intersect(c("name", "title"), names(df))
  if (search_description) cols <- c(cols, intersect("description", names(df)))
  if (!length(cols)) {
    return(rep(FALSE, nrow(df)))
  }
  mask <- rep(FALSE, nrow(df))
  for (col in cols) {
    hay <- tolower(ifelse(is.na(df[[col]]), "", as.character(df[[col]])))
    for (needle in tolower(needles)) {
      mask <- mask | grepl(needle, hay, fixed = TRUE)
    }
  }
  mask
}


#' Search datasets by name, title, or description
#'
#' Substring search over the dataset catalog. Common analyst tokens are
#' expanded -- e.g. `"HLFS"` also matches labour-force and unemployment
#' datasets; `"OCR"` matches official cash rate datasets.
#'
#' @param query Search string (case-insensitive).
#' @param source Optional source filter, e.g. `"RBNZ"`.
#' @param base_url Override the API base URL (useful for testing).
#' @return A tibble of matching datasets (same columns as [eolas_list()]).
#' @export
#' @examples
#' \dontrun{
#' eolas_key("your_key")
#' eolas_search("HLFS")
#' eolas_search("OCR", source = "RBNZ")
#' }
eolas_search <- function(query, source = NULL, base_url = EOLAS_BASE_URL) {
  df <- eolas_list(source = source, base_url = base_url)
  needles <- .eolas_search_terms(query)
  rank_key <- tolower(trimws(query))
  if (!length(needles)) {
    return(tibble::as_tibble(df[0, , drop = FALSE]))
  }
  name_only <- rank_key %in% .eolas_search_name_only
  out <- tibble::as_tibble(df[.eolas_search_mask(df, needles, search_description = !name_only), , drop = FALSE])
  if (nrow(out) && "name" %in% names(out) && rank_key %in% names(.eolas_search_rank)) {
    priority <- .eolas_search_rank[[rank_key]]
    ord <- order(ifelse(out$name %in% names(priority), priority[out$name], 99L))
    out <- out[ord, , drop = FALSE]
  }
  if (tolower(trimws(query)) %in% c("cpi", "consumer price", "consumer price index", "inflation")) {
    cli::cli_inform(.eolas_cpi_guidance())
  }
  out
}


#' Get metadata for a single dataset
#'
#' @param name Dataset identifier, e.g. `"nz_cpi"`.
#' @param base_url Override the API base URL (useful for testing).
#' @return A one-row tibble with dataset metadata.
#' @seealso [eolas_freshness]
#' @export
#' @examples
#' \dontrun{
#' eolas_key("your_key")
#' eolas_info("nz_cpi")
#' }
eolas_info <- function(name, base_url = EOLAS_BASE_URL) {
  resp <- eolas_http_get(paste0("/v1/datasets/", name), base_url = base_url)
  body <- .eolas_resp_json(resp, simplifyVector = FALSE)
  .eolas_parse_info_response(body)
}


# Internal: one-time nudge for users on the slower JSON path. Pushy (every
# JSON-path user is told the exact fix + the measured win) but never aborts --
# `arrow` stays in Suggests so install never breaks on a constrained box.
.eolas_nag_arrow_once <- function() {
  if (isTRUE(.eolas_runtime$arrow_nagged)) {
    return(invisible())
  }
  .eolas_runtime$arrow_nagged <- TRUE
  cli::cli_alert_info(c(
    "Using the slower JSON transport.",
    "i" = "Install {.pkg arrow} for {.strong much faster} downloads (~5x end-to-end, ~82x parse on large datasets): {.run install.packages(\"arrow\")}"
  ))
}

# JSON rows from httr2::resp_body_json(simplifyVector = FALSE) may carry
# NULL / length-0 fields (e.g. geometry_wkt: null). Normalise before
# as.data.frame() so row counts stay aligned.
.eolas_json_rows_to_df <- function(rows) {
  if (!is.list(rows) || length(rows) == 0L) {
    return(data.frame(stringsAsFactors = FALSE))
  }
  parts <- lapply(rows, function(row) {
    if (!is.list(row)) {
      return(NULL)
    }
    fixed <- lapply(row, function(v) {
      if (is.null(v) || length(v) == 0L) NA else v
    })
    as.data.frame(fixed, stringsAsFactors = FALSE)
  })
  parts <- Filter(Negate(is.null), parts)
  if (length(parts) == 0L) {
    return(data.frame(stringsAsFactors = FALSE))
  }
  do.call(rbind, parts)
}

# TRUE only when `e` says the server cannot serve format=arrow (so a JSON retry can
# succeed): 400 / 406 / 415 / 422 / 501. Anything else -- auth, not found, rate
# limit, plan, unknown error -- would fail identically on JSON, so it must not retry.
.eolas_arrow_format_problem <- function(e) {
  status <- tryCatch(e$status, error = function(err) NULL)
  inherits(e, "eolas_http_error") && is.numeric(status) &&
    status %in% c(400L, 406L, 415L, 422L, 501L)
}

# Internal: fetch dataset rows as a data.frame. Negotiates Arrow IPC over the
# wire (typed, columnar -- far faster than JSON for large pulls), transparently
# falling back to JSON for older servers, a missing `arrow` package, or any
# parse issue. The returned data.frame is identical either way.
.eolas_fetch_df <- function(name, params, base_url, envelope = FALSE) {
  path <- paste0("/v1/datasets/", name, "/data")
  if (isTRUE(envelope)) params$envelope <- 1L

  if (requireNamespace("arrow", quietly = TRUE) && !isTRUE(envelope)) {
    if (!isFALSE(.eolas_runtime$arrow_supported)) {
      resp <- tryCatch(
        do.call(
          eolas_http_get,
          c(list(path, base_url = base_url, format = "arrow"), params)
        ),
        # Capture any error as a value (do NOT re-raise inside the handler: a
        # stop() there is re-caught by this same tryCatch and swallowed).
        error = function(e) e
      )
      if (inherits(resp, "condition")) {
        # Re-raise (OUTSIDE the handler, see above) everything except a format
        # problem, so one failure costs one request, not two:
        #  * transport failure (timeout / connection / DNS): recurs identically on
        #    the JSON attempt, which would pay the req_timeout() budget twice;
        #  * any eolas HTTP error that is not about the format (401, 403, 404, 429,
        #    5xx after retries, plan errors): the JSON attempt would fail the same way
        #    and use another request from the caller's allowance.
        # Only a "server cannot do Arrow" answer falls through to JSON. A
        # 200-but-non-arrow old server never errors here; it is handled by the
        # content-type check below.
        if (inherits(resp, "httr2_failure") || !.eolas_arrow_format_problem(resp)) stop(resp)
        resp <- NULL
      }
      # Content-Type is NA when a non-UTF-8 header discarded the block.
      # Sniff the body (or the format we asked for) instead of trusting it.
      fmt <- if (is.null(resp)) "" else .eolas_sniff_body_format(resp, requested = "arrow")
      if (!is.null(resp) && identical(fmt, "arrow")) {
        .eolas_runtime$arrow_supported <- TRUE
        tbl <- arrow::read_ipc_stream(httr2::resp_body_raw(resp))
        return(list(
          df = as.data.frame(tbl),
          resp = resp,
          data_sources = NULL
        ))
      }
      # Old server ignored format=arrow -- remember so we don't pay the failed
      # round-trip on every future call this session.
      if (!is.null(resp)) .eolas_runtime$arrow_supported <- FALSE
    }
  } else {
    .eolas_nag_arrow_once()
  }

  resp <- do.call(
    eolas_http_get,
    c(list(path, base_url = base_url), params)
  )
  body <- .eolas_resp_json(resp, simplifyVector = FALSE)
  rows <- body$data %||% body
  sources <- if (is.list(body) && !is.null(body$data_sources)) body$data_sources else NULL
  list(
    df = .eolas_json_rows_to_df(rows),
    resp = resp,
    data_sources = sources
  )
}

#' Fetch dataset rows
#'
#' The generic workhorse -- use [eolas_get_statsnz()], [eolas_get_oecd()] etc. for
#' source-tagged results and a nicer print output.
#'
#' Hits the live `/v1/datasets/{name}/data` endpoint for slices and smaller
#' datasets.  Pulls on large or geospatial tables that are not a bounded
#' slice (`limit` of at most 10,000 rows, or a `start`/`end` date filter) are
#' **auto-routed** to [eolas_get_local()] (CDN-backed Parquet/GeoParquet) --
#' so `eolas_get("nz_addresses")` and `eolas_get_linz("nz_addresses")` work
#' without hitting the API 413 guard.
#'
#' @param name Dataset identifier, e.g. `"nz_cpi"`.
#' @param start ISO date lower bound, e.g. `"2020-01-01"`. Optional.
#' @param end   ISO date upper bound, e.g. `"2024-12-31"`. Optional.
#' @param limit Max rows to return. Default `NULL` requests the full dataset
#'   (server enforces a 50,000-row cap on Free/Starter plans; Pro is unlimited).
#'   When set and a `date` column is present, returns the **most recent** N rows.
#'   If the server capped the window (`X-Eolas-Truncated: true`) the call warns
#'   and stamps `eolas_meta(df)$truncated = TRUE` / `row_cap`: the rows are the
#'   latest N *within* that file-order slice, not the dataset's most recent N.
#'   On large (>100,000-row) or geometry tables without `start`/`end` the live
#'   API only serves a slice of at most 10,000 rows; `NULL`, `0` and larger
#'   limits are refused with HTTP 413, so `eolas_get()` serves them from the
#'   bulk cache ([eolas_get_local()]) and applies the limit client-side.
#' @param as_sf Convert geospatial datasets to an `sf` object (CRS = WGS84).
#'   `NULL` (default) auto-converts when the dataset has a `geometry_wkt`
#'   column AND the `sf` package is installed. `TRUE` forces conversion (errors
#'   if `sf` is missing). `FALSE` keeps the raw WKT string column.
#'   Install with `install.packages("sf")`. Cannot be combined with
#'   `as_arrow = TRUE`.
#' @param as_arrow When `TRUE`, return an `arrow::Table` instead of a
#'   `data.frame` or `sf` object.  Geometry stays as Arrow buffers
#'   (zero-copy, no sf allocation) -- suitable for DuckDB / dplyr pipelines.
#'   Works on every dataset. Cannot be combined with `as_sf = TRUE` (stops
#'   with an error). Requires the `arrow` package: `install.packages("arrow")`.
#' @param meta When `TRUE` (default), fetch dataset metadata from
#'   `GET /v1/datasets/{name}` once per session (cached) and attach it as
#'   `eolas_meta` / `eolas_columns` attributes. Pass `FALSE` to skip the extra
#'   round-trip. See [eolas_meta()] and [eolas_column_label()].
#' @param envelope When `TRUE`, request `?envelope=1` (JSON only) and attach
#'   the `data_sources` licence block. Response `X-Eolas-*` headers are merged
#'   into metadata.
#' @param progress Control bulk download/read progress when the request is
#'   auto-routed to [eolas_get_local()]. `NULL` (default) shows both phases in
#'   interactive sessions; set `EOLAS_NO_PROGRESS=1` to suppress. Ignored on the
#'   live API path. See [eolas_get_local()] for `"download"` / `"read"` selectors.
#' @param force When `TRUE` and the request is auto-routed to [eolas_get_local()],
#'   drop session [eolas_info()] cache and re-download the on-disk bulk file
#'   even when the sidecar says it is current. Ignored on the live API path
#'   (no row cache there). See [eolas_cache_clear()].
#' @param geometry When `FALSE`, ask the API to omit the `geometry_wkt` column.
#'   The column is projected away at the storage layer, so it is never read or
#'   transferred -- much faster and smaller on TA/RC boundary tables where you
#'   only want the attributes. Two-thirds of eolas datasets carry geometry, and
#'   on those the WKT usually dwarfs the rest of the row. Also lifts the
#'   whole-dataset restriction on spatial tables (geometry is one of the two
#'   triggers), so `eolas_get(name, geometry = FALSE)` can return a small
#'   boundary table in full. Errors if combined with `as_sf = TRUE`, which would
#'   have no geometry to convert.
#' @param base_url Override the API base URL (useful for testing).
#' @param ... Forwarded to [eolas_get_local()] on auto-route (`cache_dir`,
#'   `format`, `freshness`, etc.).
#' @return A `eolas_dataset` tibble with `date` coerced to `Date`, or an
#'   `sf` object when geometry is present and conversion is enabled. Table and
#'   column metadata are attached as attributes (not printed by default).
#' @seealso [eolas_freshness] for last updated, latest observation,
#'   `refresh_cadence`, `observation_frequency`, and the bulk `freshness`
#'   parameter.
#' @export
#' @examples
#' \dontrun{
#' eolas_key("your_key")
#' df <- eolas_get("nz_cpi", start = "2020-01-01")
#' library(ggplot2)
#' ggplot(df, aes(date, value)) +
#'   geom_line()
#'
#' # Attributes only -- skips the geometry_wkt column entirely
#' tas <- eolas_get("territorial_authority_2023", geometry = FALSE)
#' }
eolas_get <- function(name, start = NULL, end = NULL, limit = NULL,
                      as_sf = NULL, as_arrow = FALSE, meta = TRUE,
                      envelope = FALSE, progress = NULL, force = FALSE,
                      geometry = TRUE, base_url = EOLAS_BASE_URL, ...) {
  # ---- as_arrow / as_sf conflict guard ----------------------------------------
  if (isTRUE(as_arrow) && isTRUE(as_sf)) {
    stop(
      "as_arrow = TRUE and as_sf = TRUE are mutually exclusive. ",
      "as_arrow returns an arrow::Table (no geometry materialisation); ",
      "as_sf materialises geometry as sf objects. Choose one.",
      call. = FALSE
    )
  }
  if (isFALSE(geometry) && isTRUE(as_sf)) {
    stop(
      "geometry = FALSE and as_sf = TRUE are contradictory. ",
      "geometry = FALSE asks the API to omit the geometry_wkt column, ",
      "leaving nothing for as_sf to convert. Choose one.",
      call. = FALSE
    )
  }
  if (isTRUE(envelope) && isTRUE(as_arrow)) {
    stop(
      "envelope = TRUE requires as_arrow = FALSE (JSON envelope only).",
      call. = FALSE
    )
  }

  official <- .eolas_try_official_get(name, start = start, end = end, limit = limit)
  if (!is.null(official)) {
    return(official)
  }

  limits <- .eolas_resolve_fetch_limit(limit)

  # start/end only apply when the dataset exposes a date filter column.
  if (!is.null(start) || !is.null(end)) {
    bounds_meta <- tryCatch(
      if (isTRUE(meta)) .eolas_info_cached(name, base_url = base_url) else NULL,
      error = function(e) NULL
    )
    resolved <- .eolas_resolve_date_bounds(bounds_meta, start, end)
    if (isTRUE(resolved$stripped)) {
      cli::cli_warn(c(
        "!" = "start/end ignored for {.val {name}}: no date filter column (not a time-series table).",
        "i" = "Use {.code limit=} for row caps or {.fn eolas_get_local} for the full table."
      ))
    }
    start <- resolved$start
    end <- resolved$end
  }

  # Non-slice pull on large/geo tables -> bulk cache (mirrors Python get()).
  # Matches the API 413 guard (architecture.md 2.5.4c): with no start/end on a
  # >100k-row or geometry dataset, only a slice of 0 < limit <= 10,000 rows is
  # served live; limit = NULL, limit = 0 and any bigger limit are refused
  # alike. Serve those from eolas_get_local() and apply the limit client-side
  # with eolas_get()'s usual most-recent-N semantics.
  if (is.null(start) && is.null(end) && !.eolas_live_slice_allowed(limit) &&
    !isTRUE(envelope) && !isTRUE(as_arrow)) {
    routed <- .eolas_maybe_route_get_local(
      name = name, as_sf = as_sf, meta = meta, progress = progress,
      force = force, base_url = base_url, geometry = geometry, ...
    )
    if (!is.null(routed)) {
      if (!is.null(limits$user) && limits$user > 0L) {
        if ("date" %in% names(routed)) {
          routed <- routed[order(routed$date), , drop = FALSE]
          rownames(routed) <- NULL
        }
        routed <- .eolas_apply_row_limit(routed, limits$user)
      }
      return(routed)
    }
  }

  # ---- live path ---------------------------------------------------------------
  params <- list()
  if (!is.null(start)) params$start <- start
  if (!is.null(end)) params$end <- end
  # Only send the parameter when narrowing: an explicit geometry=true is the
  # server default, and omitting it keeps URLs (and any CDN cache keys) stable
  # for the overwhelming majority of calls.
  if (isFALSE(geometry)) params$geometry <- "false"

  meta_info <- .eolas_fetch_meta_info(name, base_url, meta)

  # Positive limits on large/geo datasets must reach the API -- limit=0 triggers 413.
  # Only a safe slice (<= 10,000) gets here on such a table without start/end:
  # anything bigger was routed to bulk above, or (envelope / as_arrow / no bulk
  # export) is left to the server's 413, whose message names the options.
  if (!is.null(limits$user) && limits$user > 0L &&
    is.null(start) && is.null(end) &&
    !is.null(meta_info) &&
    .eolas_live_pull_blocked(meta_info, geometry = geometry)) {
    limits$fetch <- limits$user
  }
  params$limit <- limits$fetch

  fetched <- .eolas_fetch_df(name, params, base_url, envelope = envelope)
  df <- fetched$df
  if (!is.null(fetched$resp)) {
    meta_info <- .eolas_merge_provenance(meta_info, .eolas_provenance_from_headers(fetched$resp))
    # Plan-cap truncation (C22): the server serves a file-order slice and says
    # so in X-Eolas-Truncated. Warn on EVERY return path (arrow / tibble / sf)
    # and stamp the metadata -- a silent 50k slice looks like the whole table,
    # and limit= then picks the "latest N" from inside that slice.
    trunc <- .eolas_warn_if_truncated(name, fetched$resp, limits$user)
    meta_info <- .eolas_merge_truncation(meta_info, trunc)
  }
  if (!is.null(fetched$data_sources) && is.data.frame(meta_info) && nrow(meta_info) >= 1L) {
    meta_info$data_sources <- list(fetched$data_sources)
  }

  if ("date" %in% names(df)) {
    df$date <- as.Date(df$date)
    # API streams from Iceberg in file order, not chronological -- sort here so
    # callers can `ggplot(df, aes(date, value)) + geom_line()` without zigzag.
    df <- df[order(df$date), , drop = FALSE]
    rownames(df) <- NULL
  }
  df <- .eolas_apply_row_limit(df, limits$user)

  # as_arrow on the live path: convert the data.frame to an arrow::Table,
  # avoiding any sf/shapely allocation. geometry_wkt stays as a character column.
  if (isTRUE(as_arrow)) {
    if (!requireNamespace("arrow", quietly = TRUE)) {
      stop(
        "The `arrow` package is required for as_arrow = TRUE. ",
        "Install with: install.packages(\"arrow\")",
        call. = FALSE
      )
    }
    return(arrow::as_arrow_table(df))
  }

  result <- new_eolas_dataset(df, name = name, meta_info = meta_info)

  # Optional sf conversion. as_sf=NULL auto-converts when (a) geometry_wkt is
  # present AND (b) the sf package is installed. as_sf=TRUE forces and errors
  # if sf is missing; as_sf=FALSE keeps the raw WKT string column.
  if (!isFALSE(as_sf) && "geometry_wkt" %in% names(result)) {
    result <- .eolas_to_sf(result, force = isTRUE(as_sf))
  }

  result
}


# Internal: convert a data frame with a geometry_wkt column to an sf object
# (CRS = WGS84 / EPSG:4326). Returns the original df if sf isn't installed and
# `force` is FALSE; errors if `force` is TRUE.
.eolas_to_sf <- function(df, force = FALSE) {
  if (!requireNamespace("sf", quietly = TRUE)) {
    if (force) {
      stop("The 'sf' package is required to return geospatial datasets as sf ",
        "objects. Install with: install.packages('sf')",
        call. = FALSE
      )
    }
    return(df)
  }
  # Preserve eolas_dataset-style metadata so attrs survive the conversion
  was_eolas <- inherits(df, "eolas_dataset")
  vs_name <- attr(df, "eolas_name")
  vs_source <- attr(df, "eolas_source")
  vs_meta <- attr(df, "eolas_meta")
  vs_columns <- attr(df, "eolas_columns")
  # Tibble backing -- sf::st_as_sf doesn't reliably drop the WKT column when
  # called on a class-extended data frame (e.g. eolas_dataset).
  plain <- if (inherits(df, "tbl_df")) {
    tibble::as_tibble(df)
  } else {
    tibble::as_tibble(as.data.frame(df))
  }

  # Some NZ geospatial datasets legitimately contain rows with no geometry --
  # e.g. non-digitised "oceanic" / "area outside region" meshblocks. A single
  # such row makes sf::st_as_sf(wkt=) abort the whole conversion with
  # "OGR: Unsupported geometry type". Parse defensively: blank/NA/sentinel
  # values and any individually-unparseable WKT become EMPTY geometry, every
  # attribute row is preserved, and the caller gets a warning with the count.
  raw <- as.character(plain[["geometry_wkt"]])
  trimmed <- trimws(raw)
  blank <- is.na(raw) | !nzchar(trimmed) |
    toupper(trimmed) %in% c("NA", "NONE", "NULL", "NAN")

  # Cheap shape screen: a WKT value must start with an OGC/ISO geometry
  # keyword (optionally SRID-prefixed). Values that fail this are not WKT at
  # all (sentinels, error text) -- classify them without handing GDAL a
  # garbage string, which both avoids GDAL's stderr chatter and is faster.
  wkt_kw <- paste0(
    "^(SRID=\\d+\\s*;\\s*)?(POINT|LINESTRING|POLYGON|MULTIPOINT|",
    "MULTILINESTRING|MULTIPOLYGON|GEOMETRYCOLLECTION|CIRCULARSTRING|",
    "COMPOUNDCURVE|CURVEPOLYGON|MULTICURVE|MULTISURFACE|",
    "POLYHEDRALSURFACE|TIN|TRIANGLE)\\b"
  )
  not_wkt <- !blank & !grepl(wkt_kw, toupper(trimmed))

  geoms <- vector("list", length(raw))
  bad <- not_wkt
  idx <- which(!blank & !not_wkt)

  # Fast path: vectorised parse of the plausibly-WKT rows. Succeeds for the
  # common case (only problem rows were blank/non-WKT), so we pay the per-row
  # cost only when there is genuinely malformed WKT among them (e.g. a
  # server-side truncated polygon).
  parsed <- if (length(idx)) {
    tryCatch(sf::st_as_sfc(raw[idx], crs = 4326), error = function(e) NULL)
  } else {
    sf::st_sfc(crs = 4326)
  }

  if (length(idx) && is.null(parsed)) {
    for (j in seq_along(idx)) {
      i <- idx[j]
      g <- tryCatch(sf::st_as_sfc(raw[i], crs = 4326),
        error = function(e) NULL
      )
      if (is.null(g)) bad[i] <- TRUE else geoms[[i]] <- g[[1]]
    }
  } else if (length(idx)) {
    for (j in seq_along(idx)) geoms[[idx[j]]] <- parsed[[j]]
  }

  empty_i <- which(blank | bad)
  if (length(empty_i)) {
    eg <- sf::st_geometrycollection() # EMPTY; type-agnostic placeholder
    for (i in empty_i) geoms[[i]] <- eg
  }

  n_blank <- sum(blank)
  n_bad <- sum(bad)
  if (n_blank || n_bad) {
    n_missing <- n_blank + n_bad
    n_total <- length(raw)
    cli::cli_warn(c(
      "{.val {n_missing}} of {.val {n_total}} row(s) had no usable geometry ({.val {n_blank}} empty/null, {.val {n_bad}} unparseable WKT) and were returned with {.strong EMPTY} geometry.",
      "i" = "Filter with {.code !sf::st_is_empty(x)} if needed."
    ))
  }

  plain[["geometry_wkt"]] <- NULL
  # Geometry column is named "geometry" for consistency with the sf ecosystem.
  result <- .eolas_sf_as_tibble(
    sf::st_sf(plain, geometry = sf::st_sfc(geoms, crs = 4326))
  )
  if (!is.null(vs_name)) attr(result, "eolas_name") <- vs_name
  if (!is.null(vs_source)) attr(result, "eolas_source") <- vs_source
  if (!is.null(vs_meta)) attr(result, "eolas_meta") <- vs_meta
  if (!is.null(vs_columns)) attr(result, "eolas_columns") <- vs_columns
  if (was_eolas) {
    result <- structure(result, class = c("eolas_dataset", class(result)))
  }
  result
}


#' Download a dataset via the live API
#'
#' Streams `GET /v1/datasets/{name}/data` to a file. Works for **all**
#' datasets, including OECD and other licence-restricted tables where bulk
#' export is unavailable (e.g. `"nz_cpi"`). For whole-dataset pulls on very
#' large or geospatial tables, prefer [eolas_download_bulk()] when bulk export
#' is permitted.
#'
#' @param name Dataset identifier, e.g. `"nz_cpi"`.
#' @param path Where to write the file (required).
#' @param format `"csv"` (default), `"parquet"`, `"arrow"`, or `"json"`.
#' @param start ISO date lower bound. Optional.
#' @param end ISO date upper bound. Optional.
#' @param limit Max rows. `NULL` (default) requests the full dataset (subject
#'   to plan caps). This is the **live** path and does not auto-route: on a
#'   large (more than 100,000 rows) or geometry table without a `start`/`end`
#'   date filter the API only accepts `1..10000`; `NULL`, `0` and anything
#'   larger are refused with
#'   HTTP 413 -- use [eolas_download_bulk()] or [eolas_get()] for those.
#' @param progress Download progress bar control (`"download"` phase only).
#'   `NULL` auto-detects in interactive sessions; suppressed by
#'   `EOLAS_NO_PROGRESS=1`.
#' @param base_url Override the API base URL (useful for testing).
#' @return Invisibly the normalised output path.
#' @export
#' @examples
#' \dontrun{
#' eolas_key("your_key")
#' eolas_download("nz_cpi", path = "nz_cpi.csv")
#' eolas_download("nz_cpi", path = "nz_cpi.parquet", format = "parquet")
#' }
eolas_download <- function(name,
                           path,
                           format = "csv",
                           start = NULL,
                           end = NULL,
                           limit = NULL,
                           progress = NULL,
                           base_url = EOLAS_BASE_URL) {
  if (!is.character(name) || length(name) != 1L || !nzchar(name)) {
    stop("name must be a non-empty string", call. = FALSE)
  }
  if (missing(path) || !is.character(path) || length(path) != 1L || !nzchar(path)) {
    stop("path must be a non-empty file path", call. = FALSE)
  }

  fmt <- tolower(format)
  allowed <- c("csv", "parquet", "arrow", "json")
  if (!fmt %in% allowed) {
    stop(
      "Unknown format: ", sQuote(format),
      ". Expected one of: ", paste(allowed, collapse = ", "),
      call. = FALSE
    )
  }

  params <- list(format = fmt)
  if (!is.null(start)) params$start <- start
  if (!is.null(end)) params$end <- end
  # Send the caller's limit verbatim: unlike eolas_get(), download has no
  # date-sort/trim step, so the server must do the capping (limit = 0 would
  # write the whole table / plan slice to disk).
  params$limit <- if (is.null(limit)) 0L else as.integer(limit)

  out_path <- normalizePath(path.expand(path), mustWork = FALSE)
  parent <- dirname(out_path)
  if (!dir.exists(parent)) dir.create(parent, recursive = TRUE, showWarnings = FALSE)

  key <- eolas_get_key_internal()
  url <- paste0(base_url, "/v1/datasets/", name, "/data")
  req <- .eolas_request(url, key) |>
    # Generous total-request timeout for a streaming download so a black-holed
    # connection can't hang forever, while still allowing a large file. (audit EH-1)
    httr2::req_timeout(1800) |>
    httr2::req_url_query(!!!params)

  show_bar <- .eolas_resolve_progress(progress, "download")
  resp <- .eolas_perform_connection(req)
  eolas_check_status(resp)
  # user_limit = NULL: the "latest N within the slice" clause only applies to
  # eolas_get(), which trims client-side; the file holds exactly what came back.
  .eolas_warn_if_truncated(name, resp)

  total <- .eolas_resp_content_length(resp)
  bytes_written <- .eolas_stream_to_file(
    resp,
    dest_path = out_path,
    total_bytes = total,
    label = paste0("Downloading ", basename(out_path)),
    show_bar = show_bar
  )
  if (bytes_written <= 0L) {
    stop(
      "Live download for ", sQuote(name), " returned an empty body (0 bytes). ",
      "Check plan row caps or try a smaller date range.",
      call. = FALSE
    )
  }
  invisible(out_path)
}
