# Official Enterprise reader (Postgres-from-Parquet).
# Lockstep with eolas-data 1.15.0. The Postgres driver is in Suggests (RPostgres, DBI).

.or <- function(a, b) if (is.null(a) || (is.character(a) && !nzchar(a))) b else a

.OFFICIAL_RESERVED <- c(
  "eolas_official_reader_manifest",
  "eolas_official_reader_attributions"
)

.eolas_physical_identifier <- function(name, full_id) {
  raw <- charToRaw(enc2utf8(name))
  if (length(raw) <= 63L) {
    return(name)
  }
  prefix <- raw[seq_len(min(54L, length(raw)))]
  # Do not split a UTF-8 continuation byte.
  while (length(prefix) && bitwAnd(as.integer(prefix[length(prefix)]), 0xC0) == 0x80) {
    prefix <- prefix[-length(prefix)]
  }
  digest <- openssl::sha1(charToRaw(enc2utf8(full_id)))
  hex <- paste(as.character(digest), collapse = "")
  paste0(rawToChar(prefix), "_", substr(hex, 1L, 8L))
}

eolas_table_physical_name <- function(namespace, table) {
  .eolas_physical_identifier(table, paste(namespace, table, sep = "."))
}

.LICENCE_URIS <- c(
  "CC-BY 4.0" = "https://creativecommons.org/licenses/by/4.0/",
  "CC BY 3.0 NZ" = "https://creativecommons.org/licenses/by/3.0/nz/",
  "CC BY-ND 3.0 NZ" = "https://creativecommons.org/licenses/by-nd/3.0/nz/",
  "CC BY-NC 4.0" = "https://creativecommons.org/licenses/by-nc/4.0/"
)

.eolas_is_nd_licence <- function(licence) {
  identical(licence, "CC BY-ND 3.0 NZ") || grepl("(^|[ -])BY-ND([ -]|$)", licence, ignore.case = FALSE)
}

.eolas_compose_notice <- function(namespace, table, licence, attribution,
                                  source_url = NULL, last_refreshed_at = NULL,
                                  snapshot_id = NULL, seq_floor = NULL, seq_high = NULL,
                                  current_state_filter = NULL, loaded_at = NULL) {
  if (is.null(loaded_at)) loaded_at <- as.POSIXct(Sys.time(), tz = "UTC")
  uri <- unname(.LICENCE_URIS[licence])
  if (is.na(uri)) uri <- NULL
  licence_line <- if (!is.null(uri)) {
    paste0("Licence: ", licence, " \u2014 ", uri)
  } else {
    paste0("Licence: ", licence)
  }
  # The template uses an em dash in the spec's licence URI line. Keep it as the
  # typographic character from the published NOTICE template.
  if (identical(namespace, "linz")) {
    if (identical(licence, "Licence not confirmed")) {
      source_stmt <- "Contains data sourced from the LINZ Data Service (https://data.linz.govt.nz/); licence not confirmed."
    } else if (!is.null(uri)) {
      source_stmt <- paste0(
        "Contains data sourced from the LINZ Data Service (https://data.linz.govt.nz/) licensed for reuse under ",
        licence, " (", uri, ")."
      )
    } else {
      source_stmt <- paste0(
        "Contains data sourced from the LINZ Data Service (https://data.linz.govt.nz/) licensed for reuse under ",
        licence, "."
      )
    }
  } else {
    source_stmt <- paste0("Source: ", attribution)
  }
  if (endsWith(table, "_changes")) {
    changes <- "eolas has added change-tracking columns (`_eolas_seq`, `_eolas_op`, `_eolas_committed_at`, `_eolas_snapshot_id`)."
  } else if (.eolas_is_nd_licence(licence)) {
    changes <- "No changes (copied exactly)."
  } else if (!is.null(current_state_filter) && nzchar(current_state_filter)) {
    changes <- "eolas keeps version history (SCD2 columns)."
  } else {
    changes <- "Loaded into PostgreSQL by eolas; column names may be mapped."
  }
  if (!is.null(seq_floor) && !is.null(seq_high)) {
    wm <- paste0("Snapshot / feed watermark: ", seq_floor, "..", seq_high)
  } else if (!is.null(snapshot_id) && nzchar(snapshot_id)) {
    wm <- paste0("Snapshot / feed watermark: ", snapshot_id)
  } else {
    wm <- "Snapshot / feed watermark: unknown"
  }
  redistrib <- if (licence %in% c("CC-BY 4.0", "CC BY 3.0 NZ")) {
    "Redistribution permitted under the licence above; this NOTICE must travel with the data."
  } else {
    "Keep the credit and follow the stated terms."
  }
  loaded <- format(as.POSIXct(loaded_at, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  lines <- c(
    paste0("eolas official reader copy — ", namespace, ".", table),
    paste0("Attribution: ", attribution),
    licence_line,
    source_stmt
  )
  if (!is.null(source_url) && nzchar(source_url)) {
    lines <- c(lines, paste0("Source URL: ", source_url))
  }
  lines <- c(
    lines,
    paste0("Data as of: ", if (is.null(last_refreshed_at) || !nzchar(last_refreshed_at)) "unknown" else last_refreshed_at),
    paste0("Changes: ", changes),
    wm,
    paste0("Loaded: ", loaded, " by the official eolas reader (https://eolas.nz)"),
    redistrib
  )
  paste0(paste(lines, collapse = "\n"), "\n")
}

# Entitlement cache: wall-clock fail-closed (base R has no monotonic clock).
.eolas_parse_iso <- function(x) {
  if (is.null(x) || !nzchar(x)) return(NULL)
  as.POSIXct(sub("Z$", "+0000", x), tz = "UTC", format = "%Y-%m-%dT%H:%M:%S%z")
}

.eolas_entitlement_valid_wall <- function(entry, now = NULL) {
  now <- as.POSIXct(.or(now, Sys.time()), tz = "UTC")
  checked <- .eolas_parse_iso(entry$checked_at)
  until <- .eolas_parse_iso(entry$cache_until)
  if (is.null(checked) || is.null(until)) return(FALSE)
  if (now < checked) return(FALSE)
  now < until
}

.eolas_build_entitlement <- function(me, http_date = NULL, wall_now = NULL) {
  wall_now <- as.POSIXct(.or(wall_now, Sys.time()), tz = "UTC")
  checked <- .eolas_parse_iso(me$checked_at)
  until <- .eolas_parse_iso(me$cache_until)
  if (is.null(checked) || is.null(until)) {
    cli::cli_abort("GET /v1/me is missing checked_at or cache_until; failing closed.")
  }
  skew <- 5 * 60
  if (!is.null(http_date)) {
    hd <- as.POSIXct(http_date, tz = "UTC")
    if (as.numeric(checked - hd, units = "secs") > skew) {
      cli::cli_abort("checked_at is more than 5 minutes ahead of the HTTP Date header.")
    }
  } else if (as.numeric(checked - wall_now, units = "secs") > skew) {
    cli::cli_abort("checked_at is more than 5 minutes ahead of local now.")
  }
  if (is.null(me$org_id) || !nzchar(as.character(me$org_id))) {
    cli::cli_abort("official reader requires an organisation-bound Enterprise key.")
  }
  if (!identical(me$plan, "enterprise")) {
    cli::cli_abort("official reader is Enterprise only.")
  }
  if (identical(me$subscription_status, "inactive")) {
    cli::cli_abort("subscription is inactive.")
  }
  if (!isTRUE(me$subscription_status %in% c("active", "past_due"))) {
    cli::cli_abort("subscription_status is not entitling.")
  }
  me
}

.eolas_resolve_store <- function(store = NULL, uri = NULL) {
  cfg_path <- path.expand("~/.eolas/config.json")
  cfg <- list()
  if (file.exists(cfg_path)) {
    cfg <- tryCatch(jsonlite::fromJSON(cfg_path, simplifyVector = FALSE), error = function(e) list())
  }
  kind <- tolower(.or(store, Sys.getenv("EOLAS_STORE", unset = .or(cfg$store, "file"))))
  conn <- .or(uri, Sys.getenv("EOLAS_POSTGRES_URI", unset = ""))
  if (!nzchar(conn)) conn <- Sys.getenv("EOLAS_DATABASE_URI", unset = "")
  if (!nzchar(conn)) conn <- .or(cfg$postgres_uri, .or(cfg$database_uri, ""))
  if (identical(kind, "postgres") && !nzchar(conn)) {
    cli::cli_abort(c(
      "EOLAS_STORE is postgres but no connection URI was set.",
      "i" = "Set EOLAS_POSTGRES_URI (or postgres_uri in ~/.eolas/config.json).",
      "x" = "The official reader will not fall back to ~/.cache/eolas."
    ))
  }
  list(kind = kind, uri = if (nzchar(conn)) conn else NULL)
}

#' @export
eolas_official_store_kind <- function() {
  .eolas_resolve_store()$kind
}

.eolas_try_official_get <- function(name, start = NULL, end = NULL, limit = NULL) {
  resolved <- tryCatch(.eolas_resolve_store(), error = function(e) stop(e))
  if (!identical(resolved$kind, "postgres")) {
    return(NULL)
  }
  cli::cli_abort(c(
    "Postgres official-reader store is selected, but this table is not loaded in the official catalog.",
    "i" = "Load it with the official reader first. File-library get() is not used as a fallback."
  ))
}
