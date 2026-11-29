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
    paste0("eolas official reader copy \u2014 ", namespace, ".", table),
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

.eolas_official_schema <- function() {
  cfg_path <- path.expand("~/.eolas/config.json")
  cfg <- list()
  if (file.exists(cfg_path)) {
    cfg <- tryCatch(jsonlite::fromJSON(cfg_path, simplifyVector = FALSE), error = function(e) list())
  }
  .or(Sys.getenv("EOLAS_OFFICIAL_SCHEMA", unset = ""), .or(cfg$official_schema, "public"))
}

.eolas_parse_pg_uri <- function(uri) {
  if (is.null(uri) || !nzchar(uri)) {
    cli::cli_abort("Postgres URI is empty.")
  }
  rest <- sub("^postgres(?:ql)?://", "", uri, perl = TRUE)
  m <- regexec("^([^:@/]+)(?::([^@]*))?@([^:/?]+)(?::([0-9]+))?/([^?]+)", rest, perl = TRUE)
  p <- regmatches(rest, m)[[1]]
  if (length(p) < 6L) {
    cli::cli_abort("Could not parse Postgres URI.")
  }
  list(
    user = p[[2]],
    password = if (length(p) >= 3L && nzchar(p[[3]])) p[[3]] else NULL,
    host = p[[4]],
    port = if (length(p) >= 5L && nzchar(p[[5]])) as.integer(p[[5]]) else 5432L,
    dbname = sub("/$", "", p[[6]])
  )
}

.eolas_official_connect <- function(uri = NULL) {
  if (!requireNamespace("RPostgres", quietly = TRUE) || !requireNamespace("DBI", quietly = TRUE)) {
    cli::cli_abort(c(
      "The official Postgres reader needs RPostgres and DBI.",
      "i" = "Install them with install.packages(c(\"RPostgres\", \"DBI\"))."
    ))
  }
  if (is.null(uri) || !nzchar(uri)) {
    uri <- .eolas_resolve_store()$uri
  }
  parts <- .eolas_parse_pg_uri(uri)
  args <- list(
    drv = RPostgres::Postgres(),
    host = parts$host,
    port = parts$port,
    user = parts$user,
    dbname = parts$dbname
  )
  if (!is.null(parts$password)) args$password <- parts$password
  do.call(DBI::dbConnect, args)
}

.eolas_q <- function(conn, name) {
  as.character(DBI::dbQuoteIdentifier(conn, name))
}

.eolas_require_official_read <- function() {
  key <- tryCatch(eolas_key(), error = function(e) "")
  if (!nzchar(key)) {
    cli::cli_abort("official reader requires a live, organisation-bound Enterprise key.")
  }
  base_url <- EOLAS_BASE_URL
  fetch_json <- function(path) {
    req <- httr2::request(paste0(base_url, path)) |>
      httr2::req_headers("X-API-Key" = key) |>
      httr2::req_user_agent(.eolas_user_agent()) |>
      httr2::req_timeout(10) |>
      httr2::req_error(is_error = \(r) FALSE)
    eolas_http_perform(req)
  }
  resp <- tryCatch(fetch_json("/v1/me"), error = function(e) NULL)
  if (is.null(resp)) {
    cli::cli_abort("official reader requires a reachable /v1/me check or a still-valid cache.")
  }
  status <- httr2::resp_status(resp)
  if (status %in% c(401L, 402L, 403L) || (status >= 400L && status < 500L)) {
    cli::cli_abort("official reader entitlement failed ({status}).")
  }
  if (status != 200L) {
    cli::cli_abort("official reader requires a reachable /v1/me check or a still-valid cache.")
  }
  me <- httr2::resp_body_json(resp)
  .eolas_build_entitlement(me)
  allowlist <- character()
  al_resp <- tryCatch(fetch_json("/v1/official-reader/allowlist"), error = function(e) NULL)
  if (!is.null(al_resp) && httr2::resp_status(al_resp) == 200L) {
    payload <- httr2::resp_body_json(al_resp, simplifyVector = FALSE)
    datasets <- payload$datasets
    if (is.list(datasets)) {
      allowlist <- unique(unlist(lapply(datasets, function(row) {
        table <- row$table
        ns <- row$namespace
        out <- character()
        if (!is.null(table) && nzchar(table)) out <- c(out, table)
        if (!is.null(ns) && nzchar(ns) && !is.null(table) && nzchar(table)) {
          out <- c(out, paste(ns, table, sep = "."))
        }
        out
      })))
    }
  }
  list(
    org_id = me$org_id,
    plan = me$plan,
    subscription_status = me$subscription_status,
    allowlist = allowlist,
    me = me
  )
}

.eolas_ensure_catalog <- function(conn, schema) {
  sch <- .eolas_q(conn, schema)
  DBI::dbExecute(conn, paste0("CREATE SCHEMA IF NOT EXISTS ", sch))
  DBI::dbExecute(conn, paste0(
    "CREATE TABLE IF NOT EXISTS ", sch, ".eolas_official_reader_manifest (",
    "dataset_id text PRIMARY KEY, namespace text NOT NULL, table_name text NOT NULL, ",
    "physical_name text NOT NULL, org_id text NOT NULL, allowlist_version text, ",
    "licence text, attribution text, snapshot_id text, seq_floor bigint, seq_high bigint, ",
    "anchor_seq bigint, anchor_committed_at text, anchor_snapshot_id text, ",
    "schema_version integer NOT NULL DEFAULT 3, loaded_at timestamptz)"
  ))
  DBI::dbExecute(conn, paste0(
    "CREATE TABLE IF NOT EXISTS ", sch, ".eolas_official_reader_attributions (",
    "dataset_id text PRIMARY KEY, namespace text NOT NULL, table_name text NOT NULL, ",
    "org_id text NOT NULL, licence text, attribution text, allowlist_version text, ",
    "notice text, snapshot_id text, loaded_at timestamptz)"
  ))
}

.eolas_official_upsert_catalog <- function(conn, schema, namespace, table, physical, org_id,
                                           allowlist_row, snapshot_id = NULL,
                                           seq_floor = NULL, seq_high = NULL) {
  licence <- allowlist_row$licence
  attribution <- allowlist_row$attribution
  notice <- .eolas_compose_notice(namespace, table, licence, attribution, snapshot_id = snapshot_id,
                                  seq_floor = seq_floor, seq_high = seq_high)
  sch <- .eolas_q(conn, schema)
  DBI::dbExecute(
    conn,
    paste0(
      "INSERT INTO ", sch, ".eolas_official_reader_manifest (",
      "dataset_id, namespace, table_name, physical_name, org_id, allowlist_version, ",
      "licence, attribution, snapshot_id, schema_version, loaded_at) VALUES (",
      "$1,$2,$3,$4,$5,$6,$7,$8,$9,3,CURRENT_TIMESTAMP) ",
      "ON CONFLICT (dataset_id) DO UPDATE SET ",
      "namespace = EXCLUDED.namespace, table_name = EXCLUDED.table_name, ",
      "physical_name = EXCLUDED.physical_name, org_id = EXCLUDED.org_id, ",
      "allowlist_version = EXCLUDED.allowlist_version, licence = EXCLUDED.licence, ",
      "attribution = EXCLUDED.attribution, snapshot_id = EXCLUDED.snapshot_id, ",
      "schema_version = EXCLUDED.schema_version, loaded_at = EXCLUDED.loaded_at"
    ),
    params = list(table, namespace, table, physical, org_id,
                  .or(allowlist_row$allowlist_version, NA_character_),
                  licence, attribution, snapshot_id)
  )
  DBI::dbExecute(
    conn,
    paste0(
      "INSERT INTO ", sch, ".eolas_official_reader_attributions (",
      "dataset_id, namespace, table_name, org_id, licence, attribution, ",
      "allowlist_version, notice, snapshot_id, loaded_at) VALUES (",
      "$1,$2,$3,$4,$5,$6,$7,$8,$9,CURRENT_TIMESTAMP) ",
      "ON CONFLICT (dataset_id) DO UPDATE SET ",
      "namespace = EXCLUDED.namespace, table_name = EXCLUDED.table_name, ",
      "org_id = EXCLUDED.org_id, licence = EXCLUDED.licence, attribution = EXCLUDED.attribution, ",
      "allowlist_version = EXCLUDED.allowlist_version, notice = EXCLUDED.notice, ",
      "snapshot_id = EXCLUDED.snapshot_id, loaded_at = EXCLUDED.loaded_at"
    ),
    params = list(table, namespace, table, org_id, licence, attribution,
                  .or(allowlist_row$allowlist_version, NA_character_), notice, snapshot_id)
  )
}

#' Load a data frame into the official-reader Postgres catalog (snapshot replace).
#'
#' @export
eolas_official_load <- function(df, namespace, table, allowlist_row, org_id,
                                snapshot_id = NULL, uri = NULL, schema = NULL) {
  if (is.null(allowlist_row) || (!nzchar(.or(allowlist_row$licence, "")) && !nzchar(.or(allowlist_row$attribution, "")))) {
    cli::cli_abort("{namespace}.{table} has no credit row or is not on the official-reader allowlist.")
  }
  schema <- .or(schema, .eolas_official_schema())
  physical <- eolas_table_physical_name(namespace, table)
  if (physical %in% .OFFICIAL_RESERVED) {
    cli::cli_abort("physical name {physical} is reserved.")
  }
  conn <- .eolas_official_connect(uri)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  .eolas_ensure_catalog(conn, schema)
  stg <- paste0("eolas_stg_", substr(paste(sample(c(letters, 0:9), 16, replace = TRUE), collapse = ""), 1, 16))
  DBI::dbWithTransaction(conn, {
    DBI::dbExecute(
      conn,
      "SELECT pg_advisory_xact_lock(hashtextextended($1, 0))",
      params = list(paste(schema, namespace, table, sep = "."))
    )
    if (DBI::dbExistsTable(conn, DBI::Id(schema = schema, table = stg))) {
      DBI::dbRemoveTable(conn, DBI::Id(schema = schema, table = stg))
    }
    DBI::dbWriteTable(conn, DBI::Id(schema = schema, table = stg), df, row.names = FALSE)
    if (DBI::dbExistsTable(conn, DBI::Id(schema = schema, table = physical))) {
      DBI::dbRemoveTable(conn, DBI::Id(schema = schema, table = physical))
    }
    DBI::dbExecute(
      conn,
      paste0("ALTER TABLE ", .eolas_q(conn, schema), ".", .eolas_q(conn, stg),
             " RENAME TO ", .eolas_q(conn, physical))
    )
    .eolas_official_upsert_catalog(conn, schema, namespace, table, physical, org_id,
                                   allowlist_row, snapshot_id = snapshot_id)
  })
  invisible(physical)
}

.DATE_FILTER_CANDIDATES <- c("date", "time_frame", "open_date", "awarded_date", "start_date")

.eolas_official_read <- function(uri, name, start = NULL, end = NULL, limit = NULL, schema = "public",
                                 allowlist = NULL) {
  conn <- .eolas_official_connect(uri)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  sch <- .eolas_q(conn, schema)
  man <- DBI::dbGetQuery(
    conn,
    paste0("SELECT * FROM ", sch, ".eolas_official_reader_manifest ",
           "WHERE dataset_id = $1 OR table_name = $1"),
    params = list(as.character(name))
  )
  if (nrow(man) < 1L) {
    cli::cli_abort("{name} is not in the official catalog.")
  }
  man <- man[1, ]
  keys <- unique(c(man$dataset_id, man$table_name, paste(man$namespace, man$table_name, sep = ".")))
  if (!is.null(allowlist) && !any(keys %in% allowlist)) {
    cli::cli_abort("{name} is not on the official-reader allowlist.")
  }
  cols <- DBI::dbGetQuery(
    conn,
    "SELECT column_name FROM information_schema.columns WHERE table_schema = $1 AND table_name = $2 ORDER BY ordinal_position",
    params = list(schema, man$physical_name)
  )$column_name
  date_col <- intersect(.DATE_FILTER_CANDIDATES, cols)
  date_col <- if (length(date_col)) date_col[[1]] else NULL
  sql <- paste0("SELECT * FROM ", sch, ".", .eolas_q(conn, man$physical_name))
  params <- list()
  wheres <- character()
  if (!is.null(date_col) && !is.null(start)) {
    wheres <- c(wheres, paste0(.eolas_q(conn, date_col), " >= $", length(params) + 1L))
    params <- c(params, list(start))
  }
  if (!is.null(date_col) && !is.null(end)) {
    wheres <- c(wheres, paste0(.eolas_q(conn, date_col), " <= $", length(params) + 1L))
    params <- c(params, list(end))
  }
  if (length(wheres)) sql <- paste(sql, "WHERE", paste(wheres, collapse = " AND "))
  latest <- !is.null(date_col) && !is.null(limit) && is.null(start) && is.null(end)
  if (!is.null(date_col)) {
    sql <- paste(sql, "ORDER BY", .eolas_q(conn, date_col), if (latest) "DESC" else "ASC")
  }
  if (!is.null(limit)) {
    sql <- paste0(sql, " LIMIT $", length(params) + 1L)
    params <- c(params, list(as.integer(limit)))
  }
  if (length(params)) {
    df <- DBI::dbGetQuery(conn, sql, params = params)
  } else {
    df <- DBI::dbGetQuery(conn, sql)
  }
  if (latest && !is.null(date_col) && nrow(df) > 0L) {
    df <- df[rev(seq_len(nrow(df))), , drop = FALSE]
    rownames(df) <- NULL
  }
  df
}

.eolas_try_official_get <- function(name, start = NULL, end = NULL, limit = NULL) {
  resolved <- tryCatch(.eolas_resolve_store(), error = function(e) stop(e))
  if (!identical(resolved$kind, "postgres")) {
    return(NULL)
  }
  ctx <- .eolas_require_official_read()
  schema <- .eolas_official_schema()
  .eolas_official_read(
    resolved$uri, name, start = start, end = end, limit = limit,
    schema = schema, allowlist = ctx$allowlist
  )
}
