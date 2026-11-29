skip_if(Sys.getenv("EOLAS_TEST_PG_URL") == "", "EOLAS_TEST_PG_URL is not set (throwaway local Postgres only)")
skip_if_not_installed("DBI")
skip_if_not_installed("RPostgres")

.test_schema <- function() {
  paste0("or_r_", paste(sample(c(letters, 0:9), 10, replace = TRUE), collapse = ""))
}

.cleanup <- function(schema) {
  uri <- Sys.getenv("EOLAS_TEST_PG_URL")
  conn <- .eolas_official_connect(uri)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbExecute(conn, paste0("DROP SCHEMA IF EXISTS ", DBI::dbQuoteIdentifier(conn, schema), " CASCADE"))
}

test_that("R snapshot load, catalog, advisory read, and start/end/limit pushdown", {
  uri <- Sys.getenv("EOLAS_TEST_PG_URL")
  schema <- .test_schema()
  on.exit(.cleanup(schema), add = TRUE)
  df <- data.frame(
    date = as.Date(c("2019-01-01", "2020-01-01", "2021-01-01", "2022-01-01")),
    period = c("2019Q1", "2020Q1", "2021Q1", "2022Q1"),
    value = c(100, 102.5, 105, 108.25),
    stringsAsFactors = FALSE
  )
  eolas_official_load(
    df,
    namespace = "stats_nz",
    table = "nz_cpi",
    allowlist_row = list(
      licence = "CC-BY 4.0",
      attribution = "Stats NZ",
      allowlist_version = "2026-11-29"
    ),
    org_id = "org-1",
    snapshot_id = "snap-42",
    uri = uri,
    schema = schema
  )
  withr::with_envvar(
    c(
      EOLAS_STORE = "postgres",
      EOLAS_POSTGRES_URI = uri,
      EOLAS_OFFICIAL_SCHEMA = schema
    ),
    {
      local_mocked_bindings(
        .eolas_require_official_read = function(...) {
          list(org_id = "org-1", plan = "enterprise", subscription_status = "active",
               allowlist = c("nz_cpi"))
        }
      )
      all_rows <- eolas_get("nz_cpi")
      expect_equal(as.character(all_rows$period), c("2019Q1", "2020Q1", "2021Q1", "2022Q1"))
      bounded <- eolas_get("nz_cpi", start = "2020-01-01", end = "2021-12-31")
      expect_equal(as.character(bounded$period), c("2020Q1", "2021Q1"))
      latest <- eolas_get("nz_cpi", limit = 2)
      expect_equal(as.character(latest$period), c("2021Q1", "2022Q1"))
    }
  )
})

test_that("R get refuses a table that is not on the cached allowlist", {
  uri <- Sys.getenv("EOLAS_TEST_PG_URL")
  schema <- .test_schema()
  on.exit(.cleanup(schema), add = TRUE)
  df <- data.frame(date = as.Date("2020-01-01"), value = 1, stringsAsFactors = FALSE)
  eolas_official_load(
    df, namespace = "stats_nz", table = "nz_cpi",
    allowlist_row = list(licence = "CC-BY 4.0", attribution = "Stats NZ"),
    org_id = "org-1", snapshot_id = "s", uri = uri, schema = schema
  )
  withr::with_envvar(
    c(EOLAS_STORE = "postgres", EOLAS_POSTGRES_URI = uri, EOLAS_OFFICIAL_SCHEMA = schema),
    {
      local_mocked_bindings(
        .eolas_require_official_read = function(...) {
          list(org_id = "org-1", plan = "enterprise", subscription_status = "active",
               allowlist = c("other_table"))
        }
      )
      expect_error(eolas_get("nz_cpi"), "not on the official-reader allowlist|not in the official catalog")
    }
  )
})

test_that("mapped physical names are resolved through the manifest", {
  uri <- Sys.getenv("EOLAS_TEST_PG_URL")
  schema <- .test_schema()
  on.exit(.cleanup(schema), add = TRUE)
  long <- "acc_climbing_related_claims_lodged_between_1_january_2018_and_31_december_2022"
  df <- data.frame(id = c(1, 2), n = c(10, 20), stringsAsFactors = FALSE)
  eolas_official_load(
    df, namespace = "acc", table = long,
    allowlist_row = list(licence = "CC-BY 4.0", attribution = "ACC"),
    org_id = "org-1", snapshot_id = "s1", uri = uri, schema = schema
  )
  withr::with_envvar(
    c(EOLAS_STORE = "postgres", EOLAS_POSTGRES_URI = uri, EOLAS_OFFICIAL_SCHEMA = schema),
    {
      local_mocked_bindings(
        .eolas_require_official_read = function(...) {
          list(org_id = "org-1", plan = "enterprise", subscription_status = "active",
               allowlist = long)
        }
      )
      got <- eolas_get(long)
      expect_equal(got$n, c(10, 20))
    }
  )
})
