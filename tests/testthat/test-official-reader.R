test_that("physical names match the Python / spec mapping", {
  expect_equal(eolas_table_physical_name("linz", "nz_cpi"), "nz_cpi")
  expect_equal(
    eolas_table_physical_name(
      "acc",
      "acc_climbing_related_claims_lodged_between_1_january_2018_and_31_december_2022"
    ),
    "acc_climbing_related_claims_lodged_between_1_january_2_ab951271"
  )
})

test_that("NOTICE credits and change statements follow the template", {
  loaded <- as.POSIXct("2026-11-29 09:00:00", tz = "UTC")
  feed <- .eolas_compose_notice(
    "linz", "nz_building_outlines_changes",
    "CC-BY 4.0", "Toitū Te Whenua Land Information New Zealand (LINZ)",
    source_url = "https://data.linz.govt.nz/",
    last_refreshed_at = "2026-11-01T00:00:00Z",
    seq_floor = 1, seq_high = 10, loaded_at = loaded
  )
  expect_match(feed, "Contains data sourced from the LINZ Data Service", fixed = TRUE)
  expect_match(feed, "https://creativecommons.org/licenses/by/4.0/", fixed = TRUE)
  expect_match(feed, "_eolas_seq", fixed = TRUE)

  titles <- .eolas_compose_notice(
    "linz", "nz_property_titles",
    "CC-BY 4.0", "Toitū Te Whenua Land Information New Zealand (LINZ)",
    current_state_filter = "is_current = true", snapshot_id = "abc", loaded_at = loaded
  )
  expect_match(titles, "eolas keeps version history (SCD2 columns).", fixed = TRUE)

  nc <- .eolas_compose_notice(
    "linz", "nz_coastline_mean_high_water", "CC BY-NC 4.0",
    "Toitū Te Whenua Land Information New Zealand (LINZ)", loaded_at = loaded
  )
  expect_match(nc, "https://creativecommons.org/licenses/by-nc/4.0/", fixed = TRUE)
  expect_false(grepl("Redistribution permitted under the licence above", nc, fixed = TRUE))

  nd <- .eolas_compose_notice(
    "acc", "acc_acl_injuries", "CC BY-ND 3.0 NZ", "ACC", loaded_at = loaded
  )
  expect_match(nd, "No changes (copied exactly).", fixed = TRUE)

  rbnz_lic <- paste0(
    "\u00a9 Reserve Bank of New Zealand. Reproduced under the Reserve Bank's terms of use: ",
    "the Reserve Bank of New Zealand is acknowledged as source and copyright owner, ",
    "the material is reproduced accurately, and third-party material is excluded."
  )
  expect_false(.eolas_is_nd_licence(rbnz_lic))
  rbnz <- .eolas_compose_notice(
    "rbnz", "rbnz_m1_prices_longrun", rbnz_lic,
    "Reserve Bank of New Zealand (underlying series: Stats NZ)",
    source_url = "https://www.rbnz.govt.nz/", last_refreshed_at = "2026-10-01",
    loaded_at = loaded
  )
  expect_false(grepl("creativecommons.org", rbnz, fixed = TRUE))

  stats <- .eolas_compose_notice(
    "stats_nz", "nz_cpi", "CC-BY 4.0", "Stats NZ",
    source_url = "https://www.stats.govt.nz/", last_refreshed_at = "2026-11-01",
    loaded_at = loaded
  )
  expect_match(stats, "Source URL: https://www.stats.govt.nz/", fixed = TRUE)
  expect_match(stats, "Data as of: 2026-11-01", fixed = TRUE)
})

test_that("wall-clock entitlement is fail-closed", {
  now <- as.POSIXct("2026-11-29 08:00:00", tz = "UTC")
  entry <- list(
    checked_at = "2026-11-29T08:00:00Z",
    cache_until = "2026-11-29T12:00:00Z"
  )
  expect_true(.eolas_entitlement_valid_wall(entry, now + 3 * 3600))
  expect_false(.eolas_entitlement_valid_wall(entry, now + 4 * 3600))
  expect_false(.eolas_entitlement_valid_wall(entry, now - 60))

  me <- list(
    plan = "enterprise", org_id = "42", subscription_status = "active",
    checked_at = "2026-11-29T08:00:00Z", cache_until = "2026-11-29T12:00:00Z"
  )
  expect_silent(.eolas_build_entitlement(me, http_date = now, wall_now = now))
  me$plan <- "pro"
  expect_error(.eolas_build_entitlement(me, http_date = now, wall_now = now), "Enterprise")
})

test_that("postgres store without a URI fails clearly and does not fall back", {
  td <- tempfile(); dir.create(td)
  withr::with_envvar(
    c(EOLAS_STORE = "postgres", EOLAS_POSTGRES_URI = NA, EOLAS_DATABASE_URI = NA, HOME = td),
    {
      expect_error(.eolas_resolve_store(), "will not fall back")
    }
  )
})
