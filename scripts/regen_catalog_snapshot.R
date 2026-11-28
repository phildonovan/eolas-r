#!/usr/bin/env Rscript
# Regenerate (or verify) inst/catalog_snapshot.json from the live public catalogue.
#
#   Rscript scripts/regen_catalog_snapshot.R           # rewrite the snapshot
#   Rscript scripts/regen_catalog_snapshot.R --check   # exit 1 if it is out of date
#
# No API key is needed: GET /v1/datasets is public. EOLAS_BASE_URL overrides the host.
# Run this before every release (the pre-release and release-tag workflows run --check).

args <- commandArgs(trailingOnly = TRUE)
check <- "--check" %in% args
base <- Sys.getenv("EOLAS_BASE_URL", unset = "https://api.eolas.nz")
snap <- file.path("inst", "catalog_snapshot.json")

resp <- httr2::request(paste0(base, "/v1/datasets")) |>
  httr2::req_user_agent("eolas-r-catalog-snapshot/1.0 (+https://eolas.nz)") |>
  httr2::req_timeout(60) |>
  httr2::req_retry(max_tries = 3) |>
  httr2::req_perform()
live <- httr2::resp_body_json(resp, simplifyVector = FALSE)
live_names <- sort(unique(vapply(live, function(d) d$name, character(1))), method = "radix") # C-locale order
if (length(live_names) < 1000L) {
  stop("Live catalogue returned only ", length(live_names), " names; refusing to use it.")
}

old <- jsonlite::fromJSON(snap)
added <- setdiff(live_names, old$names)
removed <- setdiff(old$names, live_names)
cat(sprintf(
  "Snapshot %s: %d names. Live: %d names. Added: %d. Removed: %d.\n",
  old$snapshot_date, length(old$names), length(live_names), length(added), length(removed)
))
if (length(added)) cat("  Added:", paste(added, collapse = ", "), "\n")
if (length(removed)) cat("  Removed:", paste(removed, collapse = ", "), "\n")

if (check) {
  if (length(added) || length(removed)) {
    cat("FAILED: inst/catalog_snapshot.json is out of date. Run `Rscript scripts/regen_catalog_snapshot.R`, commit, then release.\n")
    quit(status = 1)
  }
  cat("Catalogue snapshot is current.\n")
  quit(status = 0)
}

lines <- c(
  "{",
  sprintf('  "snapshot_date": "%s",', format(Sys.Date(), "%Y-%m-%d")),
  sprintf('  "count": %d,', length(live_names)),
  '  "names": [',
  paste0("    ", vapply(live_names, jsonlite::toJSON, character(1), auto_unbox = TRUE),
         c(rep(",", length(live_names) - 1L), "")),
  "  ]",
  "}"
)
writeLines(lines, snap)
cat("Wrote", snap, "\n")
