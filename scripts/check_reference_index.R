#!/usr/bin/env Rscript
# Fail when an exported function is missing from the pkgdown reference index.
exports <- sub("^export\\((.*)\\)$", "\\1", grep("^export\\(", readLines("NAMESPACE"), value = TRUE))
index <- readLines("_pkgdown.yml")
listed <- trimws(sub("^\\s*-\\s*", "", grep("^\\s{6}-\\s", index, value = TRUE)))
missing <- setdiff(exports, listed)
unknown <- setdiff(listed, exports)
if (length(missing) || length(unknown)) {
  if (length(missing)) cat("Exported but not in _pkgdown.yml:", paste(missing, collapse = ", "), "\n")
  if (length(unknown)) cat("In _pkgdown.yml but not exported:", paste(unknown, collapse = ", "), "\n")
  quit(status = 1)
}
cat(sprintf("Reference index OK (%d exports listed).\n", length(exports)))
