#' Freshness glossary
#'
#' The API uses several words for "how recent is this". They are not the
#' same thing. [eolas_info()] returns them, and [eolas_meta()] does too when
#' a fetch attached metadata.
#'
#' @section Terms:
#' \describe{
#'   \item{`last_refreshed_at`}{When eolas last wrote the table (ISO-8601).
#'     It moves when the pipeline loads data, not when the newest observation
#'     was measured.}
#'   \item{`data_max_date`}{The latest observation: the most recent data-point
#'     date in the table (`YYYY-MM-DD`). A table refreshed yesterday can still
#'     end years earlier. Missing when the table has no date to summarise.}
#'   \item{`refresh_cadence`}{How often the **source** publishes
#'     (`daily`, `weekly`, `monthly`, and so on). Not the eolas pipeline
#'     schedule. That schedule is not a field.}
#'   \item{`observation_frequency`}{The time grain of the observations
#'     (`daily`, `monthly`, `quarterly`, ...). A quarterly series stays
#'     quarterly if the agency publishes it every month. `NULL` when the
#'     table is not a time series (a boundary layer, a register).}
#'   \item{bulk `freshness`}{The `freshness` query parameter on
#'     `GET /v1/bulk/{namespace}/{table}`, and the argument of the same name
#'     on [eolas_download_bulk()], [eolas_get_local()], and
#'     [eolas_sync_bulk()]. It chooses which snapshot **file** to download.
#'     It does not change how recent the rows are.
#'     `"monthly"` is the latest pre-built monthly file.
#'     `"current"` is the live snapshot (Pro and Enterprise).
#'     `"auto"` (the default) omits the parameter; the server redirects to
#'     the tier your plan receives. Free keys get HTTP 402 either way.
#'     Recency is `last_refreshed_at` and `data_max_date`.}
#' }
#'
#' @name eolas_freshness
#' @aliases eolas_freshness
NULL
