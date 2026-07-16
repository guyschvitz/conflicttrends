#' conflicttrends: Trend Metrics and Rankings for Conflict Monitoring Panels
#'
#' Provides \code{\link{getTrendMetrics}} to compute level, change and
#' standardised anomaly scores for a unit-time panel, \code{\link{getRankVector}}
#' to convert values to integer ranks, and \code{\link{getTrendRankings}} to
#' rank units across metrics within configurable grouping scopes.
#'
#' The package is data.table-aware: \code{@import data.table} below makes
#' \code{:=}, \code{.SD} and the \code{froll} functions available internally and
#' registers the package as data.table-aware, so \code{[.data.table} dispatches
#' correctly. Note that rlang's \code{:=} is deliberately NOT imported, as it
#' would collide with data.table's; the glue-style column naming that would
#' require it is avoided in favour of assign-then-rename.
#'
#' @keywords internal
#' @import data.table
#' @importFrom rlang .data
"_PACKAGE"

# Bare column names created and consumed inside data.table and tidyverse
# non-standard evaluation. Registered here so R CMD check does not report them
# as undefined global variables.
utils::globalVariables(c(
  # created by getTrendMetrics
  "value_prev", "n_full", "n_ref", "ref_center", "anomaly_center",
  "anomaly_spread_raw", "roll_sum", "roll_sumsq", "n_div", "spread",
  "level", "anomaly", "chg_vs_ref", "chg_vs_prev",
  # created by getTrendRankings
  "period_start", "period_end", "period_label", "rank_value"
))
