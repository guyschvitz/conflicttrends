#' Get Trend Rankings
#'
#' Ranks units across one or more trend metrics, within one or more grouping
#' scopes (e.g. a global ranking and a within-region ranking). The metric
#' columns are reshaped to long form and each requested ranking is computed as
#' integer ranks within the requested scope.
#'
#' Every ranking is computed within a time period and within a metric, so the
#' \code{time.cols} and the metric column are added to each ranking's grouping
#' automatically; \code{rank.specs} therefore only names the additional scope
#' that distinguishes the rankings. If \code{rank.specs = NULL}, a single
#' ungrouped ranking column named \code{rank} is produced (ranking within each
#' period and metric, with no further scope).
#'
#' Period columns are expected to already be present (produced upstream) and
#' are passed via \code{time.cols}; they are carried through unchanged. The
#' metric column is returned as a factor ordered by \code{metric.cols}.
#'
#' @param input.df A data.frame or tibble of trend metrics in wide form (one
#'   column per metric), typically the output of \code{\link{getTrendMetrics}}.
#' @param id.cols Character. Identifier columns to carry through (not time,
#'   not ranked). Also used as the final tie-breaking key under
#'   \code{tie.method = "first"}.
#' @param time.cols Character. One or more time columns (e.g. "month", or
#'   c("period_start", "period_end")). Carried through, added to every
#'   ranking's grouping, and used by \code{latest.only} (which filters on the
#'   last of these columns).
#' @param rank.specs Named list or NULL. One entry per output rank column; each
#'   value is the character vector of scope columns to rank within (time and
#'   metric are added automatically). If NULL (default), a single \code{rank}
#'   column is produced with no additional scope. E.g.
#'   \code{list(global_rank = "event_type", sub_region_rank = c("region", "event_type"))}.
#' @param metric.cols Character or NULL. Columns to rank, in the order they
#'   should appear as metric-factor levels. If NULL (default), taken as every
#'   column not in \code{id.cols}, \code{time.cols}, or \code{aux.cols}.
#' @param aux.cols Character. Extra non-ranked columns to carry through.
#'   Default none.
#' @param metric.name.to,metric.value.to Character. Names for the metric-name
#'   and value columns produced by reshaping. Defaults "metric" and "value".
#' @param descending Logical. If TRUE (default), rank 1 is the highest value.
#' @param tie.method Character. How tied values are ranked. "min" (default)
#'   gives tied units the same rank and leaves a gap after them (competition
#'   ranking: 1, 1, 3). "dense" gives the same rank with no gap (1, 1, 2).
#'   "first" forces unique ranks, breaking ties by \code{tie.break} and then by
#'   \code{id.cols}; use where each rank must identify exactly one unit, such
#'   as a top-N table.
#' @param tie.break Character. Columns used to resolve ties, in order of
#'   priority (e.g. c("count", "value_prev")). Must be identifier or auxiliary
#'   columns, not metric columns. Only affects rank values under
#'   \code{tie.method = "first"}; under "min" and "dense" tied values receive
#'   equal ranks regardless. Default none.
#' @param tie.break.desc Logical. If TRUE (default), higher \code{tie.break}
#'   values rank better. Recycled to the length of \code{tie.break}.
#' @param latest.only Logical. If TRUE (default), restrict to the most recent
#'   period (the maximum of the last of \code{time.cols}) before ranking.
#' @return A tibble in long form: identifiers, time columns, auxiliary columns,
#'   the metric (ordered factor) and value columns, and one integer column per
#'   entry in \code{rank.specs} (or a single \code{rank} column when
#'   \code{rank.specs = NULL}).
#' @seealso \code{\link{getTrendMetrics}} to compute the metrics ranked here,
#'   and \code{\link{getRankVector}} for the underlying ranking.
#' @export
#' @examples
#' \dontrun{
#' getTrendRankings(
#'   input.df = cet.event.trend.df,
#'   id.cols = c("iso3c", "country", "region", "event_type"),
#'   time.cols = c("period_start", "period_end"),
#'   aux.cols = c("count", "value_prev", "ref_center", "chg_vs_prev"),
#'   metric.cols = c("level", "chg_vs_ref", "anomaly"),
#'   tie.method = "first",
#'   tie.break = c("count", "value_prev"),
#'   rank.specs = list(
#'     global_rank = "event_type",
#'     sub_region_rank = c("region", "event_type")
#'   )
#' )
#' }
getTrendRankings <- function(
    input.df,
    id.cols,
    time.cols = "month",
    rank.specs = NULL,
    metric.cols = NULL,
    aux.cols = character(0),
    metric.name.to = "metric",
    metric.value.to = "value",
    descending = TRUE,
    tie.method = c("min", "dense", "first"),
    tie.break = character(0),
    tie.break.desc = TRUE,
    latest.only = TRUE
) {

  tie.method <- match.arg(tie.method)

  # NULL rank.specs: a single ungrouped ranking (within time and metric only)
  if (is.null(rank.specs)) {
    rank.specs <- list(rank = character(0))
  }

  # --- Validation: argument types ------------------------------------------
  # Type checks run before any argument is used to build column lists, so a
  # wrong type reports as a type error rather than a missing column.
  if (!is.data.frame(input.df) || nrow(input.df) == 0) {
    stop("Argument 'input.df' must be a non-empty data.frame.")
  }
  if (missing(id.cols) || !is.character(id.cols) || length(id.cols) < 1) {
    stop("Argument 'id.cols' must be a non-empty character vector.")
  }
  if (!is.character(time.cols) || length(time.cols) < 1) {
    stop("Argument 'time.cols' must be a non-empty character vector.")
  }
  if (!is.list(rank.specs) || is.null(names(rank.specs)) ||
      any(names(rank.specs) == "")) {
    stop("Argument 'rank.specs' must be NULL or a named list of scope-column ",
         "vectors.")
  }
  if (!is.character(tie.break)) {
    stop("Argument 'tie.break' must be a character vector, got ",
         class(tie.break)[1])
  }
  if (!is.logical(tie.break.desc) || length(tie.break.desc) < 1) {
    stop("Argument 'tie.break.desc' must be a non-empty logical vector.")
  }
  if (length(tie.break) > 0 &&
      !length(tie.break.desc) %in% c(1, length(tie.break))) {
    stop("Argument 'tie.break.desc' must be length 1 or length(tie.break) (",
         length(tie.break), "), got ", length(tie.break.desc))
  }

  # Metric columns: everything not identifying, time, or auxiliary, unless given
  if (is.null(metric.cols)) {
    metric.cols <- setdiff(names(input.df), c(id.cols, time.cols, aux.cols))
  }
  if (length(metric.cols) < 1) {
    stop("No metric columns to rank; check 'id.cols', 'time.cols', ",
         "'aux.cols', 'metric.cols'.")
  }

  # --- Validation: columns --------------------------------------------------
  needed.cols.vec <- unique(c(id.cols, time.cols, aux.cols, metric.cols,
                              tie.break, unlist(rank.specs, use.names = FALSE)))
  missing.cols.vec <- setdiff(needed.cols.vec, names(input.df))
  if (length(missing.cols.vec) > 0) {
    stop("Columns not found in input data: ",
         paste(missing.cols.vec, collapse = ", "))
  }
  non.numeric.vec <- metric.cols[
    !vapply(input.df[metric.cols], is.numeric, logical(1))
  ]
  if (length(non.numeric.vec) > 0) {
    stop("Metric columns must be numeric; non-numeric: ",
         paste(non.numeric.vec, collapse = ", "))
  }

  # Output rank names must not collide with columns carried through, or the
  # final select would return the wrong column under a rank's name.
  rank.clash.vec <- intersect(
    names(rank.specs),
    c(id.cols, time.cols, aux.cols, metric.name.to, metric.value.to)
  )
  if (length(rank.clash.vec) > 0) {
    stop("Names in 'rank.specs' collide with carried-through columns: ",
         paste(rank.clash.vec, collapse = ", "))
  }

  # Metric columns are consumed by the reshape, so they cannot also serve as
  # tie-breakers. Caught here rather than as an obscure ordering failure later.
  tie.break.clash.vec <- intersect(tie.break, metric.cols)
  if (length(tie.break.clash.vec) > 0) {
    stop("Argument 'tie.break' cannot name metric columns (these are reshaped ",
         "away before ranking): ", paste(tie.break.clash.vec, collapse = ", "),
         ". Carry them in 'aux.cols' instead.")
  }

  if (tie.method != "first" && length(tie.break) > 0) {
    message("Argument 'tie.break' has no effect on rank values when ",
            "tie.method = '", tie.method, "'; tied values receive equal ranks ",
            "by construction. It still sets the output row order.")
  }

  # --- Optionally restrict to the most recent period ------------------------
  # Filtered on the last of time.cols (e.g. period_end when two are given).
  work.df <- input.df
  if (latest.only) {
    time.filter.col <- time.cols[length(time.cols)]
    work.df <- work.df |>
      dplyr::filter(
        .data[[time.filter.col]] == max(.data[[time.filter.col]], na.rm = TRUE)
      )
  }

  # --- Long format: one row per identifier per metric -----------------------
  long.df <- work.df |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(metric.cols),
      names_to = metric.name.to,
      values_to = metric.value.to
    )

  # --- Deterministic row order ----------------------------------------------
  # Applied under every tie method, so output row order does not depend on
  # tie.method or on the order the input happened to arrive in. Under "first"
  # this order is what breaks ties, since dplyr::row_number() resolves equal
  # values by appearance. id.cols act as the final key: arbitrary, but stable
  # across periodic updates, which row order is not.
  tie.break.desc.vec <- rep_len(tie.break.desc, length(tie.break))

  tie.break.ls <- purrr::map2(
    .x = tie.break,
    .y = tie.break.desc.vec,
    .f = function(col.nm, desc.flag) {
      if (desc.flag) {
        key.vec <- dplyr::desc(long.df[[col.nm]])
      } else {
        key.vec <- long.df[[col.nm]]
      }
      return(key.vec)
    }
  )

  final.key.ls <- purrr::map(
    .x = id.cols,
    .f = function(col.nm) {
      key.vec <- long.df[[col.nm]]
      return(key.vec)
    }
  )

  order.key.ls <- c(tie.break.ls, final.key.ls)
  long.df <- long.df[do.call(order, order.key.ls), ]

  # --- Rankings: integer ranks within each requested scope ------------------
  # time.cols and the metric column are added to every grouping automatically.
  # The rank is written to a fixed temporary column and then renamed, rather
  # than using dplyr's glue-style "{rank.nm}" := syntax. That syntax needs
  # rlang's `:=`, which would collide with data.table's `:=` in this package's
  # namespace (see the package-level documentation).
  for (rank.nm in names(rank.specs)) {
    group.vars.vec <- unique(
      c(rank.specs[[rank.nm]], time.cols, metric.name.to)
    )
    long.df <- long.df |>
      dplyr::mutate(
        rank_value = getRankVector(
          x          = .data[[metric.value.to]],
          tie.method = tie.method,
          descending = descending
        ),
        .by = dplyr::all_of(group.vars.vec)
      )
    names(long.df)[names(long.df) == "rank_value"] <- rank.nm
  }

  # --- Metric ordering follows the order of metric.cols ---------------------
  long.df[[metric.name.to]] <- factor(
    long.df[[metric.name.to]],
    levels = metric.cols
  )

  # --- Column order ---------------------------------------------------------
  select.cols.vec <- unique(c(id.cols, time.cols, aux.cols, metric.name.to,
                              metric.value.to, names(rank.specs)))

  out.df <- long.df |>
    dplyr::select(dplyr::all_of(select.cols.vec)) |>
    tibble::as_tibble()
  return(out.df)
}
