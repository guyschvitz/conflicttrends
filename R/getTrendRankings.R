#' Get Trend Rankings
#'
#' Ranks units across one or more trend metrics, within one or more grouping
#' scopes (e.g. a global ranking and a within-region ranking). The metric
#' columns are reshaped to long form and each requested ranking is computed as
#' integer ranks within the requested scope.
#'
#' Every ranking is computed within a time period and within a metric, so
#' \code{time.col} and the metric column are added to each ranking's grouping
#' automatically; \code{rank.specs} therefore only names the additional scope
#' that distinguishes the rankings.
#'
#' The time column is replaced in the output by \code{period_start},
#' \code{period_end} and \code{period_label}, where
#' \code{period_end = time + period - 1} for a period of \code{period.length}
#' \code{period.unit}s. \code{time.col} must therefore be a Date, and must be
#' listed in \code{id.vars}. The metric column is returned as a factor ordered
#' by \code{metric.cols}.
#'
#' @param input.df A data.frame or tibble of trend metrics in wide form (one
#'   column per metric), typically the output of \code{\link{getTrendMetrics}}.
#' @param id.vars Character. Identifier columns to carry through. Must include
#'   \code{time.col}. Not ranked.
#' @param time.col Character. Name of the (Date) time column. Default "month".
#' @param rank.specs Named list. One entry per output rank column; each value
#'   is the character vector of scope columns to rank within (time and metric
#'   are added automatically). E.g.
#'   \code{list(global_rank = "event_type", sub_region_rank = c("region", "event_type"))}.
#' @param metric.cols Character or NULL. Columns to rank, in the order they
#'   should appear as metric-factor levels. If NULL (default), taken as every
#'   column not in \code{id.vars} or \code{aux.vars}.
#' @param aux.vars Character. Extra non-ranked columns to carry through.
#'   Default none.
#' @param output.metric.col,output.value.col Character. Names for the
#'   metric-name and value columns produced by reshaping. Defaults "metric"
#'   and "value".
#' @param descending Logical. If TRUE (default), rank 1 is the highest value.
#' @param tie.method Character. How tied values are ranked. "min" (default)
#'   gives tied units the same rank and leaves a gap after them (competition
#'   ranking: 1, 1, 3). "dense" gives the same rank with no gap (1, 1, 2).
#'   "first" forces unique ranks, breaking ties by \code{tie.break} and then by
#'   \code{id.vars}; use where each rank must identify exactly one unit, such
#'   as a top-N table.
#' @param tie.break Character. Columns used to resolve ties, in order of
#'   priority (e.g. c("count", "value_prev")). Must be identifier or auxiliary
#'   columns, not metric columns. Only affects rank values under
#'   \code{tie.method = "first"}; under "min" and "dense" tied values receive
#'   equal ranks regardless. Default none.
#' @param tie.break.descending Logical. If TRUE (default), higher
#'   \code{tie.break} values rank better. Recycled to the length of
#'   \code{tie.break}.
#' @param latest.only Logical. If TRUE (default), restrict to the most recent
#'   \code{time.col} before ranking.
#' @param period.length Numeric. Number of \code{period.unit}s in a period.
#'   Default 1.
#' @param period.unit Character. Period unit (e.g. "month", "quarter").
#'   Default "month".
#' @return A tibble in long form: identifiers (with \code{time.col} replaced by
#'   \code{period_start}, \code{period_end}, \code{period_label}), auxiliary
#'   columns, the metric (ordered factor) and value columns, and one integer
#'   column per entry in \code{rank.specs}.
#' @seealso \code{\link{getTrendMetrics}} to compute the metrics ranked here,
#'   and \code{\link{getRankVector}} for the underlying ranking.
#' @export
#' @examples
#' \dontrun{
#' getTrendRankings(
#'   input.df = cet.event.trend.df,
#'   id.vars = c("iso3c", "country", "region", "month", "event_type"),
#'   aux.vars = c("count", "value_prev", "ref_center", "chg_vs_prev"),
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
    id.vars,
    time.col = "month",
    rank.specs,
    metric.cols = NULL,
    aux.vars = character(0),
    output.metric.col = "metric",
    output.value.col = "value",
    descending = TRUE,
    tie.method = c("min", "dense", "first"),
    tie.break = character(0),
    tie.break.descending = TRUE,
    latest.only = TRUE,
    period.length = 1,
    period.unit = "month"
) {

  tie.method <- match.arg(tie.method)

  # --- Validation: argument types ------------------------------------------
  # Type checks run before any argument is used to build column lists, so a
  # wrong type reports as a type error rather than a missing column.
  if (!is.data.frame(input.df) || nrow(input.df) == 0) {
    stop("Argument 'input.df' must be a non-empty data.frame.")
  }
  if (missing(id.vars) || !is.character(id.vars) || length(id.vars) < 1) {
    stop("Argument 'id.vars' must be a non-empty character vector.")
  }
  if (!time.col %in% id.vars) {
    stop("Argument 'id.vars' must include the time column '", time.col, "'.")
  }
  if (missing(rank.specs) || !is.list(rank.specs) ||
      is.null(names(rank.specs)) || any(names(rank.specs) == "")) {
    stop("Argument 'rank.specs' must be a named list of scope-column vectors.")
  }
  if (!time.col %in% names(input.df)) {
    stop("Time column '", time.col, "' not found in input data.")
  }
  if (!is.numeric(period.length) || length(period.length) != 1) {
    stop("Argument 'period.length' must be a single number.")
  }
  if (!is.character(period.unit) || length(period.unit) != 1) {
    stop("Argument 'period.unit' must be a single character string.")
  }
  if (!is.character(tie.break)) {
    stop("Argument 'tie.break' must be a character vector, got ",
         class(tie.break)[1])
  }
  if (!is.logical(tie.break.descending) || length(tie.break.descending) < 1) {
    stop("Argument 'tie.break.descending' must be a non-empty logical vector.")
  }
  if (length(tie.break) > 0 &&
      !length(tie.break.descending) %in% c(1, length(tie.break))) {
    stop("Argument 'tie.break.descending' must be length 1 or length(tie.break) (",
         length(tie.break), "), got ", length(tie.break.descending))
  }

  # Metric columns: everything not identifying or auxiliary, unless given
  if (is.null(metric.cols)) {
    metric.cols <- setdiff(names(input.df), c(id.vars, aux.vars))
  }
  if (length(metric.cols) < 1) {
    stop("No metric columns to rank; check 'id.vars', 'aux.vars', 'metric.cols'.")
  }

  # --- Validation: columns --------------------------------------------------
  needed.cols.vec <- unique(c(id.vars, aux.vars, metric.cols, time.col,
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
    c(id.vars, aux.vars, output.metric.col, output.value.col)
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
         ". Carry them in 'aux.vars' instead.")
  }

  if (tie.method != "first" && length(tie.break) > 0) {
    message("Argument 'tie.break' has no effect on rank values when ",
            "tie.method = '", tie.method, "'; tied values receive equal ranks ",
            "by construction. It still sets the output row order.")
  }

  # --- Optionally restrict to the most recent period ------------------------
  work.df <- input.df
  if (latest.only) {
    work.df <- work.df |>
      dplyr::filter(.data[[time.col]] == max(.data[[time.col]], na.rm = TRUE))
  }

  # --- Long format: one row per identifier per metric -----------------------
  long.df <- work.df |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(metric.cols),
      names_to = output.metric.col,
      values_to = output.value.col
    )

  # --- Deterministic row order ----------------------------------------------
  # Applied under every tie method, so output row order does not depend on
  # tie.method or on the order the input happened to arrive in. Under "first"
  # this order is what breaks ties, since dplyr::row_number() resolves equal
  # values by appearance. Remaining id.vars act as a final key: arbitrary, but
  # stable across monthly updates, which row order is not.
  tie.break.descending.vec <- rep_len(tie.break.descending, length(tie.break))

  tie.break.ls <- purrr::map2(
    .x = tie.break,
    .y = tie.break.descending.vec,
    .f = function(col.nm, desc.flag) {
      if (desc.flag) {
        key.vec <- dplyr::desc(long.df[[col.nm]])
      } else {
        key.vec <- long.df[[col.nm]]
      }
      return(key.vec)
    }
  )

  final.key.vec <- setdiff(id.vars, time.col)
  final.key.ls  <- purrr::map(
    .x = final.key.vec,
    .f = function(col.nm) {
      key.vec <- long.df[[col.nm]]
      return(key.vec)
    }
  )

  order.key.ls <- c(tie.break.ls, final.key.ls)
  if (length(order.key.ls) > 0) {
    long.df <- long.df[do.call(order, order.key.ls), ]
  } else if (tie.method == "first") {
    warning("No 'tie.break' columns and no non-time 'id.vars' available: ties ",
            "under tie.method = 'first' will be broken by input row order, ",
            "which is not stable across updates.")
  }

  # --- Rankings: integer ranks within each requested scope ------------------
  # time.col and the metric column are added to every grouping automatically.
  # The rank is written to a fixed temporary column and then renamed, rather
  # than using dplyr's glue-style "{rank.nm}" := syntax. That syntax needs
  # rlang's `:=`, which would collide with data.table's `:=` in this package's
  # namespace (see the package-level documentation).
  for (rank.nm in names(rank.specs)) {
    group.vars.vec <- unique(
      c(rank.specs[[rank.nm]], time.col, output.metric.col)
    )
    long.df <- long.df |>
      dplyr::mutate(
        rank_value = getRankVector(
          x          = .data[[output.value.col]],
          tie.method = tie.method,
          descending = descending
        ),
        .by = dplyr::all_of(group.vars.vec)
      )
    names(long.df)[names(long.df) == "rank_value"] <- rank.nm
  }

  # --- Metric ordering follows the order of metric.cols ---------------------
  long.df[[output.metric.col]] <- factor(
    long.df[[output.metric.col]],
    levels = metric.cols
  )

  # --- Period span and label (replaces the time column in the output) -------
  # period_label is built inline: "Mon YYYY" for a single-month period,
  # "Mon YYYY - Mon YYYY" when the span crosses months.
  period.span <- lubridate::period(period.length, period.unit)
  long.df <- long.df |>
    dplyr::mutate(
      period_start = .data[[time.col]],
      period_end = .data[[time.col]] + period.span - 1,
      period_label = dplyr::if_else(
        format(period_start, "%Y-%m") == format(period_end, "%Y-%m"),
        format(period_start, "%b %Y"),
        paste0(format(period_start, "%b %Y"), " - ", format(period_end, "%b %Y"))
      )
    )
  time.block.vec <- c("period_start", "period_end", "period_label")

  # --- Column order: ids (time replaced by period block), aux, metric, value, ranks
  time.pos <- match(time.col, id.vars)
  id.block.vec <- append(id.vars[-time.pos], time.block.vec, after = time.pos - 1)
  select.cols.vec <- c(id.block.vec, aux.vars, output.metric.col,
                       output.value.col, names(rank.specs))

  out.df <- long.df |>
    dplyr::select(dplyr::all_of(select.cols.vec)) |>
    tibble::as_tibble()
  return(out.df)
}
