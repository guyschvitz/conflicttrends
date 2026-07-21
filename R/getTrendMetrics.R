#' Get Event Trend Metrics
#'
#' Computes a set of trend metrics for a unit-time panel: the current
#' \code{level}, its change versus a robust baseline centre
#' (\code{chg_vs_ref}), its change versus the preceding window
#' (\code{chg_vs_prev}), the baseline centre (\code{ref_center}), the
#' preceding value (\code{value_prev}), and a standardised change score
#' (\code{anomaly}). The anomaly expresses the current value as a number of a
#' unit's own typical fluctuations away from its recent baseline:
#'
#'   anomaly = (value - reference centre) / reference spread
#'
#' The reference centre and spread are computed over a trailing baseline
#' window that excludes the current observation (lagged by one period).
#' Robust statistics (median and MAD) are used by default; set
#' \code{robust = FALSE} for mean and standard deviation. The spread is
#' floored at \code{spread.floor} to avoid dividing by a near-zero value when
#' a unit's recent history is almost flat.
#'
#' For sparse panels (many zeros), set \code{nonzero.only = TRUE} to compute
#' the anomaly's centre and spread over non-zero baseline observations only,
#' so the score reflects "unusual given the unit is active". A unit needs at
#' least \code{min.obs} non-zero baseline observations, otherwise its anomaly
#' is NA. This filter affects the anomaly only: \code{ref_center} (and hence
#' \code{chg_vs_ref}) always uses all baseline observations.
#'
#' Minimum activity. If \code{min.value} is set, the anomaly is set to NA for
#' observations that are trivially quiet: those where BOTH the current value
#' and the baseline centre fall below \code{min.value}. This suppresses large
#' standardised scores that arise from tiny absolute movements in low-activity
#' units (the residual small-number effect that the MAD floor narrows but does
#' not remove), while preserving genuine emergences (current value clears the
#' threshold) and genuine de-escalations from a previously active baseline
#' (baseline centre clears it). Only the anomaly is affected; \code{level} and
#' the change columns, being absolute, are left intact. Default NULL (off).
#'
#' Aggregation (e.g. monthly to rolling quarterly) is a separate step and is
#' NOT handled here. Aggregate upstream and pass the aggregated series as
#' \code{value.col}. Because the current observation is excluded by a
#' one-period lag, a pre-aggregated rolling-window series will have its
#' current window overlap the baseline (and \code{value_prev}) by
#' window-length minus one periods; feed a non-overlapping panel if that
#' overlap is unwanted.
#'
#' \code{level}, \code{value_prev} and \code{chg_vs_prev} are available as
#' soon as their own lag exists; the baseline-dependent columns
#' (\code{ref_center}, \code{chg_vs_ref}, \code{anomaly}) are NA until a
#' complete baseline window is available.
#'
#' Implementation notes. Computation is done in data.table and the result is
#' returned as a tibble. The \code{robust = FALSE} path is fully vectorised
#' through \code{frollsum}. The \code{robust = TRUE} path uses
#' \code{frollapply} for the rolling median and MAD, the main cost on large
#' panels. Rolling-window sizes are passed positionally to the \code{froll}
#' functions to avoid the version-dependent n/N argument deprecation in
#' \code{frollapply}.
#'
#' @param input.df A data.frame (or data.table) in long unit-time format.
#'   The input is copied and never modified in place.
#' @param id.cols Character. Column(s) identifying each unit (series); metrics
#'   are computed independently within each combination of these columns.
#' @param time.cols Character. One or more columns used to order observations
#'   within each unit (e.g. "month", or c("period_start", "period_end")).
#' @param value.col Character. Name of the numeric value column, already
#'   aggregated upstream if aggregation is wanted.
#' @param baseline.window Integer. Number of preceding observations in the
#'   trailing baseline window.
#' @param robust Logical. TRUE (default) uses median and MAD; FALSE uses mean
#'   and standard deviation. FALSE is substantially faster on large panels.
#' @param spread.floor Numeric. Minimum reference spread, in value units.
#'   Must be > 0. Default 1.
#' @param nonzero.only Logical. If TRUE, compute the anomaly's centre and
#'   spread over non-zero baseline observations only. Default FALSE.
#' @param min.obs Integer. Minimum non-zero baseline observations required
#'   when \code{nonzero.only = TRUE}; below this the anomaly is NA. Default 6.
#' @param min.value Numeric or NULL. If set, the anomaly is NA wherever both
#'   the current value and the baseline centre are below this value (see
#'   Minimum activity). Default NULL (off).
#' @param include.aux Logical. If TRUE, also return auxiliary columns created
#'   during calculation (\code{spread}, \code{n_ref}, \code{n_full}, and raw
#'   intermediates). Default FALSE.
#' @return A tibble, ordered by unit and time, with the input columns plus
#'   \code{level}, \code{chg_vs_ref}, \code{chg_vs_prev}, \code{ref_center},
#'   \code{value_prev}, and \code{anomaly} (and the auxiliary columns when
#'   \code{include.aux = TRUE}).
#' @seealso \code{\link{getTrendRankings}} to rank units across these metrics.
#' @export
#' @examples
#' example.df <- data.frame(
#'   unit_id = rep(c("A", "B"), each = 12),
#'   period = rep(1:12, times = 2),
#'   events = c(2, 3, 2, 4, 3, 2, 3, 4, 2, 3, 2, 15,
#'              0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 5)
#' )
#' getTrendMetrics(
#'   input.df = example.df,
#'   id.cols = "unit_id",
#'   time.cols = "period",
#'   value.col = "events",
#'   baseline.window = 6L
#' )
getTrendMetrics <- function(
    input.df,
    id.cols = "unit_id",
    time.cols = "period",
    value.col = "events",
    baseline.window = 12L,
    robust = TRUE,
    spread.floor = 1,
    nonzero.only = FALSE,
    min.obs = 6L,
    min.value = NULL,
    include.aux = FALSE
) {

  # --- Input validation ---
  if (!is.data.frame(input.df) || nrow(input.df) == 0) {
    stop("Argument 'input.df' must be a non-empty data.frame.")
  }
  if (!is.character(id.cols) || length(id.cols) < 1) {
    stop("Argument 'id.cols' must be a non-empty character vector.")
  }
  if (!is.character(time.cols) || length(time.cols) < 1) {
    stop("Argument 'time.cols' must be a non-empty character vector.")
  }
  required.cols.vec <- c(id.cols, time.cols, value.col)
  missing.cols.vec <- setdiff(required.cols.vec, names(input.df))
  if (length(missing.cols.vec) > 0) {
    stop(
      "Input data is missing required column(s): ",
      paste(missing.cols.vec, collapse = ", ")
    )
  }
  if (!is.numeric(input.df[[value.col]])) {
    stop(
      "Column '", value.col, "' must be numeric, got ",
      class(input.df[[value.col]])[1]
    )
  }
  if (baseline.window < 2) {
    stop(
      "Argument 'baseline.window' must be at least 2, got ", baseline.window
    )
  }
  if (spread.floor <= 0) {
    stop("Argument 'spread.floor' must be > 0, got ", spread.floor)
  }
  if (!is.null(min.value) && (!is.numeric(min.value) || length(min.value) != 1)) {
    stop("Argument 'min.value' must be NULL or a single numeric value.")
  }
  if (nonzero.only && min.obs > baseline.window) {
    warning(
      "min.obs (", min.obs, ") exceeds baseline.window (", baseline.window,
      "); no unit can qualify and all anomaly values will be NA."
    )
  }

  # --- Copy to a data.table and order by unit, then time (never mutate input) ---
  dt <- data.table::copy(input.df)
  data.table::setDT(dt)
  data.table::setkeyv(dt, c(id.cols, time.cols))

  # Minimum usable observations: the non-zero gate when filtering, else 2
  min.usable <- if (nonzero.only) {min.obs} else {2L}

  # Preceding value (t-1). Also the series the baseline is rolled over, so
  # the baseline window excludes the current observation.
  dt[, value_prev := data.table::shift(.SD[[1L]], n = 1L, type = "lag"),
     by = c(id.cols), .SDcols = value.col]

  # --- Baseline counts ---
  # n_full: non-missing observations in the window (baseline completeness)
  dt[, n_full := data.table::frollsum(
    as.numeric(!is.na(value_prev)), baseline.window, align = "right"
  ), by = c(id.cols)]
  # n_ref: observations informing the anomaly (non-zero count when filtering)
  if (nonzero.only) {
    dt[, n_ref := data.table::frollsum(
      as.numeric(!is.na(value_prev) & value_prev != 0), baseline.window,
      align = "right"
    ), by = c(id.cols)]
  } else {
    dt[, n_ref := n_full]
  }

  if (robust) {
    # ---- Robust path: rolling median / MAD via frollapply ----
    # Reference centre over ALL baseline observations (chg_vs_ref)
    dt[, ref_center := data.table::frollapply(
      value_prev, baseline.window, align = "right",
      FUN = function(w) {
        v <- w[!is.na(w)]
        if (length(v) == 0L) {NA_real_} else {stats::median(v)}
      }
    ), by = c(id.cols)]

    if (nonzero.only) {
      # Anomaly centre and spread over non-zero observations only
      dt[, anomaly_center := data.table::frollapply(
        value_prev, baseline.window, align = "right",
        FUN = function(w) {
          v <- w[!is.na(w) & w != 0]
          if (length(v) == 0L) {NA_real_} else {stats::median(v)}
        }
      ), by = c(id.cols)]
      dt[, anomaly_spread_raw := data.table::frollapply(
        value_prev, baseline.window, align = "right",
        FUN = function(w) {
          v <- w[!is.na(w) & w != 0]
          if (length(v) == 0L) {NA_real_} else {stats::mad(v)}
        }
      ), by = c(id.cols)]
    } else {
      # Non-zero filter off: anomaly centre equals the reference centre
      dt[, anomaly_center := ref_center]
      dt[, anomaly_spread_raw := data.table::frollapply(
        value_prev, baseline.window, align = "right",
        FUN = function(w) {
          v <- w[!is.na(w)]
          if (length(v) == 0L) {NA_real_} else {stats::mad(v)}
        }
      ), by = c(id.cols)]
    }

  } else {
    # ---- Fast path: rolling mean / SD, fully vectorised ----
    # Zeros contribute nothing to the sum or the sum of squares, so the same
    # rolling sums serve the all-observation and non-zero cases; only the
    # divisor changes (n_full vs n_ref).
    dt[, roll_sum := data.table::frollsum(
      value_prev, baseline.window, align = "right", na.rm = TRUE
    ), by = c(id.cols)]
    dt[, roll_sumsq := data.table::frollsum(
      value_prev^2, baseline.window, align = "right", na.rm = TRUE
    ), by = c(id.cols)]

    dt[, ref_center := roll_sum / n_full]

    dt[, n_div := if (nonzero.only) {n_ref} else {n_full}]
    dt[, anomaly_center := roll_sum / n_div]
    dt[, anomaly_spread_raw := sqrt(
      pmax((roll_sumsq - roll_sum^2 / n_div) / (n_div - 1), 0)
    )]
  }

  # Floor the spread
  dt[, spread := pmax(anomaly_spread_raw, spread.floor)]

  # Blank baseline-derived quantities where the window is not fully populated
  incomplete.idx <- is.na(dt[["n_full"]]) | dt[["n_full"]] < baseline.window
  dt[incomplete.idx, `:=`(
    ref_center = NA_real_,
    anomaly_center = NA_real_,
    spread = NA_real_,
    n_ref = NA_real_,
    n_full = NA_real_
  )]

  # Blank the anomaly where too few baseline observations (ref_center kept)
  gate.idx <- !incomplete.idx & (is.na(dt[["n_ref"]]) | dt[["n_ref"]] < min.usable)
  dt[gate.idx, `:=`(anomaly_center = NA_real_, spread = NA_real_)]

  # --- Assemble the reported metrics (NA propagates from blanked inputs) ---
  dt[, level := .SD[[1L]], .SDcols = value.col]
  dt[, anomaly := (level - anomaly_center) / spread]
  dt[, chg_vs_ref := level - ref_center]
  dt[, chg_vs_prev := level - value_prev]

  # Minimum-activity guard: suppress the anomaly only where the unit is quiet
  # both now and recently (current value and baseline centre both below
  # min.value). Leaves level and the change columns intact.
  if (!is.null(min.value)) {
    quiet.idx <- !is.na(dt[["anomaly"]]) &
      pmax(dt[["level"]], dt[["ref_center"]], na.rm = TRUE) < min.value
    dt[quiet.idx, anomaly := NA_real_]
  }

  # Drop auxiliary columns unless requested
  if (!include.aux) {
    aux.cols.vec <- intersect(
      c("n_full", "n_ref", "spread", "anomaly_center", "anomaly_spread_raw",
        "roll_sum", "roll_sumsq", "n_div"),
      names(dt)
    )
    dt[, (aux.cols.vec) := NULL]
  }

  out.df <- tibble::as_tibble(dt)
  return(out.df)
}
