# Regression tests for getTrendMetrics()
#
# Run via devtools::test() or R CMD check, which load the package automatically.
#
# The central check is an independent reference implementation (refTrendMetrics)
# built from plain base-R loops. It shares no code with the data.table version,
# so agreement between the two is strong evidence the fiddly parts (lag
# boundary, first-window NA masking, window alignment) are correct.


# ---------------------------------------------------------------------------
# Oracle: transparent, slow reference implementation (single grouping column)
# ---------------------------------------------------------------------------
refTrendMetrics <- function(
    input.df,
    unit.col = "unit_id",
    time.col = "period",
    value.col = "events",
    baseline.window = 12L,
    robust = TRUE,
    spread.floor = 1,
    nonzero.only = FALSE,
    min.obs = 6L,
    min.value = NULL
) {
  ord.df <- input.df[order(input.df[[unit.col]], input.df[[time.col]]), ,
                     drop = FALSE]
  unit.vec <- unique(ord.df[[unit.col]])
  min.usable <- if (nonzero.only) {min.obs} else {2L}
  center.fun <- if (robust) {
    function(v) stats::median(v)
  } else {
    function(v) mean(v)
  }
  spread.fun <- if (robust) {
    function(v) stats::mad(v)
  } else {
    function(v) stats::sd(v)
  }

  out.ls <- vector("list", length(unit.vec))
  for (u in seq_along(unit.vec)) {
    sub.df <- ord.df[ord.df[[unit.col]] == unit.vec[u], , drop = FALSE]
    x <- sub.df[[value.col]]
    n <- length(x)

    value_prev <- c(NA_real_, x[-n])
    ref_center <- rep(NA_real_, n)
    anomaly_center <- rep(NA_real_, n)
    spread <- rep(NA_real_, n)
    n_ref <- rep(NA_real_, n)
    n_full <- rep(NA_real_, n)

    for (i in seq_len(n)) {
      lo <- i - baseline.window
      if (lo < 1) next                        # window not fully available
      window.vec <- x[lo:(i - 1)]             # baseline.window prior obs
      valid.vec <- window.vec[!is.na(window.vec)]
      if (length(valid.vec) < baseline.window) next   # completeness rule
      n_full[i] <- baseline.window
      ref_center[i] <- center.fun(valid.vec)
      use.vec <- if (nonzero.only) {
        valid.vec[valid.vec != 0]
      } else {
        valid.vec
      }
      n_ref[i] <- length(use.vec)
      if (n_ref[i] < min.usable) next          # gate: anomaly stays NA
      anomaly_center[i] <- center.fun(use.vec)
      spread[i] <- max(spread.fun(use.vec), spread.floor)
    }

    level <- x
    anomaly <- (level - anomaly_center) / spread

    # Minimum-activity guard, mirroring the function under test
    if (!is.null(min.value)) {
      quiet.vec <- !is.na(anomaly) &
        pmax(level, ref_center, na.rm = TRUE) < min.value
      anomaly[quiet.vec] <- NA_real_
    }

    out.ls[[u]] <- data.frame(
      sub.df,
      level = level,
      value_prev = value_prev,
      ref_center = ref_center,
      chg_vs_ref = level - ref_center,
      chg_vs_prev = level - value_prev,
      spread = spread,
      n_ref = n_ref,
      n_full = n_full,
      anomaly = anomaly,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, out.ls)
}


# Compare selected columns of a getTrendMetrics() result against the oracle
expect_metrics_equal <- function(result, oracle, cols) {
  result.df <- as.data.frame(result)
  result.df <- result.df[order(result.df$unit_id, result.df$period), ,
                         drop = FALSE]
  oracle.df <- oracle[order(oracle$unit_id, oracle$period), , drop = FALSE]
  for (cc in cols) {
    expect_equal(result.df[[cc]], oracle.df[[cc]], tolerance = 1e-8, info = cc)
  }
}

main.cols <- c("level", "value_prev", "ref_center", "chg_vs_ref",
               "chg_vs_prev", "anomaly")
aux.cols <- c("spread", "n_ref", "n_full")


# A reproducible panel with zeros and overdispersion across a few units
makePanel <- function(n.units = 5, n.time = 40, seed = 1) {
  set.seed(seed)
  do.call(rbind, lapply(seq_len(n.units), function(u) {
    lambda <- sample(c(0.2, 1, 5, 20), size = 1)
    data.frame(
      unit_id = paste0("U", u),
      period = seq_len(n.time),
      events = rpois(n.time, lambda),
      stringsAsFactors = FALSE
    )
  }))
}


# ---------------------------------------------------------------------------
# Oracle agreement across the parameter grid
# ---------------------------------------------------------------------------
test_that("matches the reference implementation (robust, all obs)", {
  panel.df <- makePanel()
  result <- getTrendMetrics(panel.df, baseline.window = 12L, robust = TRUE,
                            nonzero.only = FALSE, include.aux = TRUE)
  oracle <- refTrendMetrics(panel.df, baseline.window = 12L, robust = TRUE,
                            nonzero.only = FALSE)
  expect_metrics_equal(result, oracle, c(main.cols, aux.cols))
})

test_that("matches the reference implementation (mean/SD, all obs)", {
  panel.df <- makePanel()
  result <- getTrendMetrics(panel.df, baseline.window = 12L, robust = FALSE,
                            nonzero.only = FALSE, include.aux = TRUE)
  oracle <- refTrendMetrics(panel.df, baseline.window = 12L, robust = FALSE,
                            nonzero.only = FALSE)
  expect_metrics_equal(result, oracle, c(main.cols, aux.cols))
})

test_that("matches the reference implementation (robust, non-zero only)", {
  panel.df <- makePanel(seed = 2)
  result <- getTrendMetrics(panel.df, baseline.window = 12L, robust = TRUE,
                            nonzero.only = TRUE, min.obs = 4L,
                            include.aux = TRUE)
  oracle <- refTrendMetrics(panel.df, baseline.window = 12L, robust = TRUE,
                            nonzero.only = TRUE, min.obs = 4L)
  expect_metrics_equal(result, oracle, c(main.cols, aux.cols))
})

test_that("matches the reference implementation (mean/SD, non-zero only)", {
  panel.df <- makePanel(seed = 2)
  result <- getTrendMetrics(panel.df, baseline.window = 12L, robust = FALSE,
                            nonzero.only = TRUE, min.obs = 4L,
                            include.aux = TRUE)
  oracle <- refTrendMetrics(panel.df, baseline.window = 12L, robust = FALSE,
                            nonzero.only = TRUE, min.obs = 4L)
  expect_metrics_equal(result, oracle, c(main.cols, aux.cols))
})

test_that("matches the reference implementation (min.value guard active)", {
  panel.df <- makePanel(seed = 4)
  result <- getTrendMetrics(panel.df, baseline.window = 12L, robust = TRUE,
                            min.value = 5, include.aux = TRUE)
  oracle <- refTrendMetrics(panel.df, baseline.window = 12L, robust = TRUE,
                            min.value = 5)
  expect_metrics_equal(result, oracle, c(main.cols, aux.cols))
})


# ---------------------------------------------------------------------------
# Hand-computed golden values
# ---------------------------------------------------------------------------
test_that("hand-computed values are correct", {
  golden.df <- data.frame(
    unit_id = "A",
    period = 1:12,
    events = c(2, 3, 2, 4, 3, 2, 3, 4, 2, 3, 2, 15),
    stringsAsFactors = FALSE
  )
  res <- as.data.frame(getTrendMetrics(
    golden.df, baseline.window = 6L, robust = TRUE, spread.floor = 1,
    include.aux = TRUE
  ))

  # Row 7: baseline = c(2,3,2,4,3,2); median 2.5, MAD 0.7413 -> floored to 1
  expect_equal(res$ref_center[7], 2.5)
  expect_equal(res$spread[7], 1)                 # floor binds
  expect_equal(res$level[7], 3)
  expect_equal(res$value_prev[7], 2)
  expect_equal(res$chg_vs_prev[7], 1)
  expect_equal(res$chg_vs_ref[7], 0.5)
  expect_equal(res$anomaly[7], 0.5)

  # Row 12: baseline = c(2,3,4,2,3,2); median 2.5, spike to 15
  expect_equal(res$ref_center[12], 2.5)
  expect_equal(res$anomaly[12], 12.5)
  expect_equal(res$chg_vs_prev[12], 13)
})


# ---------------------------------------------------------------------------
# Boundary: baseline-dependent columns NA before a full window
# ---------------------------------------------------------------------------
test_that("boundary rows are NA for baseline-dependent columns only", {
  panel.df <- data.frame(
    unit_id = "A", period = 1:12,
    events = c(2, 3, 2, 4, 3, 2, 3, 4, 2, 3, 2, 15),
    stringsAsFactors = FALSE
  )
  res <- as.data.frame(getTrendMetrics(panel.df, baseline.window = 6L))

  expect_true(all(is.na(res$ref_center[1:6])))
  expect_true(all(is.na(res$chg_vs_ref[1:6])))
  expect_true(all(is.na(res$anomaly[1:6])))
  expect_false(is.na(res$anomaly[7]))

  expect_false(any(is.na(res$level)))
  expect_true(is.na(res$value_prev[1]))
  expect_false(any(is.na(res$value_prev[2:12])))
  expect_true(is.na(res$chg_vs_prev[1]))
  expect_false(any(is.na(res$chg_vs_prev[2:12])))
})


# ---------------------------------------------------------------------------
# Floor
# ---------------------------------------------------------------------------
test_that("spread floor binds on a flat baseline", {
  flat.df <- data.frame(
    unit_id = "A", period = 1:12, events = rep(5, 12),
    stringsAsFactors = FALSE
  )
  res <- as.data.frame(getTrendMetrics(
    flat.df, baseline.window = 6L, spread.floor = 1, include.aux = TRUE
  ))
  expect_equal(res$spread[7], 1)
  expect_equal(res$anomaly[7], 0)
})

test_that("spread floor does not bind when variability exceeds it", {
  panel.df <- data.frame(
    unit_id = "A", period = 1:12,
    events = c(2, 3, 2, 4, 3, 2, 3, 4, 2, 3, 2, 15),
    stringsAsFactors = FALSE
  )
  res <- as.data.frame(getTrendMetrics(
    panel.df, baseline.window = 6L, spread.floor = 0.5, include.aux = TRUE
  ))
  expect_equal(res$spread[7], stats::mad(c(2, 3, 2, 4, 3, 2)), tolerance = 1e-8)
})


# ---------------------------------------------------------------------------
# min.obs gate and min.value guard
# ---------------------------------------------------------------------------
test_that("min.obs gate blanks the anomaly but keeps ref_center", {
  sparse.df <- data.frame(
    unit_id = "C", period = 1:12,
    events = c(0, 0, 1, 0, 2, 0, 3, 0, 0, 4, 0, 0),
    stringsAsFactors = FALSE
  )
  res <- as.data.frame(getTrendMetrics(
    sparse.df, baseline.window = 6L, nonzero.only = TRUE, min.obs = 3L
  ))
  expect_true(is.na(res$anomaly[7]))
  expect_false(is.na(res$ref_center[7]))
  expect_equal(res$ref_center[7], 0)
})

test_that("min.value suppresses quiet anomalies but keeps active ones", {
  panel.df <- data.frame(
    unit_id = rep(c("QUIET", "EMERGE", "DEESC"), each = 8),
    period = rep(1:8, times = 3),
    events = c(1, 0, 1, 0, 1, 0, 1, 2,
               0, 0, 0, 0, 0, 0, 0, 20,
               30, 25, 28, 26, 27, 29, 30, 1),
    stringsAsFactors = FALSE
  )
  res <- as.data.frame(getTrendMetrics(
    panel.df, baseline.window = 6L, spread.floor = 1, min.value = 5
  ))
  r8 <- function(u) res[res$unit_id == u & res$period == 8, ]

  expect_true(is.na(r8("QUIET")$anomaly))
  expect_false(is.na(r8("EMERGE")$anomaly))
  expect_false(is.na(r8("DEESC")$anomaly))
  expect_true(r8("DEESC")$anomaly < 0)
  expect_false(is.na(r8("QUIET")$chg_vs_ref))
})

test_that("min.value = NULL leaves the anomaly untouched", {
  panel.df <- makePanel(n.units = 3, n.time = 20, seed = 5)
  res.off <- getTrendMetrics(panel.df, baseline.window = 6L, min.value = NULL)
  res.zero <- getTrendMetrics(panel.df, baseline.window = 6L, min.value = 0)
  expect_equal(res.off$anomaly, res.zero$anomaly)
})


# ---------------------------------------------------------------------------
# Multi-column id.cols equals a single concatenated key
# ---------------------------------------------------------------------------
test_that("multi-column id.cols equals a single concatenated key", {
  set.seed(3)
  panel.df <- expand.grid(
    g1 = c("A", "B"), g2 = c("X", "Y"), period = 1:20,
    stringsAsFactors = FALSE
  )
  panel.df$events <- rpois(nrow(panel.df), 3)
  panel.df$id <- paste(panel.df$g1, panel.df$g2, sep = "_")

  res.multi <- as.data.frame(getTrendMetrics(
    panel.df, id.cols = c("g1", "g2"), time.cols = "period",
    value.col = "events", baseline.window = 6L, include.aux = TRUE
  ))
  res.single <- as.data.frame(getTrendMetrics(
    panel.df, id.cols = "id", time.cols = "period",
    value.col = "events", baseline.window = 6L, include.aux = TRUE
  ))

  ord <- function(d) d[order(d$g1, d$g2, d$period), ]
  res.multi <- ord(res.multi)
  res.single <- ord(res.single)
  for (cc in c(main.cols, aux.cols)) {
    expect_equal(res.multi[[cc]], res.single[[cc]], tolerance = 1e-8, info = cc)
  }
})


# ---------------------------------------------------------------------------
# Two time columns: ordering matches a single equivalent time key
# ---------------------------------------------------------------------------
test_that("two time.cols order the same as one equivalent key", {
  # period_start / period_end sort identically to a single 'period' index
  base.df <- data.frame(
    unit_id = rep(c("A", "B"), each = 10),
    period = rep(1:10, times = 2),
    events = c(2, 3, 2, 4, 3, 2, 3, 4, 2, 9,
               1, 0, 2, 1, 0, 3, 1, 0, 2, 7),
    stringsAsFactors = FALSE
  )
  # Any monotonic pair sorts like 'period'; metrics depend only on ordering.
  two.df <- base.df
  two.df$period_start <- base.df$period
  two.df$period_end <- base.df$period + 1L

  res.one <- as.data.frame(getTrendMetrics(
    base.df, id.cols = "unit_id", time.cols = "period",
    baseline.window = 4L, include.aux = TRUE
  ))
  res.two <- as.data.frame(getTrendMetrics(
    two.df, id.cols = "unit_id", time.cols = c("period_start", "period_end"),
    baseline.window = 4L, include.aux = TRUE
  ))
  res.one <- res.one[order(res.one$unit_id, res.one$period), ]
  res.two <- res.two[order(res.two$unit_id, res.two$period_start), ]
  for (cc in c(main.cols, aux.cols)) {
    expect_equal(res.two[[cc]], res.one[[cc]], tolerance = 1e-8, info = cc)
  }
})


# ---------------------------------------------------------------------------
# include.aux and output contract
# ---------------------------------------------------------------------------
test_that("include.aux controls the auxiliary columns", {
  panel.df <- makePanel(n.units = 2, n.time = 20)

  res.main <- getTrendMetrics(panel.df, baseline.window = 6L,
                              include.aux = FALSE)
  expect_true(all(main.cols %in% names(res.main)))
  expect_false(any(aux.cols %in% names(res.main)))

  res.aux <- getTrendMetrics(panel.df, baseline.window = 6L,
                             include.aux = TRUE)
  expect_true(all(c(main.cols, aux.cols) %in% names(res.aux)))
})

test_that("a tibble is returned and the input is not mutated", {
  panel.df <- makePanel(n.units = 2, n.time = 15)
  before.df <- data.frame(panel.df)

  res <- getTrendMetrics(panel.df, baseline.window = 6L, include.aux = TRUE)
  expect_s3_class(res, "tbl_df")
  expect_identical(panel.df, before.df)
})


# ---------------------------------------------------------------------------
# Input validation
# ---------------------------------------------------------------------------
test_that("invalid input is rejected with informative errors", {
  panel.df <- makePanel(n.units = 2, n.time = 15)

  expect_error(
    getTrendMetrics(panel.df, value.col = "not_a_column"),
    "missing required column"
  )
  bad.df <- panel.df
  bad.df$events <- as.character(bad.df$events)
  expect_error(getTrendMetrics(bad.df), "must be numeric")
  expect_error(getTrendMetrics(panel.df, baseline.window = 1L), "at least 2")
  expect_error(getTrendMetrics(panel.df, spread.floor = 0), "must be > 0")
  expect_error(getTrendMetrics(panel.df[0, ]), "non-empty")
  expect_error(getTrendMetrics(panel.df, id.cols = character(0)),
               "non-empty character vector")
  expect_error(getTrendMetrics(panel.df, min.value = "5"),
               "must be NULL or a single numeric")
})

test_that("min.obs exceeding baseline.window warns", {
  panel.df <- makePanel(n.units = 2, n.time = 15)
  expect_warning(
    getTrendMetrics(panel.df, baseline.window = 6L, nonzero.only = TRUE,
                    min.obs = 10L),
    "no unit can qualify"
  )
})
