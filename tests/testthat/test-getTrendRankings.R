# Tests for getRankVector() and getTrendRankings()


# ---------------------------------------------------------------------------
# getRankVector: the tie rules and NA handling
# ---------------------------------------------------------------------------
test_that("getRankVector honours each tie method", {
  x <- c(10, 5, 10, 1)   # two-way tie at the top

  # descending: 10s share the top rank
  expect_equal(getRankVector(x, tie.method = "min"),   c(1L, 3L, 1L, 4L))
  expect_equal(getRankVector(x, tie.method = "dense"), c(1L, 2L, 1L, 3L))
  # "first" breaks the tie by position: earlier 10 wins
  expect_equal(getRankVector(x, tie.method = "first"), c(1L, 3L, 2L, 4L))
})

test_that("getRankVector handles direction and NA", {
  x <- c(10, 5, NA, 1)
  # ascending: smallest is rank 1; NA stays NA
  expect_equal(getRankVector(x, tie.method = "min", descending = FALSE),
               c(3L, 2L, NA, 1L))
  expect_true(is.integer(getRankVector(x)))
})

test_that("getRankVector rejects bad input", {
  expect_error(getRankVector("a"), "must be numeric")
  expect_error(getRankVector(1:3, tie.method = "bogus"), "must be one of")
})


# ---------------------------------------------------------------------------
# Fixtures for getTrendRankings
# ---------------------------------------------------------------------------
# One period, two regions, distinct metric values chosen so ranks are obvious.
makeRankPanel <- function() {
  data.frame(
    iso3c = c("AAA", "BBB", "CCC", "DDD"),
    region = c("R1", "R1", "R2", "R2"),
    period_start = as.Date("2026-01-01"),
    period_end = as.Date("2026-01-31"),
    count = c(100, 40, 10, 5),
    level = c(100, 40, 10, 5),
    anomaly = c(1.0, 5.0, 2.0, -1.0),
    stringsAsFactors = FALSE
  )
}

rank.id.cols <- c("iso3c", "region")
rank.time.cols <- c("period_start", "period_end")


# ---------------------------------------------------------------------------
# Grouped rankings: global vs within-region
# ---------------------------------------------------------------------------
test_that("global and regional rankings are computed within scope", {
  res <- getTrendRankings(
    input.df = makeRankPanel(),
    id.cols = rank.id.cols,
    time.cols = rank.time.cols,
    aux.cols = "count",
    metric.cols = c("level", "anomaly"),
    rank.specs = list(
      global_rank = character(0),
      region_rank = "region"
    )
  )

  # level, global: 100 > 40 > 10 > 5  ->  ranks 1..4
  lvl <- res[res$metric == "level", ]
  lvl <- lvl[match(c("AAA", "BBB", "CCC", "DDD"), lvl$iso3c), ]
  expect_equal(lvl$global_rank, c(1L, 2L, 3L, 4L))
  # level, within region: each region ranks its two members 1, 2
  expect_equal(lvl$region_rank, c(1L, 2L, 1L, 2L))

  # anomaly, global: 5 > 2 > 1 > -1  ->  BBB, CCC, AAA, DDD
  ano <- res[res$metric == "anomaly", ]
  ano <- ano[match(c("BBB", "CCC", "AAA", "DDD"), ano$iso3c), ]
  expect_equal(ano$global_rank, c(1L, 2L, 3L, 4L))
})


# ---------------------------------------------------------------------------
# NULL rank.specs: a single ungrouped ranking column named 'rank'
# ---------------------------------------------------------------------------
test_that("rank.specs = NULL produces a single 'rank' column", {
  res <- getTrendRankings(
    input.df = makeRankPanel(),
    id.cols = rank.id.cols,
    time.cols = rank.time.cols,
    aux.cols = "count",
    metric.cols = c("level", "anomaly"),
    rank.specs = NULL
  )
  expect_true("rank" %in% names(res))
  expect_false(any(grepl("_rank$", names(res))))
  lvl <- res[res$metric == "level", ]
  lvl <- lvl[match(c("AAA", "BBB", "CCC", "DDD"), lvl$iso3c), ]
  expect_equal(lvl$rank, c(1L, 2L, 3L, 4L))    # global, within metric
})


# ---------------------------------------------------------------------------
# Ties, NA, and the metric factor
# ---------------------------------------------------------------------------
test_that("ties follow tie.method and NA values get NA ranks", {
  tie.df <- data.frame(
    iso3c = c("AAA", "BBB", "CCC"),
    region = "R1",
    period_start = as.Date("2026-01-01"),
    period_end = as.Date("2026-01-31"),
    count = c(9, 5, 1),                 # tie-break: AAA > BBB > CCC
    level = c(10, 10, NA),              # tie at top, one NA
    stringsAsFactors = FALSE
  )

  res.min <- getTrendRankings(
    tie.df, id.cols = rank.id.cols, time.cols = rank.time.cols,
    aux.cols = "count", metric.cols = "level", tie.method = "min"
  )
  res.min <- res.min[match(c("AAA", "BBB", "CCC"), res.min$iso3c), ]
  expect_equal(res.min$rank, c(1L, 1L, NA))    # tie shares rank, NA -> NA

  res.first <- getTrendRankings(
    tie.df, id.cols = rank.id.cols, time.cols = rank.time.cols,
    aux.cols = "count", metric.cols = "level", tie.method = "first",
    tie.break = "count"
  )
  res.first <- res.first[match(c("AAA", "BBB", "CCC"), res.first$iso3c), ]
  expect_equal(res.first$rank, c(1L, 2L, NA))  # count breaks the tie
})

test_that("the metric column is a factor ordered by metric.cols", {
  res <- getTrendRankings(
    makeRankPanel(), id.cols = rank.id.cols, time.cols = rank.time.cols,
    aux.cols = "count", metric.cols = c("anomaly", "level")
  )
  expect_s3_class(res$metric, "factor")
  expect_equal(levels(res$metric), c("anomaly", "level"))
})


# ---------------------------------------------------------------------------
# Carried-through columns and latest.only
# ---------------------------------------------------------------------------
test_that("id, time and aux columns are carried through", {
  res <- getTrendRankings(
    makeRankPanel(), id.cols = rank.id.cols, time.cols = rank.time.cols,
    aux.cols = "count", metric.cols = c("level", "anomaly")
  )
  expect_true(all(c("iso3c", "region", "period_start", "period_end",
                    "count", "metric", "value", "rank") %in% names(res)))
  expect_s3_class(res, "tbl_df")
})

test_that("latest.only keeps only the most recent period", {
  two.period.df <- rbind(
    transform(makeRankPanel(),
              period_start = as.Date("2025-12-01"),
              period_end = as.Date("2025-12-31")),
    makeRankPanel()
  )
  res <- getTrendRankings(
    two.period.df, id.cols = rank.id.cols, time.cols = rank.time.cols,
    aux.cols = "count", metric.cols = "level", latest.only = TRUE
  )
  expect_true(all(res$period_end == as.Date("2026-01-31")))

  res.all <- getTrendRankings(
    two.period.df, id.cols = rank.id.cols, time.cols = rank.time.cols,
    aux.cols = "count", metric.cols = "level", latest.only = FALSE
  )
  expect_equal(length(unique(res.all$period_end)), 2L)
})


# ---------------------------------------------------------------------------
# Validation
# ---------------------------------------------------------------------------
test_that("invalid input is rejected with informative errors", {
  panel.df <- makeRankPanel()

  expect_error(
    getTrendRankings(panel.df, id.cols = character(0), time.cols = rank.time.cols),
    "non-empty character vector"
  )
  # tie-breaking on a metric column is refused
  expect_error(
    getTrendRankings(panel.df, id.cols = rank.id.cols,
                     time.cols = rank.time.cols, metric.cols = "level",
                     tie.break = "level"),
    "cannot name metric columns"
  )
  # rank name colliding with a carried column is refused
  expect_error(
    getTrendRankings(panel.df, id.cols = rank.id.cols,
                     time.cols = rank.time.cols, metric.cols = "level",
                     rank.specs = list(region = character(0))),
    "collide with carried-through columns"
  )
  # tie.break has no effect under non-first methods -> message
  expect_message(
    getTrendRankings(panel.df, id.cols = rank.id.cols,
                     time.cols = rank.time.cols, metric.cols = "level",
                     tie.method = "min", tie.break = "count"),
    "has no effect on rank values"
  )
})
