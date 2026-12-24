# Regression tests for the second full review of the package.

# ---- carryover tuning --------------------------------------------------------

test_that("the fast path fits near-constant windows as fit_ols() does", {
  set.seed(1)
  # Spend holds steady to rounding noise, then varies: the whole series is
  # well spread and the early training windows are not.
  for (level in c(100 / 3, 8526.17, 0.1)) {
    x <- c(level * (1 + 1e-9 * rnorm(30)), level * runif(20, 0, 3))
    y <- 1000 + 50 * x / level + rnorm(50, 0, 100)
    splits <- lapply(5:49, function(e) list(train = seq_len(e), test = e + 1L))
    fast <- .mm_cv_fast(x, y, splits)
    direct <- .mm_cv_general(x, y, splits, fit_ols, stats::predict)
    expect_equal(vapply(fast, `[[`, 0, "pred"),
                 vapply(direct, function(f) as.numeric(f$pred), 0),
                 tolerance = 1e-6)
  }
})

test_that("tune_carryover() keys `by` as the rest of the package does", {
  set.seed(2)
  n <- 30
  d <- expand.grid(t = seq_len(n), g = 1:2)
  x <- runif(2 * n)
  y <- x + rnorm(2 * n)
  tune <- function(by) {
    suppressWarnings(tune_carryover(x, y, by = by, index = d$t, max_lags = 2,
                                    decays = c(0.1, 0.3)))
  }
  # Ids that agree to 15 significant digits are two series.
  expect_identical(tune(1e15 + d$g / 8)$n_series, 2L)
  # A missing label is refused rather than read as the text "NA".
  expect_error(tune(data.frame(g = ifelse(d$g == 1, "US", NA), h = "z")),
               "missing")
  # A value holding the key separator could merge two groups.
  expect_error(tune(data.frame(a = ifelse(d$g == 1, "a\x1fb", "a"),
                               b = ifelse(d$g == 1, "c", "b\x1fc"))),
               "separator")
  expect_error(tune(1:3), "one value per row")
})

test_that("a warm start averages over the exact 90% window", {
  # At a decay of 0.1 one period holds exactly 90% of the kernel; rounding
  # used to make it two.
  x <- c(10, 0, 0, 0, 0, 0)
  expect_equal(as.numeric(.mm_warm_state(x, 0.1, Inf, 4)),
               as.numeric(adstock_steady_state(x, 0.1)))
})

test_that("a killed parallel worker is reported as a failure", {
  skip_on_os("windows")
  skip_on_cran()
  parent <- Sys.getpid()
  out <- suppressWarnings(.mm_maybe_parallel(1:4, function(i) {
    if (Sys.getpid() != parent && i == 1L) tools::pskill(Sys.getpid(), 9)
    i
  }, 2))
  expect_false(any(vapply(out, is.null, logical(1))))
  expect_s3_class(out[[1]], "try-error")
  expect_match(as.character(out[[1]]), "worker process ended")
  expect_identical(out[[2]], 2L)
})

# ---- bootstrap ---------------------------------------------------------------

test_that("the default block length follows the series, not the rows", {
  stat <- function(d) c(m = mean(d$y))
  set.seed(3)
  d <- expand.grid(t = 1:12, g = 1:50)
  d$y <- rnorm(nrow(d))
  len <- function(...) {
    attr(block_bootstrap(..., statistic = stat, times = 5, seed = 1),
         "block_length")
  }
  expect_equal(len(d, by = "g", index = "t"), 3)
  expect_equal(len(d, by = "g", index = "t", panel = "independent"), 3)
  # One series is unchanged.
  expect_equal(len(data.frame(y = rnorm(156))), 6)
})

# ---- 64-bit integers ---------------------------------------------------------

test_that("64-bit integer ids stay apart", {
  skip_if_not_installed("bit64")
  id <- bit64::as.integer64(c("9007199254740993", "9007199254740992"))
  expect_identical(.mm_key_values(id),
                   c("9007199254740993", "9007199254740992"))
  expect_equal(adstock_geometric(c(1, 0, 1, 0), 0.5, normalise = FALSE,
                                 by = bit64::as.integer64(c(1, 1, 2, 2))),
               c(1, 0.5, 1, 0.5))
})

test_that("errors of 64-bit integers are not cut to whole numbers", {
  skip_if_not_installed("bit64")
  a <- bit64::as.integer64(c(1, 2, 4))
  b <- bit64::as.integer64(c(2, 4, 4))
  expect_equal(rmse(a, b), sqrt(5 / 3))
  expect_equal(mae(a, b), 1)
})

test_that("customer ids keep every digit", {
  expect_length(unique(.mm_id_chr(c(1e15 + 1 / 8, 1e15 + 1 / 4))), 2L)
  expect_identical(.mm_id_chr(c(-0, 0, 1e5)), c("0", "0", "100000"))
})

# ---- credit ------------------------------------------------------------------

test_that("credit_position() never gives negative credit", {
  e <- data.frame(id = "a", ch = letters[1:4], t = 1:4, conv = c(0, 0, 0, 1))
  p <- build_paths(e, "id", "ch", "t", conversion = "conv")
  first <- seq(0, 1, 0.01)
  low <- vapply(first, function(w) {
    min(credit_position(p, w, round(1 - w, 2))$credit)
  }, numeric(1))
  expect_true(all(low >= 0))
})

# ---- allocation --------------------------------------------------------------

test_that("allocate_budget() keeps an allowed plan it cannot beat", {
  set.seed(4)
  plan <- data.frame(a = runif(20, 50, 150), b = runif(20, 50, 150),
                     c = runif(20, 50, 150))
  spec <- lapply(c(a = 60, b = 90, c = 150), function(h) {
    list(adstock = list(decay = 0.4), saturation = list(half_max = h))
  })
  beta <- c(a = 90, b = 120, c = 150)
  best <- allocate_budget(plan, spec, beta, steps = 2000)
  coarse <- allocate_budget(best$plan, spec, beta, steps = 7)
  a <- coarse$allocation
  expect_equal(a$recommended_spend, a$current_spend)
  expect_equal(coarse$plan, best$plan)
  # Outside the bounds, or with another total, the current plan is no option.
  now <- colSums(best$plan)
  bound <- allocate_budget(best$plan, spec, beta, steps = 7,
                           upper = c(a = 0.9 * now[["a"]]))$allocation
  expect_lte(bound$recommended_spend[1], 0.9 * now[["a"]] * (1 + 1e-12))
  more <- allocate_budget(best$plan, spec, beta, steps = 7,
                          total = 1.1 * sum(now))$allocation
  expect_equal(sum(more$recommended_spend), 1.1 * sum(now))
})

# ---- contributions and ROI ---------------------------------------------------

test_that("contributions() warns when the model's response is transformed", {
  set.seed(5)
  d <- data.frame(tv = runif(40), pop = 2, price = runif(40))
  d$revenue <- exp(5 + d$tv + rnorm(40, 0, 0.1))
  for (f in list(log(revenue) ~ tv, I(revenue^0.5) ~ tv, 1 / revenue ~ tv,
                 base::log(revenue) ~ tv, scale(revenue) ~ tv,
                 log(d)$revenue ~ tv, revenue / (1 + revenue) ~ tv,
                 revenue * revenue ~ tv)) {
    expect_warning(contributions(d["tv"], lm(f, d)), "on that scale")
  }
  for (f in list(revenue ~ tv + exp(price), I(revenue / 1000) ~ tv,
                 revenue / pop ~ tv, d$revenue ~ tv, sqrt(2) * revenue ~ tv,
                 as.double(revenue) ~ tv, d$revenue * d$pop ~ tv)) {
    expect_no_warning(contributions(d["tv"], lm(f, d)))
  }
})

test_that("roi() says when missing spend is counted as zero", {
  contrib <- data.frame(channel = c("tv", "radio"), contribution = c(10, 5))
  spend <- data.frame(tv = c(1, NA, 4), radio = 1:3)
  expect_warning(out <- roi(contrib, spend), "missing value")
  expect_equal(out$roi[out$channel == "tv"], 2)
  expect_no_warning(roi(contrib, data.frame(tv = 1:3, radio = 1:3)))
})

# ---- holidays ----------------------------------------------------------------

test_that("monthly dates get calendar months", {
  every <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
  month <- format(every, "%Y-%m")
  starts <- every[!duplicated(month)]
  ends <- every[!duplicated(month, fromLast = TRUE)]
  # Each day of two years, one of them a leap year, lands in its own month.
  for (h in as.list(every[c(1, 31, 32, 59, 60, 151, 365, 424, 425, 731)])) {
    want <- as.integer(format(starts, "%Y-%m") == format(h, "%Y-%m"))
    expect_no_warning(a <- holiday_flags(starts, h))
    expect_no_warning(b <- holiday_flags(ends, h, align = "end"))
    expect_identical(a$holiday, want)
    expect_identical(b$holiday, want)
  }
  # Quarters, a missing month, a missing date and unsorted rows.
  quarters <- as.Date(sprintf("2024-%02d-01", c(1, 4, 7, 10)))
  expect_identical(holiday_flags(quarters, as.Date("2024-12-31"))$holiday,
                   c(0L, 0L, 0L, 1L))
  gap <- as.Date(c("2024-04-01", NA, "2024-01-01", "2024-03-01", "2024-05-01"))
  expect_identical(holiday_flags(gap, as.Date("2024-02-14"))$holiday,
                   c(0L, NA, 0L, 0L, 0L))
  expect_identical(holiday_flags(gap, as.Date("2024-01-31"))$holiday,
                   c(0L, NA, 1L, 0L, 0L))
})

test_that("`by` reads each series' periods from its own dates", {
  h <- as.Date("2024-02-09")
  monday <- as.Date("2024-01-01")
  for (offset in 1:6) {
    index <- c(monday + 7 * 0:25, monday + offset + 7 * 0:25)
    geo <- rep(c("a", "b"), each = 26)
    expect_no_warning(out <- holiday_flags(index, h, by = geo))
    expect_identical(out, holiday_flags(index, h, period = 7))
    expect_warning(holiday_flags(index, h), "give `by`")
  }
  # Weekly and monthly series together, and one with a single date.
  index <- c(monday + 7 * 0:8, as.Date(c("2024-01-01", "2024-02-01")), h - 3)
  geo <- rep(c("w", "m", "one"), c(9, 2, 1))
  expect_identical(which(holiday_flags(index, h, by = geo)$holiday == 1L),
                   c(6L, 11L, 12L))
  expect_error(holiday_flags(index, h, by = geo[-1]), "same length")
})

test_that("days open on a few weekdays are still daily", {
  days <- as.Date("2025-12-01") + 0:30
  some <- days[format(days, "%u") %in% 4:7]
  out <- suppressWarnings(holiday_flags(some, as.Date("2025-12-25")))
  expect_identical(some[out$holiday == 1L], as.Date("2025-12-25"))
  twice <- days[format(days, "%u") %in% c(1, 4)][1:7]
  expect_warning(holiday_flags(twice, days[1]), "taken as 3.5 days")
  expect_warning(holiday_flags(some, days[1]), "taken as 1 day\\.")
  work <- days[format(days, "%u") %in% 1:5]
  expect_no_warning(out <- holiday_flags(work, as.Date("2025-12-25")))
  expect_identical(sum(out$holiday), 1L)
})

test_that("quarterly rows that turn monthly keep the overlap warning", {
  index <- c(seq(as.Date("2020-01-01"), by = "quarter", length.out = 12),
             seq(as.Date("2023-01-01"), by = "month", length.out = 9))
  expect_warning(holiday_flags(index, as.Date("2023-04-10")), "overlap")
})

test_that("a holiday in the long period of an uneven calendar warns", {
  index <- as.Date("2024-01-01") + cumsum(c(0, 28, 28, 35, 28, 28, 35))
  expect_warning(holiday_flags(index, index[4] - 2), "not flagged")
  # A missing week, and a holiday outside the index, are not reported.
  mondays <- as.Date("2024-01-01") + 7 * c(0, 1, 2, 4, 5)
  expect_no_warning(holiday_flags(mondays, as.Date(c("2024-01-24",
                                                     "2023-12-25",
                                                     "2024-12-25"))))
})

# ---- findings of the independent check ---------------------------------------

test_that("fit_ols() drops media that lm() would drop as constant", {
  set.seed(6)
  x <- 1647.5 * (1 + 1.5e-7 * seq(1, 0, length.out = 30))
  y <- rnorm(30, 500, 50)
  expect_equal(fit_ols(x, y)$slope, 0)
  expect_true(is.na(coef(lm(y ~ x))[["x"]]))
  # Small but real spread keeps its slope.
  x <- 1000 + seq(0, 0.1, length.out = 30)
  expect_equal(fit_ols(x, 2 * x)$slope, 2, tolerance = 1e-5)
})

test_that("64-bit integer controls are read as their values", {
  skip_if_not_installed("bit64")
  set.seed(7)
  x <- runif(60)
  y <- x + 5 * (1:60) + rnorm(60)
  score <- function(q) {
    suppressWarnings(tune_carryover(x, y, controls = data.frame(q = q),
                                    decays = c(0.2, 0.5)))$metric
  }
  expect_equal(score(bit64::as.integer64(1:60)), score(1:60))
})

test_that("a missing factor level is refused as a group", {
  g <- addNA(factor(c("NA", "NA", NA, NA)))
  expect_error(adstock_geometric(1:4, 0.5, by = g), "missing")
  expect_error(adstock_geometric(1:4, 0.5, by = data.frame(g = g, h = 1)),
               "missing")
  expect_error(.mm_key_part(g, "g"), "missing")
})

test_that("one short group does not shorten every group's blocks", {
  stat <- function(d) c(m = mean(d$y))
  d <- data.frame(g = rep(1:3, c(156, 156, 8)))
  d$y <- seq_len(nrow(d)) %% 7
  expect_warning(b <- block_bootstrap(d, stat, times = 5, by = "g", seed = 1,
                                      panel = "independent"), "half")
  expect_equal(attr(b, "block_length"), 6)
  # A group shorter than a block stops rather than making every block one row.
  d <- d[1:314, ]
  expect_error(block_bootstrap(d, stat, times = 5, by = "g", seed = 1,
                               panel = "independent"), "must be shorter")
})

test_that("series whose labels look alike stay apart in the predictions", {
  key <- .mm_paste_key(list(c("a / b", "a", "a"), c("c", "b / c", "b / c")))
  out <- .mm_series_labels(key)
  expect_length(unique(out), 2L)
  expect_identical(out[2], out[3])
  expect_identical(.mm_series_labels(.mm_paste_key(list("a", "b"))), "a / b")
})

test_that("diagnose_media() says what it could not assess", {
  set.seed(8)
  n <- 60
  tv <- runif(n, 10, 20)
  d <- data.frame(tv, twin = 1.02 * tv + rnorm(n, 0, 0.01),
                  new = c(rep(NA, n - 3), 5, 6, 8))
  expect_match(diagnose_media(d, names(d))$flags, "not assessed for",
               all = FALSE)
  p <- data.frame(g = rep(c("a", "b"), c(n, 3)), x = runif(n + 3),
                  y = runif(n + 3))
  out <- diagnose_media(p, c("x", "y"), by = "g")
  expect_match(out$flags, "1 of 2 series.*: b", all = FALSE)
  # A panel in which only one series cannot be assessed.
  set.seed(9)
  a <- runif(120)
  p <- data.frame(g = rep(1:2, each = 60), a, b = c(runif(60), 2 * a[61:120]),
                  c = c(runif(60), 1:3, rep(NA, 57)))
  out <- diagnose_media(p, c("a", "b", "c"), by = "g")
  expect_match(out$flags, "in 1 of 2 series", all = FALSE)
  # A dark channel in complete data is no reason to say so.
  z <- data.frame(a = runif(60), b = runif(60), z = 0)
  expect_false(any(grepl("not assessed", diagnose_media(z, names(z))$flags)))
  m <- data.frame(s = c(5, 5, 6, 5, 0), i = c(1000, 0, 1100, NA, 0))
  out <- diagnose_media(m, "s", spend = "s", impressions = "i")
  expect_match(out$flags, "without impressions in 2", all = FALSE)
  expect_named(out$cpm, c("channel", "row", "cpm", "median_cpm", "outlier"))
})

test_that("reallocate() refuses an amount for a label two groups share", {
  labels <- c("a / b / c", "a / b / c", "d / e")
  expect_error(.mm_group_amounts(c("a / b / c" = 4), labels), "share the label")
  expect_equal(.mm_group_amounts(c("d / e" = 4), labels), c(0, 0, 4))
})

test_that("roi() refuses a missing factor level as a group", {
  contrib <- data.frame(channel = "tv", contribution = 1:2, period = 1:2,
                        group = c("a", "NA"))
  expect_error(roi(contrib, data.frame(tv = 1:2),
                   by = addNA(factor(c("a", NA)))), "missing")
})
