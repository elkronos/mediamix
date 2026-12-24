# Regression tests for the defects found in the third full review. Each one
# failed on the code before it.

journeys <- function(ev, ...) {
  build_paths(ev, id = "id", channel = "ch", timestamp = "ts",
              conversion = "conv", ...)
}

# ---- tuning and bootstrap ----------------------------------------------------

test_that("block_bootstrap() computes the estimate on rows in period order", {
  set.seed(1)
  d <- data.frame(t = 1:80, z = as.numeric(arima.sim(list(ar = 0.8), 80)))
  ar1 <- function(d) c(ar1 = cor(d$z[-1], d$z[-nrow(d)]))
  sorted <- block_bootstrap(d, ar1, index = "t", seed = 1, times = 20)
  mixed <- block_bootstrap(d[sample(80), ], ar1, index = "t", seed = 1,
                           times = 20)
  expect_equal(mixed, sorted)
  # A panel laid out by date gives the estimate its replicates are computed as.
  p <- data.frame(g = rep(c("a", "b"), 40), z = rnorm(80))
  first <- function(d) c(a_first = as.numeric(all(d$g[1:40] == "a")))
  b <- block_bootstrap(p, first, by = "g", times = 5, seed = 1)
  expect_equal(b$estimate, 1)
})

test_that("rbind() of bootstrap summaries is a plain data frame", {
  d <- data.frame(z = rnorm(60))
  a <- block_bootstrap(d, function(d) c(a = mean(d$z)), times = 5)
  b <- block_bootstrap(d, function(d) c(b = mean(d$z)), times = 9, level = 0.5)
  for (both in list(rbind(a, b), rbind(a, as.data.frame(b)))) {
    expect_identical(class(both), "data.frame")
    expect_null(attr(both, "level"))
    expect_identical(both$term, c("a", "b"))
  }
  # The same term twice cannot be matched to one column of replicates.
  expect_false(inherits(a[c(1, 1), ], "mm_bootstrap"))
})

test_that("a series constant to rounding error is treated as constant", {
  set.seed(1)
  flat <- (1:120 * 0.1) / (1:120)
  expect_gt(diff(range(flat)), 0)
  expect_error(tune_carryover(flat, rnorm(120)), "constant")
  expect_error(tune_carryover_joint(data.frame(a = flat, b = runif(120)),
                                    rnorm(120)), "constant")
  d <- data.frame(tv = 1000 * flat, a = runif(120), b = runif(120))
  co <- diagnose_media(d, c("tv", "a", "b"))$collinearity
  expect_true(is.na(co$vif[co$channel == "tv"]))
  expect_true(all(co$vif[co$channel != "tv"] >= 1))
  # Constant only on the rows that every channel shares.
  d <- data.frame(tv = c(1000 * flat[1:60], runif(60)),
                  s = c(runif(60), rep(NA, 60)))
  co <- diagnose_media(d, c("tv", "s"))$collinearity
  expect_true(is.na(co$vif[co$channel == "tv"]))
  # Real variation on a large base, or at a tiny scale, still counts.
  expect_no_error(tune_carryover(1e4 + runif(60), rnorm(60), decays = 0.5,
                                 max_lags = 4))
  expect_no_error(tune_carryover(1e-12 * runif(60), rnorm(60), decays = 0.5,
                                 max_lags = 4))
})

test_that("diagnose_media() flags channels and series with one value", {
  set.seed(1)
  d <- data.frame(tv = c(100, rep(NA, 49)), s = runif(50), q = runif(50))
  r <- diagnose_media(d, c("tv", "s", "q"))
  expect_match(r$flags, "not assessed for tv", all = FALSE)
  expect_false(anyNA(r$collinearity$vif[r$collinearity$channel != "tv"]))
  d <- data.frame(g = c(rep("a", 30), "b"), tv = runif(31), s = runif(31))
  expect_match(diagnose_media(d, c("tv", "s"), by = "g")$flags,
               "not assessed in 1 of 2 series", all = FALSE)
})

test_that("a missing KPI does not cost a split when metric_fn keeps NA", {
  set.seed(3)
  x <- runif(80)
  y <- 5 + 3 * adstock_geometric(x, 0.8) + rnorm(80, sd = 0.05)
  y[70] <- NA
  mse <- function(a, p) mean((a - p)^2)
  for (how in c("mean", "pooled")) {
    expect_no_warning(
      r <- tune_carryover(x, y, assess = 4, skip = 3, aggregate = how,
                          decays = c(0.2, 0.5, 0.8, 0.95), max_lags = 8,
                          metric_fn = mse)
    )
    expect_true(is.finite(r$metric))
  }
  # A metric that is missing for its own reasons is named as the cause.
  expect_error(
    tune_carryover(x, y, decays = 0.5, max_lags = 4,
                   metric_fn = function(a, p) NaN),
    "returned a missing or infinite value"
  )
})

test_that("factor controls are treatment dummies whatever their type", {
  q <- c("Q1", "Q2", "Q3", "Q4")[(0:39 %/% 10) + 1]
  plain <- .mm_control_matrix(data.frame(q = factor(q)), 40)
  expect_named(plain, c("qQ2", "qQ3", "qQ4"))
  expect_equal(.mm_control_matrix(data.frame(q = factor(q, ordered = TRUE)), 40),
               plain)
  old <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old))
  expect_equal(.mm_control_matrix(data.frame(q = q), 40), plain)
  expect_equal(
    .mm_control_matrix(data.frame(`a b` = 1:40 > 5, check.names = FALSE), 40)[[1]],
    as.numeric(1:40 > 5)
  )
})

test_that("tune_carryover_joint() works for a KPI in tiny units", {
  set.seed(3)
  m <- data.frame(a = runif(90), b = runif(90))
  y <- 5 + 3 * adstock_geometric(m$a, 0.8) + 2 * adstock_geometric(m$b, 0.2) +
    rnorm(90, sd = 0.05)
  tune <- function(y) {
    suppressWarnings(tune_carryover_joint(m, y, decays = c(0.2, 0.5, 0.8),
                                          max_lags = 8, skip = 3))
  }
  expect_equal(tune(y * 1e-10)$best, tune(y)$best)
})

test_that("joint profiles describe the selection when the search stops early", {
  set.seed(3)
  m <- data.frame(a = runif(90), b = runif(90))
  y <- 5 + 3 * adstock_geometric(m$a, 0.8) + 2 * adstock_geometric(m$b, 0.2) +
    rnorm(90, sd = 0.05)
  r <- suppressWarnings(tune_carryover_joint(m, y, decays = c(0.2, 0.5, 0.8),
                                             max_lags = 8, skip = 3,
                                             max_iter = 1))
  expect_false(r$converged)
  tab <- as.data.frame(r)
  expect_equal(tab$metric[tab$best], rep(r$metric, 2))
})

test_that("a decay typed beside the one seq() makes is tried once", {
  set.seed(1)
  r <- suppressWarnings(tune_carryover(runif(60), rnorm(60), max_lags = 4,
                                       decays = c(seq(0.1, 0.9, 0.1), 0.3)))
  expect_equal(nrow(r$results), 9L)
})

# ---- reporting ---------------------------------------------------------------

test_that("contributions() says when a channel's effect is partly elsewhere", {
  set.seed(1)
  d <- data.frame(tv = runif(40), `my tv` = runif(40), p = rnorm(40),
                  geo = rep(c("n", "s"), 20), check.names = FALSE)
  d$y <- 2 * d$tv + rnorm(40)
  for (f in list(y ~ tv * geo, y ~ tv + tv:p, y ~ tv + I(tv^2),
                 y ~ `my tv` * geo + tv)) {
    expect_warning(contributions(d[c("tv", "my tv")], lm(f, d)),
                   "also uses a media column") |>
      suppressMessages()
  }
  expect_no_warning(contributions(d[c("tv", "my tv")],
                                  lm(y ~ tv + `my tv` + geo * p, d)))
  # The interaction as a column of its own is counted.
  media <- data.frame(tv = d$tv, `tv:geos` = d$tv * (d$geo == "s"),
                      check.names = FALSE)
  fit <- lm(y ~ tv * geo, d)
  expect_no_warning(out <- contributions(media, fit))
  expect_equal(as.numeric(tapply(out$contribution, out$period, sum)),
               unname(fitted(fit)))
})

test_that("the partial-term warning names the right terms", {
  terms <- function(text, media) .mm_partial_terms(text, media)
  expect_identical(terms(c("tv", "tv:p", "poly(tv, 2)1", "ns(tv, 3)2"), "tv"),
                   c("tv:p", "poly(tv, 2)1", "ns(tv, 3)2"))
  expect_identical(terms(c("log1p(tv)", "log1p(tv):gNY", "log1p(tv):gNew York"),
                         "log1p(tv)"),
                   c("log1p(tv):gNY", "log1p(tv):gNew York"))
  expect_length(terms(c("(Intercept)", "pr/s", "poly(p, 2)1", "geotv"),
                      c("Intercept", "s", "tv")), 0L)

  set.seed(1)
  d <- data.frame(tv = runif(30), p = rnorm(30))
  d$y <- d$tv + rnorm(30)
  # An aliased term has no effect to report.
  expect_no_warning(contributions(d["tv"], lm(y ~ tv + I(2 * tv), d)))
  # A bare vector has no prediction, so its baseline holds the intercept only.
  cf <- c("(Intercept)" = 1, tv = 2, "tv:p" = 3)
  expect_warning(suppressMessages(contributions(d["tv"], cf)),
                 "not counted anywhere")
})

# ---- journeys and attribution ------------------------------------------------

test_that("attribute(by =) labels integer64 segments correctly", {
  skip_if_not_installed("bit64")
  ev <- data.frame(id = 1:5, ch = c("tv", "email", "search", "tv", "social"),
                   ts = 1:5, conv = 1)
  ev$k <- bit64::as.integer64(c(10, 20, 30, 10, -5))
  ev$r <- c("x", "x", "y", "x", "y")
  out <- attribute(journeys(ev, keep = "k"), by = "k", rules = "first")
  expect_equal(as.numeric(out$k), c(-5, 10, 20, 30))
  expect_identical(out$channel, c("social", "tv", "email", "search"))
  two <- attribute(journeys(ev, keep = c("k", "r")), by = c("k", "r"),
                   rules = "first")
  expect_identical(two$channel, out$channel)
})

test_that("long numeric channel codes stay apart", {
  # Computed, since R misreads literals this long on machines without extended
  # precision, such as Apple silicon.
  x <- 12033 * 1e13 + 16 * (1:3)
  p <- journeys(data.frame(id = "a", ch = x, ts = 1:3, conv = c(0, 0, 1)))
  expect_identical(p$channel, c("120330000000000016", "120330000000000032",
                                "120330000000000048"))
  p <- journeys(data.frame(id = "a", ch = 1e5, ts = 1, conv = 1))
  expect_identical(p$channel, "100000")
  ev <- data.frame(id = "a", ch = c(1e5, 2), ts = 1:2, conv = 0:1)
  p <- journeys(ev, direct = "drop", direct_labels = 1e5)
  expect_identical(p$channel, "2")
})

test_that("different numbers never share a key", {
  key <- mediamix:::.mm_key_values
  big <- 2^56 + 16 * (0:2000)
  expect_identical(key(big), sprintf("%.0f", big))
  expect_identical(anyDuplicated(key(big)), 0L)
  expect_identical(key(c(0, -0, 1e5, 2^53, 0.1, NA)),
                   c("0", "0", "100000", "9007199254740992", "0.1", NA))
  # Neighbouring doubles, at sizes from very small to very large.
  for (size in 10^c(-300, -20, -8, -7, -3, 0, 3, 15, 21, 22, 23, 300)) {
    near <- size * (1 + .Machine$double.eps * (0:50))
    expect_identical(length(unique(key(near))), length(unique(near)))
  }
})

test_that("a factor channel is read by its labels", {
  p <- journeys(data.frame(id = c(1, 1, 2), ch = c("x", "y", "x"), ts = 1:3,
                           conv = c(0, 1, 0)))
  f <- p
  f$channel <- factor(f$channel, levels = c("y", "x"))
  expect_equal(markov_removal(f), markov_removal(p))
})

test_that("a touch exactly on a gap or lookback boundary is inside it", {
  t0 <- as.POSIXct("2024-05-01", tz = "UTC")
  split_at <- function(h, gap, ...) {
    ev <- data.frame(id = "a", ch = c("x", "y"), ts = t0 + c(0, h) * 3600,
                     conv = 0:1)
    p <- journeys(ev, split_on = "gap", gap = gap, ...)
    length(unique(p$path_id)) > 1L
  }
  hours <- c(1:50, 4999)
  exact <- vapply(hours, function(h) split_at(h, as.difftime(h, units = "hours")),
                  logical(1))
  expect_false(any(exact))
  expect_false(split_at(4.1, 4.1, units = "hours"))
  # One second past the gap still splits.
  past <- vapply(hours, function(h) {
    split_at(h + 1 / 3600, as.difftime(h, units = "hours"))
  }, logical(1))
  expect_true(all(past))

  ev <- data.frame(id = "a", ch = c("x", "y"), ts = c(0.1, 0.8), conv = 0:1)
  expect_equal(nrow(journeys(ev, lookback = 0.7)), 2L)
  expect_equal(nrow(journeys(ev, lookback = 0.69)), 1L)
  expect_equal(nrow(journeys(ev, lookback = Inf)), 2L)
  # The allowance is for rounding only: one unit past a huge gap still splits.
  ev$ts <- c(0, 1e9 + 1)
  p <- suppressWarnings(journeys(ev, split_on = "gap", gap = 1e9))
  expect_length(unique(p$path_id), 2L)
})

test_that("a separator that overlaps a channel name's end is refused", {
  e <- data.frame(id = c("a", "a", "b", "b"), ch = c("x >", "y", "x", "> y"),
                  ts = 1:4, conv = c(0, 1, 0, 1))
  expect_error(as_channel_paths(journeys(e), sep = " > "), "overlaps")
  expect_equal(nrow(as_channel_paths(journeys(e), sep = "|")), 2L)
})

test_that("build_paths() refuses an unknown time zone and infinite times", {
  ev <- data.frame(id = "a", ch = c("x", "y"),
                   ts = c("2024-07-01 10:00", "2024-07-01 11:00"), conv = 0:1)
  expect_error(journeys(ev, tz = "Europe/Berln"), "not a time zone")
  for (tz in c("UTC", "", "Europe/Berlin", ":Europe/Berlin", "EST5EDT")) {
    expect_no_error(journeys(ev, tz = tz))
  }
  ev$ts <- c(1, Inf)
  expect_error(journeys(ev), "infinite")
})

test_that("build_paths() reports conversions without a value", {
  e <- data.frame(id = c("a", "b"), ch = c("x", "y"), ts = 1:2, conv = 1,
                  v = c(100, NA))
  expect_message(journeys(e, value = "v"), "1 conversion event has no value")
  e$conv[2] <- 0
  expect_no_message(journeys(e, value = "v"))
})

test_that("a channel called NaN has its touches counted", {
  p <- journeys(data.frame(id = 1:3, ch = c("NaN", "NaN", "x"), ts = 1:3,
                           conv = 1))
  a <- attribute(p, rules = "first")
  expect_equal(a$touches[a$channel == "NaN"], 2)
})

# ---- recipe steps ------------------------------------------------------------

test_that("step_adstock() refuses an index of another class than in training", {
  skip_if_not_installed("recipes")
  day <- as.Date("2024-01-01") + 7 * 0:9
  tr <- data.frame(date = day, tv = 100, y = 1)
  te <- data.frame(date = as.Date("2024-03-11"), tv = 0, y = 1)
  clock <- function(d) {
    d$date <- as.POSIXct(format(d$date), tz = "UTC")
    d
  }
  fit <- function(d) {
    recipes::prep(step_adstock(recipes::recipe(y ~ ., d), tv, index = "date",
                               decay = 0.8), training = d)
  }
  a <- fit(tr)
  b <- fit(clock(tr))
  expect_error(recipes::bake(a, clock(te)), "date-time in the new data")
  expect_error(recipes::bake(b, te), "date in the new data")
  expect_equal(recipes::bake(a, te)$tv, recipes::bake(b, clock(te))$tv)
  expect_gt(recipes::bake(a, te)$tv, 70)
})

test_that("bake() reads integer64 media without bit64 loaded", {
  skip_if_not_installed("recipes")
  skip_if_not_installed("bit64")
  skip_on_cran()
  # A fresh session with an installed copy, since bit64 is loaded in this one.
  lib <- dirname(getNamespaceInfo("mediamix", "path"))
  skip_if_not(file.exists(file.path(lib, "mediamix", "Meta", "package.rds")))
  script <- tempfile(fileext = ".R")
  on.exit(unlink(script))
  libs <- normalizePath(unique(c(lib, .libPaths())), winslash = "/")
  writeLines(c(
    sprintf(".libPaths(%s)", paste(deparse(libs), collapse = "")),
    "d <- data.frame(t = 1:4, tv = 100, y = 1)",
    "s <- mediamix::step_saturation(recipes::recipe(y ~ ., d), tv)",
    "r <- recipes::prep(s, training = d)",
    "stopifnot(!isNamespaceLoaded('bit64'))",
    "new <- data.frame(t = 5:6, y = 1)",
    "# The bit pattern of the 64-bit integer 100.",
    "new$tv <- structure(rep(100 * 2^-1074, 2), class = 'integer64')",
    "cat('baked', signif(recipes::bake(r, new)$tv, 4))"
  ), script)
  out <- system2(file.path(R.home("bin"), "Rscript"), shQuote(script),
                 stdout = TRUE, stderr = FALSE)
  expect_identical(utils::tail(out, 1), "baked 0.6667 0.6667")
})

test_that("step_saturation(by =) works when the pooled reference is zero", {
  skip_if_not_installed("recipes")
  d <- expand.grid(t = 1:40, g = sprintf("g%02d", 1:25),
                   stringsAsFactors = FALSE)
  d$y <- 1
  d$tv <- ifelse(d$g == "g01", 50 + d$t, 0)
  prepped <- function(d) {
    recipes::prep(step_saturation(recipes::recipe(y ~ ., d), tv, by = "g",
                                  ref = "q95"), training = d)
  }
  expect_warning(r <- prepped(d), "pooled reference level")
  q <- unname(quantile(51:90, 0.95))
  expect_equal(recipes::tidy(r, 1)$reference, rep(q, 25))
  d$tv <- 0
  expect_error(suppressWarnings(prepped(d)), "no positive values")
})

test_that("step_saturation() learns its reference from values as baked", {
  skip_if_not_installed("recipes")
  ref <- function(tv) {
    d <- data.frame(tv = tv, y = 1)
    r <- recipes::prep(step_saturation(recipes::recipe(y ~ ., d), tv,
                                       ref = "mean"), training = d)
    recipes::tidy(r, 1)$reference
  }
  expect_equal(suppressWarnings(ref(c(NA, NA, NA, 10))), 2.5)
  expect_equal(suppressWarnings(ref(c(-10, -10, -10, 40))), 10)
})
