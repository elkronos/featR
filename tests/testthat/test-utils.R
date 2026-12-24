# Tests for the shared internal utilities.

test_that("assert helpers validate correctly", {
  expect_silent(assert_string("x", "arg"))
  expect_error(assert_string(1, "arg"), "single non-empty")
  expect_error(assert_flag(NA, "flag"), "TRUE or FALSE")
  expect_error(assert_number("a", "n"), "finite number")
  expect_error(assert_number(2, "n", upper = 1), "between")
  expect_identical(assert_count(3, "k"), 3L)
  expect_error(assert_count(2.5, "k"), "whole number")
  # beyond the integer range: a clear error, not NA reaching if ()
  expect_error(assert_count(3e9, "k"), "must be at most")
  expect_error(assert_data_frame(1, "data"), "data.frame")
  expect_error(assert_target(data.frame(a = 1), "b"), "not found")
})

test_that("%||% returns first non-NULL", {
  expect_identical(NULL %||% 2, 2)
  expect_identical(1 %||% 2, 1)
})

test_that("resolve_cores is sequential by default and capped", {
  expect_identical(resolve_cores(NULL), 1L)
  expect_identical(resolve_cores(1), 1L)
  expect_lte(resolve_cores(10000), parallel::detectCores())
  expect_error(resolve_cores(0), "between")
})

test_that("local_seed is reproducible and restores prior RNG state", {
  set.seed(1)
  before <- .Random.seed
  f <- function() {
    local_seed(42)
    stats::runif(1)
  }
  a <- f()
  expect_identical(.Random.seed, before)
  b <- f()
  expect_identical(a, b)
  # NULL is a no-op
  expect_silent(local_seed(NULL))
})

test_that("as_dt copies rather than aliases", {
  dt <- data.table::data.table(a = 1:3)
  out <- as_dt(dt)
  out[, a := 99L]
  expect_identical(dt$a, 1:3)
  expect_error(as_dt(1L), "must be a data.frame")
})

test_that("fs_require errors informatively for missing packages", {
  expect_error(fs_require("definitelyNotARealPkg123"), "not installed")
  expect_true(fs_require("stats"))
})

test_that("backtick wraps only non-syntactic names", {
  expect_identical(backtick(c("ok", "not ok")), c("ok", "`not ok`"))
})

test_that("backtick escapes backslashes and backticks so the symbol round-trips", {
  # Unescaped, "a\\nb" parsed as a symbol containing a newline (a different
  # column) and "a`b" did not parse at all.
  nms <- c("a`b", "a\\nb", "x\\", "if", "1x", "a b", "ok")
  for (nm in nms) {
    f <- stats::as.formula(paste("y ~", backtick(nm)))
    expect_identical(all.vars(f)[2L], nm)
  }
  d <- data.frame(y = c(1, 3, 2, 5), x = c(1, 2, 3, 4))
  names(d)[2L] <- "a`b"
  fit <- stats::lm(stats::as.formula(paste("y ~", backtick("a`b"))), data = d)
  expect_length(stats::coef(fit), 2L)

  expect_error(backtick(c("a", "")), "non-empty and not NA")
})

test_that("local_seed rejects fractional and out-of-range seeds", {
  f <- function(s) {
    local_seed(s)
    stats::runif(1)
  }
  # previously 1.9 was silently truncated to 1, and 2^31 became NA with a
  # coercion warning followed by set.seed()'s "not a valid integer" error
  expect_error(f(1.9), "'seed' must be a whole number")
  expect_error(f(2^31), "'seed' must be at most")
  expect_error(f("a"), "single finite number")
  # negative seeds and the integer extremes are valid
  expect_identical(f(-5), f(-5))
  expect_no_warning(f(.Machine$integer.max))
  expect_no_warning(f(-.Machine$integer.max))
})

# The shared fs_result container from R/fs-result.R.

test_that("new_fs_result rejects inputs that print() and summary() cannot show", {
  new_res <- featR:::new_fs_result

  # An unnamed numeric scores vector would make summary()'s score table
  # malformed rather than raise a clear error.
  expect_error(new_res(selected = "a", scores = c(1, 2), method = "m"),
               "must be named")
  expect_silent(new_res(selected = "a", scores = c(a = 1, b = 2), method = "m"))
  # Zero-length scores need no names.
  expect_silent(new_res(selected = character(0), scores = numeric(0),
                        method = "m"))

  # A length-0 task would reach `if (is.na(x$task))` inside print().
  expect_error(new_res(selected = "a", method = "m", task = character(0)),
               "single string or NA")
  expect_silent(new_res(selected = "a", method = "m", task = NA))
  expect_silent(new_res(selected = "a", method = "m", task = NULL))
})

test_that("fs_result_n_considered prefers the recorded candidate count", {
  n_cons <- featR:::fs_result_n_considered

  # REGRESSION: some methods score only a subset of the candidates (caret's
  # varImp on an rfe object returns just the optimal-size variables), so
  # counting scores understated the candidate pool and print() reported
  # "Selected 2 of 2 features" when 4 were offered.
  partial <- featR:::new_fs_result(
    selected = c("a", "b"), scores = c(a = 2, b = 1), method = "rfe",
    details = list(n_features = 4L)
  )
  expect_identical(n_cons(partial), 4L)

  # Without a recorded count, fall back to the score count.
  no_count <- featR:::new_fs_result(
    selected = "a", scores = c(a = 2, b = 1), method = "m"
  )
  expect_identical(n_cons(no_count), 2L)

  # Neither available.
  expect_true(is.na(n_cons(featR:::new_fs_result(selected = "a", method = "m"))))
})

test_that("summary() ranks p-value scores ascending and others descending", {
  # fs_chi scores are adjusted p-values, where SMALLER is better; every other
  # method reports a strength, where larger is better.
  expect_true(featR:::fs_result_lower_is_better(
    featR:::new_fs_result(selected = "a", method = "chi")
  ))
  expect_false(featR:::fs_result_lower_is_better(
    featR:::new_fs_result(selected = "a", method = "boruta")
  ))

  chi <- featR:::new_fs_result(
    selected = "sig", method = "chi",
    scores = c(weak = 0.9, sig = 0.001, mid = 0.2)
  )
  chi_out <- utils::capture.output(summary(chi))
  score_rows <- grep("^\\s*(weak|sig|mid)\\s", chi_out, value = TRUE)
  expect_match(score_rows[1L], "sig")

  imp <- featR:::new_fs_result(
    selected = "big", method = "boruta",
    scores = c(small = 0.1, big = 9, mid = 1)
  )
  imp_out <- utils::capture.output(summary(imp))
  imp_rows <- grep("^\\s*(small|big|mid)\\s", imp_out, value = TRUE)
  expect_match(imp_rows[1L], "big")
})

test_that("summary() ranks filters that kept the low side ascending", {
  mk <- function(direction, action) {
    featR:::new_fs_result(
      selected = "lo", method = "unsupervised_missing_prop",
      scores = c(hi = 0.9, lo = 0.01, mid = 0.5),
      details = list(direction = direction, action = action)
    )
  }
  expect_true(featR:::fs_result_lower_is_better(mk("below", "keep")))
  expect_true(featR:::fs_result_lower_is_better(mk("above", "remove")))
  expect_false(featR:::fs_result_lower_is_better(mk("above", "keep")))
  expect_false(featR:::fs_result_lower_is_better(mk("below", "remove")))

  # the kept feature must lead the table, not trail it (and so survive
  # truncation to the first n rows)
  out <- utils::capture.output(summary(mk("below", "keep"), n = 1))
  rows <- grep("^\\s*(hi|lo|mid)\\s", out, value = TRUE)
  expect_length(rows, 1L)
  expect_match(rows[1L], "lo")

  # end to end: keeping the least-missing columns
  d <- data.frame(a = c(1, 2, 3, 4, 5), b = c(NA, NA, NA, 4, 5),
                  c = c(1, NA, 3, 4, 5))
  res <- fs_unsupervised(d, method = "missing_prop", threshold = 0.3,
                         direction = "below", action = "keep")
  out <- utils::capture.output(summary(res))
  rows <- grep("^\\s*(a|b|c)\\s", out, value = TRUE)
  expect_match(rows[1L], "^\\s*a\\s")
  expect_match(rows[3L], "^\\s*b\\s")
})

# Shared filter machinery from R/utils-filter.R, behind the `output` argument
# of both fs_supervised() and fs_unsupervised(). Both helpers are internal,
# hence featR:::.

test_that("filter_mask never selects an NA score, under keep or remove", {
  scores <- c(low = 0.1, undefined = NA_real_, high = 0.9)

  keep <- suppressWarnings(
    featR:::filter_mask(scores, threshold = 0.5, direction = "above",
                        action = "keep", include_equal = FALSE)
  )
  dropped <- suppressWarnings(
    featR:::filter_mask(scores, threshold = 0.5, direction = "above",
                        action = "remove", include_equal = FALSE)
  )
  expect_identical(keep, c(low = FALSE, undefined = FALSE, high = TRUE))
  # Negating the comparison must not resurrect the undefined feature.
  expect_identical(dropped, c(low = TRUE, undefined = FALSE, high = FALSE))

  expect_warning(
    featR:::filter_mask(scores, 0.5, "above", "keep"),
    "1 feature\\(s\\) had undefined scores and were excluded: undefined"
  )
  expect_warning(
    featR:::filter_mask(scores, 0.5, "above", "remove"),
    "1 feature\\(s\\) had undefined scores and were excluded: undefined"
  )
})

test_that("filter_mask's warning names at most five undefined features", {
  scores <- c(ok = 1, na1 = NA_real_, na2 = NA_real_, na3 = NA_real_,
              na4 = NA_real_, na5 = NA_real_, na6 = NA_real_)
  msg <- tryCatch(
    featR:::filter_mask(scores, 0, "above", "keep"),
    warning = function(w) conditionMessage(w)
  )
  expect_true(grepl("6 feature(s) had undefined scores", msg, fixed = TRUE))
  expect_true(grepl("na1, na2, na3, na4, na5, ...", msg, fixed = TRUE))
  expect_false(grepl("na6", msg, fixed = TRUE))

  short <- tryCatch(
    featR:::filter_mask(c(a = NA_real_, b = NA_real_, c = NA_real_),
                        0, "above", "keep"),
    warning = function(w) conditionMessage(w)
  )
  expect_true(
    grepl("3 feature(s) had undefined scores and were excluded: a, b, c",
          short, fixed = TRUE)
  )
  expect_false(grepl("...", short, fixed = TRUE))
})

test_that("filter_mask's include_equal switches strict and inclusive tests", {
  scores <- c(lo = 1, eq = 2, hi = 3)

  expect_identical(
    featR:::filter_mask(scores, 2, "above", "keep", include_equal = FALSE),
    c(lo = FALSE, eq = FALSE, hi = TRUE)
  )
  expect_identical(
    featR:::filter_mask(scores, 2, "above", "keep", include_equal = TRUE),
    c(lo = FALSE, eq = TRUE, hi = TRUE)
  )
  expect_identical(
    featR:::filter_mask(scores, 2, "below", "keep", include_equal = FALSE),
    c(lo = TRUE, eq = FALSE, hi = FALSE)
  )
  expect_identical(
    featR:::filter_mask(scores, 2, "below", "keep", include_equal = TRUE),
    c(lo = TRUE, eq = TRUE, hi = FALSE)
  )
  expect_identical(
    featR:::filter_mask(scores, 2, "above", "remove", include_equal = FALSE),
    c(lo = TRUE, eq = TRUE, hi = FALSE)
  )
  expect_identical(
    featR:::filter_mask(scores, 2, "above", "remove", include_equal = TRUE),
    c(lo = TRUE, eq = FALSE, hi = FALSE)
  )
  expect_identical(
    featR:::filter_mask(scores, 2, "below", "remove", include_equal = TRUE),
    c(lo = FALSE, eq = FALSE, hi = TRUE)
  )
  # Fully defined scores warn about nothing.
  expect_silent(featR:::filter_mask(scores, 2, "above", "keep"))
})

test_that("filter_output subsets by index, not by duplicated column name", {
  dt <- data.table::data.table(first = c(1, 2, 3), second = c(10, 20, 30))
  data.table::setnames(dt, c("dup", "dup"))
  expect_identical(names(dt), c("dup", "dup"))

  scores <- c(dup = 0.1, dup = 0.9)
  mask <- c(dup = FALSE, dup = TRUE)

  mat <- featR:::filter_output(dt, scores, mask, "matrix")
  expect_true(is.matrix(mat))
  expect_identical(dim(mat), c(3L, 1L))
  expect_equal(as.numeric(mat[, 1L]), c(10, 20, 30))

  expect_identical(featR:::filter_output(dt, scores, mask, "mask"), mask)
  expect_identical(
    unname(featR:::filter_output(dt, scores, mask, "indices")),
    2L
  )
  expect_identical(featR:::filter_output(dt, scores, mask, "names"), "dup")

  dtres <- featR:::filter_output(dt, scores, mask, "dt")
  expect_true(data.table::is.data.table(dtres))
  expect_identical(ncol(dtres), 1L)
  expect_equal(dtres[[1L]], c(10, 20, 30))

  dfres <- featR:::filter_output(dt, scores, mask, "data.frame")
  expect_identical(class(dfres), "data.frame")
  expect_equal(dfres[[1L]], c(10, 20, 30))

  lst <- featR:::filter_output(dt, scores, mask, "list")
  expect_identical(names(lst),
                   c("filtered", "mask", "indices", "names", "scores"))
  expect_equal(as.numeric(lst$filtered[, 1L]), c(10, 20, 30))
  expect_identical(lst$scores, scores)
})

test_that("filter_output shapes an empty selection for all seven out values", {
  dt <- data.table::data.table(a = c(1, 2, 3), b = c(4, 5, 6))
  scores <- c(a = 1, b = 2)
  mask <- c(a = FALSE, b = FALSE)

  mat <- featR:::filter_output(dt, scores, mask, "matrix")
  expect_true(is.matrix(mat))
  expect_identical(dim(mat), c(3L, 0L))
  # base R gives a zero-column matrix NULL dimnames, not character(0)
  expect_null(colnames(mat))

  dfres <- featR:::filter_output(dt, scores, mask, "data.frame")
  expect_identical(class(dfres), "data.frame")
  expect_identical(dim(dfres), c(3L, 0L))

  # Only the zero-column part of the "dt" shape is documented as guaranteed.
  dtres <- featR:::filter_output(dt, scores, mask, "dt")
  expect_true(data.table::is.data.table(dtres))
  expect_identical(ncol(dtres), 0L)
  expect_true(nrow(dtres) %in% c(0L, 3L))

  expect_identical(featR:::filter_output(dt, scores, mask, "mask"), mask)

  idx <- featR:::filter_output(dt, scores, mask, "indices")
  expect_type(idx, "integer")
  expect_length(idx, 0L)

  expect_identical(featR:::filter_output(dt, scores, mask, "names"),
                   character(0))

  lst <- featR:::filter_output(dt, scores, mask, "list")
  expect_identical(names(lst),
                   c("filtered", "mask", "indices", "names", "scores"))
  expect_identical(dim(lst$filtered), c(3L, 0L))
  expect_identical(lst$mask, mask)
  expect_length(lst$indices, 0L)
  expect_identical(lst$names, character(0))
  expect_identical(lst$scores, scores)
})

test_that("local_parallel_cluster restores the caller's own foreach backend", {
  skip_if_not_installed("foreach")
  skip_if_not_installed("doParallel")
  skip_on_cran()

  # A backend the caller registered themselves must survive a featR call:
  # previously it was either forced to doSEQ or left pointing at featR's
  # stopped cluster.
  user_cl <- parallel::makeCluster(1L)
  on.exit(parallel::stopCluster(user_cl), add = TRUE)
  doParallel::registerDoParallel(user_cl)
  on.exit(foreach::registerDoSEQ(), add = TRUE)

  f <- function() {
    local_parallel_cluster(2L)
    foreach::getDoParWorkers()
  }
  expect_equal(f(), 2L)

  `%dopar%` <- foreach::`%dopar%`
  # The user's one-worker cluster is registered again, and it works.
  expect_equal(foreach::getDoParWorkers(), 1L)
  res <- foreach::foreach(i = 1:2, .combine = c) %dopar% (i * 2)
  expect_equal(res, c(2, 4))
})

test_that("local_parallel_cluster falls back to sequential when nothing was registered", {
  skip_if_not_installed("foreach")
  skip_if_not_installed("doParallel")
  skip_on_cran()

  foreach::registerDoSEQ()
  f <- function() {
    local_parallel_cluster(2L)
    stop("boom")
  }
  expect_error(f(), "boom")
  expect_equal(foreach::getDoParName(), "doSEQ")
})

test_that("summary() ranks negative importance below positive importance", {
  res <- new_fs_result(
    selected = "good",
    scores = c(good = 1.0, worse_than_noise = -1.3, weak = 0.2),
    method = "randomforest"
  )
  out <- capture.output(summary(res))
  pos <- vapply(c("good", "weak", "worse_than_noise"),
                function(f) grep(paste0("^ *", f, " "), out)[1L], integer(1L))
  expect_true(all(diff(pos) > 0))
})

test_that("summary() ranks lasso's signed coefficients by magnitude", {
  res <- new_fs_result(
    selected = c("neg", "pos"),
    scores = c(pos = 0.5, neg = -2, zero = 0),
    method = "lasso"
  )
  out <- capture.output(summary(res))
  pos <- vapply(c("neg", "pos", "zero"),
                function(f) grep(paste0("^ *", f, " "), out)[1L], integer(1L))
  expect_true(all(diff(pos) > 0))
})

test_that("local_parallel_cluster leaves a never-registered session unregistered", {
  skip_if_not_installed("foreach")
  skip_if_not_installed("doParallel")
  skip_on_cran()

  # REGRESSION: restoring "nothing registered" called registerDoSEQ(), which
  # flipped getDoParRegistered() to TRUE, so user code of the form
  # `if (!getDoParRegistered()) registerDoParallel(...)` silently stayed
  # sequential after any parallel featR call.
  prev <- foreach_backend_snapshot()
  withr::defer(foreach_backend_restore(prev))
  foreach_backend_restore(NULL)
  expect_false(foreach::getDoParRegistered())

  f <- function() {
    local_parallel_cluster(2L)
    foreach::getDoParRegistered()
  }
  expect_true(f())
  expect_false(foreach::getDoParRegistered())
  expect_error((function() {
    local_parallel_cluster(2L)
    stop("boom")
  })(), "boom")
  expect_false(foreach::getDoParRegistered())
})

test_that("fs_split_index explains a one-row split in featR terms", {
  # REGRESSION: one-row data reached caret, whose "y must have at least 2
  # data points" surfaced from fs_randomforest(), fs_mars() and
  # fs_recursivefeature().
  skip_if_not_installed("caret")
  expect_error(featR:::fs_split_index(1), "At least 2 rows are needed")
  skip_if_not_installed("randomForest")
  expect_error(
    fs_randomforest(data.frame(x1 = 1, x2 = 2, y = 3), "y",
                    task = "regression", control = list(ntree = 5)),
    "At least 2 rows are needed"
  )
})

test_that("as_dt keeps a matrix's own column names", {
  m <- cbind(y = 1:3, V3 = 4:6, 7:9)
  colnames(m)[3] <- ""
  expect_identical(names(as_dt(m)), c("y", "V3", ""))
  expect_identical(names(as_dt(unname(m))), c("V1", "V2", "V3"))
})

test_that("safe_col_spread is immune to sd() over- and underflow", {
  set.seed(1)
  x <- rnorm(20)
  for (k in c(1e-170, 1, 1e170)) {
    sp <- safe_col_spread(x * k)
    expect_equal(sp$rel, sd(x) / max(abs(x)))
    expect_identical(sp$representable, k == 1)
  }
  expect_identical(safe_col_spread(rep(0, 5))$rel, 0)
})

test_that("is_numerically_constant flags round-off only, not large-offset data", {
  # REGRESSION: a sqrt(eps) default treated epoch timestamps varying by
  # seconds as constant, so several wrappers silently dropped them.
  expect_true(featR:::is_numerically_constant(c(0.3, 0.1 + 0.2, 0.3)))
  expect_true(featR:::is_numerically_constant(1 + 1e-16 * (1:10)))
  expect_false(featR:::is_numerically_constant(1.7e9 + 0:20))
  expect_false(featR:::is_numerically_constant(1.7e18 + 1e5 * (0:5)))
  expect_false(featR:::is_numerically_constant(1e-300 * (1:10)))
})

test_that("is_numerically_constant survives integer ranges wider than an integer", {
  wide <- c(-2000000000L, 2000000000L)
  expect_no_warning(out <- featR:::is_numerically_constant(wide))
  expect_false(out)
})

test_that("as_local_date keeps the calendar date of a date-time's own zone", {
  x <- as.POSIXct("2024-01-07 20:00", tz = "America/New_York")
  expect_identical(featR:::as_local_date(x), as.Date("2024-01-07"))
  expect_identical(featR:::as_local_date(as.POSIXlt(x)), as.Date("2024-01-07"))
  expect_identical(featR:::as_local_date("2024-01-07"), as.Date("2024-01-07"))
})

test_that("numeric_design matches model.matrix() on all-numeric frames", {
  d <- data.frame(a = c(1.5, NA, 3), `b c` = 1:3, check.names = FALSE)[3:1, ]
  expect_true(featR:::all_plain_numeric(d))
  ref <- stats::model.matrix(
    ~ . - 1, stats::model.frame(~ . - 1, d, na.action = stats::na.pass)
  )
  out <- featR:::numeric_design(d)
  expect_equal(unname(out), unname(ref[, ]), ignore_attr = TRUE)
  expect_identical(colnames(out), c("a", "b c"))

  d$when <- as.Date("2024-01-01") + 0:2
  expect_false(featR:::all_plain_numeric(d))
})
