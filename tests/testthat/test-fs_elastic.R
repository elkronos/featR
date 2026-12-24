# Tests for fs_elastic().
#
# Argument-type validation in fs_elastic() runs BEFORE
# fs_require(c("caret", "glmnet", "Matrix")), so those tests need no skips and
# run everywhere. Data-content checks (task inference, zero-variance
# detection, PCA sizing) happen AFTER fs_require(), so they are covered
# helper-level via featR::: (which needs no Suggests) and again through the
# public API in gated tests. Anything that reaches caret::train()/glmnet is
# gated on the caret/glmnet/Matrix Suggests, plus skip_on_cran() when a model
# is actually fitted. PCA is performed by caret inside each resample, so the
# PCA tests need no dependency beyond caret itself.

elastic_toy_data <- function() {
  data.frame(
    y  = c(1, 2, 3, 4),
    x1 = c(4, 3, 2, 1),
    x2 = c(1, 4, 2, 3)
  )
}

test_that("fs_elastic validates argument types before requiring caret/glmnet/Matrix", {
  d <- elastic_toy_data()

  expect_error(fs_elastic(1L, "y"), "'data' must be a data\\.frame")
  expect_error(fs_elastic(d[0, ], "y"),
               "'data' must have at least one row and one column")
  expect_error(fs_elastic(d, 1),
               "'target' must be a single non-empty character string")
  expect_error(fs_elastic(d, "nope"), "Column 'nope' not found in 'data'")
  expect_error(fs_elastic(d, "y", alpha_seq = "a"),
               "'alpha_seq' must be a numeric vector with values in \\[0, 1\\]")
  expect_error(fs_elastic(d, "y", alpha_seq = numeric(0)),
               "values in \\[0, 1\\]")
  expect_error(fs_elastic(d, "y", alpha_seq = c(0.5, NA)),
               "values in \\[0, 1\\]")
  expect_error(fs_elastic(d, "y", alpha_seq = 1.5), "values in \\[0, 1\\]")
  expect_error(fs_elastic(d, "y", alpha_seq = -0.1), "values in \\[0, 1\\]")
  expect_error(fs_elastic(d, "y", lambda_seq = -1),
               "'lambda_seq' must be a numeric vector of non-negative values")
  expect_error(fs_elastic(d, "y", lambda_seq = numeric(0)),
               "non-negative values")
  expect_error(fs_elastic(d, "y", lambda_seq = c(1, NA)),
               "non-negative values")
  expect_error(fs_elastic(d, "y", lambda_seq = "a"), "non-negative values")
  expect_error(fs_elastic(d, "y", metric = 1),
               "'metric' must be a single non-empty character string")
  expect_error(fs_elastic(d, "y", use_pca = NA),
               "'use_pca' must be TRUE or FALSE")
  expect_error(fs_elastic(d, "y", verbose = "yes"),
               "'verbose' must be TRUE or FALSE")
  expect_error(fs_elastic(d, "y", seed = 1.5), "single whole number")
  expect_error(fs_elastic(d, "y", seed = "a"),
               "'seed' must be a single finite number")
  expect_error(fs_elastic(d, "y", n_cores = 0),
               "'n_cores' must be between 1 and Inf")
  expect_error(fs_elastic(d, "y", n_cores = 1.5),
               "'n_cores' must be a whole number")
  expect_error(fs_elastic(data.frame(y = 1:4), "y"),
               "at least one predictor column")
})

test_that("fs_elastic signature and defaults are stable", {
  fx <- formals(fs_elastic)
  expect_identical(
    names(fx),
    c("data", "target", "alpha_seq", "lambda_seq", "trControl", "metric",
      "use_pca", "nPCs", "seed", "verbose", "n_cores")
  )
  # alpha = 0 (ridge) cannot zero a coefficient, so it is not in the default
  expect_identical(eval(fx$alpha_seq), seq(0.1, 1, by = 0.1))
  # NULL means "let glmnet pick its own path per alpha"
  expect_null(fx$lambda_seq)
  expect_null(fx$trControl)
  expect_null(fx$metric)
  expect_identical(fx$use_pca, FALSE)
  expect_null(fx$nPCs)
  # featR never seeds the RNG unless the caller asks for it
  expect_null(fx$seed)
  # quiet by default
  expect_identical(fx$verbose, FALSE)
  # sequential by default: no cluster is ever created
  expect_identical(fx$n_cores, 1L)
})

test_that("elastic_infer_task coerces responses and flags 2-value numerics (helper-level)", {
  # elastic_infer_task() runs after fs_require() inside fs_elastic(), so these
  # checks are unreachable through the public API without caret/glmnet/Matrix;
  # test the helper directly so they run everywhere.
  reg <- featR:::elastic_infer_task(c(1.5, 2.5, 3.5, 4.5))
  expect_identical(reg$task, "regression")
  expect_identical(reg$metric, "RMSE")
  expect_true(is.numeric(reg$y))

  expect_warning(
    two_valued <- featR:::elastic_infer_task(c(0, 1, 0, 1)),
    "treated as regression"
  )
  expect_identical(two_valued$task, "regression")
  expect_true(is.numeric(two_valued$y))

  expect_message(
    lgl <- featR:::elastic_infer_task(c(TRUE, FALSE, TRUE, FALSE)),
    "Logical response converted to a two-level factor"
  )
  expect_identical(lgl$task, "classification")
  expect_identical(lgl$metric, "Accuracy")
  expect_s3_class(lgl$y, "factor")
  expect_identical(levels(lgl$y), c("FALSE", "TRUE"))

  chr <- featR:::elastic_infer_task(c("a", "b", "a", "b"))
  expect_identical(chr$task, "classification")
  expect_s3_class(chr$y, "factor")

  fac <- featR:::elastic_infer_task(factor(c("a", "b", "a")))
  expect_identical(fac$task, "classification")
  expect_identical(fac$metric, "Accuracy")

  expect_error(featR:::elastic_infer_task(factor(c("a", "a"))),
               "Classification outcome must have at least 2 levels")
  expect_error(featR:::elastic_infer_task(as.Date("2024-01-01") + 0:3),
               "Unsupported response type")
})

test_that("elastic_zero_sd_cols names constant columns (helper-level)", {
  m <- cbind(a = c(1, 2, 3, 4), b = c(5, 5, 5, 5), c = c(2, 4, 6, 8))
  expect_identical(featR:::elastic_zero_sd_cols(m), "b")

  # unnamed columns fall back to positional V-names
  m_unnamed <- matrix(c(1, 2, 3, 4, 7, 7, 7, 7), nrow = 4L)
  expect_identical(featR:::elastic_zero_sd_cols(m_unnamed), "V2")

  # with fewer than two rows the variance is undefined, so nothing is reported
  expect_identical(featR:::elastic_zero_sd_cols(m[1, , drop = FALSE]),
                   character(0))
})

test_that("elastic_check_variance errors and names the offending columns", {
  ok <- cbind(a = c(1, 2, 3), b = c(3, 5, 9))
  expect_null(featR:::elastic_check_variance(ok, "model training"))

  one_bad <- cbind(a = c(1, 2, 3, 4), bad = c(5, 5, 5, 5))
  expect_error(
    featR:::elastic_check_variance(one_bad, "model training"),
    "Zero-variance predictor column detected before model training: 'bad'"
  )
  expect_error(featR:::elastic_check_variance(one_bad, "model training"),
               "Remove constant columns and retry")

  many_bad <- cbind(
    a = as.numeric(1:8),
    matrix(1, nrow = 8L, ncol = 7L,
           dimnames = list(NULL, paste0("z", 1:7)))
  )
  expect_error(
    featR:::elastic_check_variance(many_bad, "PCA with scaling"),
    "Zero-variance predictor columns detected before PCA with scaling"
  )
  # only the first five names are shown, the rest are counted
  expect_error(featR:::elastic_check_variance(many_bad, "PCA with scaling"),
               "\\(and 2 more\\)")
})

test_that("elastic_check_npcs requires nPCs strictly less than min(dim(x))", {
  x <- matrix(as.numeric(1:40), nrow = 10L, ncol = 4L)

  expect_error(featR:::elastic_check_npcs(x, NULL),
               "Please set a positive 'nPCs' when 'use_pca' is TRUE")
  expect_error(featR:::elastic_check_npcs(x, 0),
               "'nPCs' must be between 1 and Inf")
  # nPCs equal to min(dim(x)) is rejected: the bound is strict
  expect_error(featR:::elastic_check_npcs(x, 4),
               "strictly less than min\\(nrow\\(x\\), ncol\\(x\\)\\)")
  expect_error(featR:::elastic_check_npcs(x, 5),
               "strictly less than min\\(nrow\\(x\\), ncol\\(x\\)\\)")

  expect_identical(featR:::elastic_check_npcs(x, 3), 3L)
})

test_that("data-content checks surface through the public API", {
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")

  d_const <- data.frame(
    y  = as.numeric(1:20),
    x1 = as.numeric(20:1),
    x2 = rep(1, 20)
  )
  expect_error(
    fs_elastic(d_const, "y", alpha_seq = 0.5, lambda_seq = c(0.1, 1),
               n_cores = 1, verbose = FALSE),
    "Zero-variance predictor column detected before model training: 'x2'"
  )

  d_date <- data.frame(
    y  = as.Date("2024-01-01") + 0:9,
    x1 = as.numeric(1:10),
    x2 = as.numeric(c(2, 4, 1, 7, 3, 9, 5, 8, 6, 10))
  )
  expect_error(
    fs_elastic(d_date, "y", alpha_seq = 0.5, lambda_seq = c(0.1, 1),
               n_cores = 1, verbose = FALSE),
    "Unsupported response type"
  )
})

test_that("a 2-value numeric response warns through the public API", {
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()

  # The logical-response coercion is covered helper-level above: caret::train()
  # refuses the "TRUE"/"FALSE" factor levels it produces (they are reserved
  # words, so make.names() renames them), so it cannot be exercised here.
  set.seed(808)
  n <- 40
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  d$y <- rep(c(0, 1), length.out = n)
  ctrl <- caret::trainControl(method = "cv", number = 3)

  expect_warning(
    res <- fs_elastic(d, "y", alpha_seq = 0.5, lambda_seq = c(0.1, 1),
                      trControl = ctrl, n_cores = 1, verbose = FALSE, seed = 2),
    "treated as regression"
  )
  expect_identical(res$task, "regression")
})

test_that("the PCA path validates nPCs through the public API", {
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")

  set.seed(505)
  d <- data.frame(y = rnorm(20), x1 = rnorm(20), x2 = rnorm(20))

  expect_error(
    fs_elastic(d, "y", alpha_seq = 0.5, lambda_seq = c(0.1, 1),
               use_pca = TRUE, nPCs = NULL, n_cores = 1, verbose = FALSE),
    "Please set a positive 'nPCs' when 'use_pca' is TRUE"
  )
  # the predictor matrix is 20 x 2, so nPCs = 2 is not strictly less than min(dim)
  expect_error(
    fs_elastic(d, "y", alpha_seq = 0.5, lambda_seq = c(0.1, 1),
               use_pca = TRUE, nPCs = 2, n_cores = 1, verbose = FALSE),
    "strictly less than min\\(nrow\\(x\\), ncol\\(x\\)\\)"
  )
})

test_that("use_pca fits the components inside caret, not up front", {
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()

  set.seed(606)
  n <- 60
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  d$y <- 2 * d$x1 - d$x2 + rnorm(n, sd = 0.5)
  ctrl <- caret::trainControl(method = "cv", number = 3)

  res <- fs_elastic(d, "y", alpha_seq = 0.5, lambda_seq = c(0.05, 0.5),
                    trControl = ctrl, use_pca = TRUE, nPCs = 2,
                    n_cores = 1, verbose = FALSE, seed = 5)

  expect_s3_class(res, "fs_result")
  expect_true(res$details$use_pca)
  expect_identical(res$details$n_features, 2L)
  # the model saw 2 components, not the 3 raw predictors
  expect_length(res$scores, 2L)
  expect_true(all(grepl("^PC", names(res$scores))))
  expect_true(all(res$selected %in% names(res$scores)))
  # caret carries the resample-fitted preprocessing recipe on the train object
  expect_false(is.null(res$model$preProcess))
})

test_that("lambda_seq = NULL tunes over glmnet's own lambda path", {
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()

  set.seed(707)
  n <- 60
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  d$y <- 1.5 * d$x1 + rnorm(n, sd = 0.5)
  ctrl <- caret::trainControl(method = "cv", number = 3)

  res <- fs_elastic(d, "y", alpha_seq = c(0.5, 1), trControl = ctrl,
                    n_cores = 1, verbose = FALSE, seed = 9)

  expect_s3_class(res, "fs_result")
  expect_true(res$details$best_alpha %in% c(0.5, 1))
  expect_true(is.finite(res$details$best_lambda))
  # the path is scaled to the data, not the old fixed 1e-3 .. 1e3 sequence
  expect_true(all(res$model$results$lambda > 0))
  expect_true(max(res$model$results$lambda) < 100)
  expect_true("x1" %in% res$selected)
})

test_that("regression smoke run returns an fs_result with the documented shape", {
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()

  set.seed(404)
  n <- 90
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  d$y <- 2 * d$x1 - d$x2 + rnorm(n, sd = 0.5)
  alphas <- 0.5

  ctrl <- caret::trainControl(method = "cv", number = 3)

  set.seed(1)
  invisible(stats::runif(1))
  state_before <- .Random.seed

  res <- fs_elastic(
    data       = d,
    target     = "y",
    alpha_seq  = alphas,
    lambda_seq = c(0.01, 0.1, 1),
    trControl  = ctrl,
    seed       = 42,
    verbose    = FALSE,
    n_cores    = 1
  )

  # a supplied seed must not disturb the caller's RNG state
  expect_identical(.Random.seed, state_before)

  expect_s3_class(res, "fs_result")
  expect_named(res, c("selected", "scores", "method", "task", "model",
                      "details", "call"))
  expect_identical(res$method, "elastic_net")
  expect_identical(res$task, "regression")
  expect_s3_class(res$model, "train")
  expect_identical(selected(res), res$selected)

  expect_named(res$details,
               c("coef", "best_alpha", "best_lambda", "metric_name",
                 "metric_value", "use_pca", "n_features"))
  expect_identical(res$details$metric_name, "RMSE")
  expect_false(res$details$use_pca)
  expect_identical(res$details$n_features, 3L)

  expect_length(res$details$best_alpha, 1L)
  expect_true(res$details$best_alpha %in% alphas)
  expect_true(is.numeric(res$details$best_lambda))
  expect_length(res$details$best_lambda, 1L)
  expect_true(is.numeric(res$details$metric_value))
  expect_length(res$details$metric_value, 1L)

  # intercept plus the three predictors
  expect_true(nrow(res$details$coef) == 4L)

  # scores are the absolute coefficients, one per predictor, intercept dropped
  expect_true(is.numeric(res$scores))
  expect_length(res$scores, 3L)
  expect_setequal(names(res$scores), c("x1", "x2", "x3"))
  expect_true(all(res$scores >= 0))
  expect_true(all(res$selected %in% names(res$scores)))
  expect_true("x1" %in% res$selected)

  # print() works and reports the method
  expect_output(print(res), "fs_result")
  expect_output(print(res), "elastic_net")
})

test_that("fs_elastic handles a classification target end to end", {
  # COVERAGE: every prior end-to-end elastic test used a numeric target, so the
  # classification branch -- task inference, the Accuracy metric default, and
  # glmnet's multinomial/binomial coefficient shape -- had never run.
  skip_on_cran()
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")

  n <- 60L
  grp <- rep(c("neg", "pos"), each = 30)
  wobble <- rep(c(-0.2, 0.1, 0.3, -0.1, 0.2, -0.3), 10)
  d <- data.frame(
    y  = factor(grp, levels = c("neg", "pos")),
    x1 = ifelse(grp == "pos", 2, 0) + wobble,
    x2 = ifelse(grp == "pos", -1, 1) + rev(wobble),
    x3 = seq(-1, 1, length.out = n)
  )

  res <- suppressWarnings(fs_elastic(
    d, "y",
    alpha_seq = c(0, 1), lambda_seq = c(0.01, 0.1),
    seed = 3
  ))

  expect_s3_class(res, "fs_result")
  expect_identical(res$task, "classification")
  # The metric defaults to Accuracy for a factor target, not RMSE.
  expect_identical(res$details$metric_name, "Accuracy")
  expect_true(is.finite(res$details$metric_value))
  expect_true(res$details$best_alpha %in% c(0, 1))
  expect_true(res$details$best_lambda %in% c(0.01, 0.1))
  expect_s3_class(res$model, "train")
})

test_that("a winning alpha of 0 (ridge) warns that everything is selected", {
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()
  i <- seq_len(60)
  d <- data.frame(x1 = sin(i), x2 = cos(i / 2), x3 = sin(i / 7))
  d$y <- 2 * d$x1 + 0.05 * cos(11 * i)
  expect_warning(
    res <- fs_elastic(d, "y", alpha_seq = 0, lambda_seq = 0.1, seed = 1),
    "winning alpha is 0"
  )
  expect_setequal(selected(res), c("x1", "x2", "x3"))
})

test_that("non-syntactic names are reported without backticks", {
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()
  i <- seq_len(60)
  d <- data.frame(`my var` = sin(i), x2 = cos(i / 2), noise = sin(i / 7),
                  check.names = FALSE)
  d$y <- 3 * d$`my var` + 2 * d$x2 + 0.05 * cos(11 * i)
  res <- fs_elastic(d, "y", alpha_seq = 1, seed = 1)
  expect_true("my var" %in% selected(res))
  expect_true(all(names(res$scores) %in% names(d)))
})

test_that("a single-column design matrix is a clear error", {
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  d <- data.frame(x = sin(1:20), y = cos(1:20))
  expect_error(fs_elastic(d, "y"), "at least two design-matrix columns")
})

test_that("fs_elastic rejects duplicated column names instead of dropping a copy", {
  # REGRESSION: the second copy of a duplicated name never reached the model,
  # so a signal carried by it was silently lost (nothing was selected).
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  set.seed(13)
  n <- 40
  d <- data.frame(x1 = rnorm(n), x1 = rnorm(n), x3 = rnorm(n),
                  check.names = FALSE)
  d$y <- 3 * d[[2]] + rnorm(n)
  expect_error(fs_elastic(d, "y"), "duplicated: x1")
})

test_that("selected features are those non-zero at the chosen lambda, not the next knot", {
  # REGRESSION: coef() was taken by linear interpolation along the final
  # model's own lambda path (100 knots), whose knots do not coincide with the
  # tuned lambda (a 50-value grid). Every predictor that only enters at the
  # next-smaller knot then got a small interpolated coefficient and was
  # reported as selected although its coefficient at the chosen lambda is 0.
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()
  set.seed(4)
  n <- 60
  p <- 20
  d <- as.data.frame(matrix(rnorm(n * p), n))
  d$y <- rnorm(n) + d$V1
  res <- fs_elastic(d, "y", alpha_seq = c(0.5, 1), seed = 1)
  fm <- res$model$finalModel
  x <- as.matrix(d[seq_len(p)])
  exact <- glmnet::glmnet(
    x, d$y, alpha = res$details$best_alpha,
    lambda = unique(c(fm$lambda[fm$lambda > res$details$best_lambda],
                      res$details$best_lambda))
  )
  b <- exact$beta[, ncol(exact$beta)]
  expect_setequal(selected(res), names(b)[b != 0])
})

test_that("a tuned lambda one ulp below the path's start selects nothing", {
  # REGRESSION: with selectionFunction = "oneSE" the null model (the largest
  # lambda) wins on pure noise, but the tuned value came back one ulp below
  # the final path's first knot and interpolation produced coefficients of
  # ~1e-17, which were reported as selected features.
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()
  set.seed(6)
  n <- 60
  p <- 20
  d <- as.data.frame(matrix(rnorm(n * p), n))
  d$y <- rnorm(n) + d$V1
  d$V1 <- NULL
  tc <- caret::trainControl(method = "cv", number = 5,
                            selectionFunction = "oneSE")
  res <- suppressWarnings(
    fs_elastic(d, "y", alpha_seq = c(0.5, 1), seed = 1, trControl = tc)
  )
  cf <- as.vector(res$details$coef)[-1L]
  expect_true(all(cf == 0 | abs(cf) > 1e-8))
  expect_length(selected(res), 0L)
})

test_that("user resampling indices are not silently shifted by dropped NA rows", {
  # Second-round statistical review: trControl$index numbers the rows of
  # `data`, but incomplete rows were dropped first, so every index after a
  # dropped row pointed at the next observation and the resamples trained and
  # tested on the wrong rows without any signal.
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  set.seed(17)
  n <- 60
  d <- data.frame(a = rnorm(n), b = rnorm(n), c = rnorm(n))
  d$y <- d$a + rnorm(n)
  d$b[c(5, 20)] <- NA
  ctrl <- caret::trainControl(method = "cv",
                              index = list(F1 = 1:29, F2 = 30:58))
  expect_error(fs_elastic(d, "y", trControl = ctrl, seed = 1),
               "no longer refer to the rows")
  # complete data: the indices are honored as before
  ok <- suppressWarnings(
    fs_elastic(d[complete.cases(d), ], "y", trControl = ctrl, seed = 1)
  )
  expect_s3_class(ok, "fs_result")
})

test_that("zero-variance check is scale-relative and agrees for dense and sparse input", {
  # Review finding C17/C20: the sparse branch flagged tiny-scale and
  # large-offset columns as constant, the dense branch (sds == 0) let a
  # round-off-constant column through.
  skip_if_not_installed("Matrix")
  set.seed(1)
  n <- 50
  m <- cbind(small = rnorm(n) * 1e-5, big = 1e4 + rnorm(n), ok = rnorm(n),
             ts = 1.7e9 + round(rnorm(n) * 10), one_nz = c(rep(0, n - 1), 2),
             cst = rep(3, n),
             roff = rep(c(0.1 + 0.2, 0.3), length.out = n))
  sp <- Matrix::Matrix(m, sparse = TRUE)
  expect_identical(featR:::elastic_zero_sd_cols(m), c("cst", "roff"))
  expect_identical(featR:::elastic_zero_sd_cols(sp), c("cst", "roff"))
  expect_identical(featR:::elastic_zero_sd_cols(Matrix::Matrix(0, 3, 2,
                     dimnames = list(NULL, c("p", "q")))), c("p", "q"))
})

test_that("a round-off-constant predictor is rejected through the public API", {
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  set.seed(1)
  n <- 100
  d <- data.frame(a = rnorm(n), b = rnorm(n))
  d$y <- d$a + rnorm(n)
  d$roff <- ifelse(d$y > 0, 0.1 + 0.2, 0.3)
  expect_error(fs_elastic(d, "y", alpha_seq = 1, seed = 1),
               "Zero-variance predictor column detected before model training: 'roff'")
})

test_that("infinite target or predictor values are a clear error", {
  # Review finding C21: an Inf predictor was silently zeroed out.
  set.seed(1)
  n <- 30
  d <- data.frame(a = rnorm(n), b = rnorm(n))
  d$y <- d$a + rnorm(n)
  d1 <- d; d1$b[3] <- Inf
  expect_error(fs_elastic(d1, "y", alpha_seq = 1), "Inf/-Inf: b")
  d2 <- d; d2$y[3] <- -Inf
  expect_error(fs_elastic(d2, "y", alpha_seq = 1), "Inf/-Inf: y")
})

test_that("classes emptied by NA-row removal are dropped before task inference", {
  # Review findings C33/C41: the empty level survived and crashed glmnet.
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()
  set.seed(1)
  n <- 90
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  d$y <- factor(ifelse(d$x1 > 0, "hi", "lo"), levels = c("hi", "lo", "rare"))
  d$y[1:3] <- "rare"
  d$x2[1:3] <- NA
  expect_message(res <- fs_elastic(d, "y", alpha_seq = 1, seed = 1),
                 "'rare' of 'y' occur only in rows with missing")
  expect_s3_class(res, "fs_result")
  expect_identical(res$model$finalModel$classnames, c("hi", "lo"))

  d3 <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n),
                   y = factor(rep(c("a", "b", "c"), each = 30)))
  d3$x1[31:90] <- NA
  expect_error(suppressMessages(fs_elastic(d3, "y", alpha_seq = 1)),
               "at least 2 levels")
  d4 <- d3[1:61, ]
  d4$x1 <- rnorm(61)
  expect_error(fs_elastic(d4, "y", alpha_seq = 1),
               "Class\\(es\\) 'c' of 'y' have fewer than 2 complete rows")
})

test_that("trControl$indexFinal is refused when NA rows were dropped", {
  # Review finding C38.
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  set.seed(1)
  n <- 60
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  d$y <- d$x1 + rnorm(n, sd = 0.1)
  d$x2[1:10] <- NA
  tc <- caret::trainControl(method = "cv", number = 3, indexFinal = 41:50)
  expect_error(fs_elastic(d, "y", alpha_seq = 1, trControl = tc, seed = 1),
               "trControl\\$indexFinal")
})

test_that("a malformed trControl is rejected and the used metric is reported", {
  # Review finding C72.
  d <- data.frame(y = rnorm(30), a = rnorm(30), b = rnorm(30))
  expect_error(fs_elastic(d, "y", trControl = list(method = "cv")),
               "caret::trainControl\\(\\); missing field\\(s\\): number")
  expect_error(fs_elastic(d, "y", trControl = "cv"),
               "must be NULL or a list built by caret::trainControl")

  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()
  expect_warning(res <- fs_elastic(d, "y", alpha_seq = 1, metric = "MAE2",
                                   seed = 1),
                 "RMSE will be used instead")
  expect_identical(res$details$metric_name, "RMSE")
  expect_true(is.finite(res$details$metric_value))
})

test_that("a one-level categorical predictor is a clear error naming it", {
  # Review finding C69 (fs_elastic part).
  d <- data.frame(y = rnorm(30), a = rnorm(30), b = rnorm(30), f = "u")
  expect_error(fs_elastic(d, "y", alpha_seq = 1),
               "fewer than 2 distinct values: 'f'")
  d$f <- factor("u")
  expect_error(fs_elastic(d, "y", alpha_seq = 1),
               "fewer than 2 distinct values: 'f'")
})

test_that("a dummy name colliding with another column is an error", {
  # Review finding C81 (fs_elastic part).
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  set.seed(4)
  n <- 40
  d <- data.frame(g = factor(sample(c("a", "b"), n, TRUE)), gb = rnorm(n),
                  z = rnorm(n))
  d$y <- d$z + rnorm(n)
  expect_error(fs_elastic(d, "y", alpha_seq = 1), "collide with existing columns: gb")
})

test_that("classification checks for e1071 before any training (C61)", {
  # caret's classification summary (defaultSummary -> postResample) needs
  # e1071 inside every resample; the check must come first.
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  local_mocked_bindings(
    fs_require = function(pkgs, purpose = NULL) {
      if ("e1071" %in% pkgs) stop("e1071 missing (mocked)", call. = FALSE)
      invisible(TRUE)
    },
    elastic_train_models = function(...) stop("training was reached", call. = FALSE)
  )
  set.seed(2)
  d <- data.frame(y = factor(rep(c("a", "b"), 20)), x1 = rnorm(40),
                  x2 = rnorm(40))
  expect_error(fs_elastic(d, "y", alpha_seq = 1), "e1071 missing")
  # regression does not need it
  d$y <- rnorm(40)
  expect_error(fs_elastic(d, "y", alpha_seq = 1), "training was reached")
  # nor does a classification summary that does not use postResample
  d$y <- factor(rep(c("a", "b"), 20))
  ctl <- caret::trainControl(method = "cv", number = 3,
                             summaryFunction = caret::twoClassSummary,
                             classProbs = TRUE)
  expect_error(fs_elastic(d, "y", alpha_seq = 1, trControl = ctl,
                          metric = "ROC"),
               "training was reached")
})

test_that("the all-numeric shortcut gives the same fit as the formula path", {
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  d <- withr::with_seed(1, as.data.frame(matrix(rnorm(80 * 4), 80)))
  names(d)[2] <- "odd name"
  d$y <- d$V1 + withr::with_seed(2, rnorm(80))
  d$V3[5] <- NA
  fit <- function() fs_elastic(d, "y", alpha_seq = c(0.5, 1), seed = 1)
  fast <- fit()
  testthat::local_mocked_bindings(all_plain_numeric = function(x) FALSE)
  slow <- fit()
  expect_equal(fast$scores, slow$scores)
  expect_identical(fast$selected, slow$selected)
  expect_equal(fast$details$metric_value, slow$details$metric_value)
})

test_that("unused predictor levels do not become design columns", {
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  d <- withr::with_seed(1, data.frame(x = rnorm(60), y = rnorm(60)))
  g <- rep(c("u", "v", "w"), 20)
  fit <- function(g, d2 = d) {
    names(fs_elastic(cbind(d2, g = g), "y", alpha_seq = 1, seed = 1)$scores)
  }
  expect_identical(fit(factor(g, levels = c("u", "v", "w", "zz"))),
                   c("x", "gv", "gw"))
  expect_identical(fit(factor(g, levels = c("aa", "u", "v", "w"))),
                   c("x", "gv", "gw"))
  # a level seen only in a row dropped for another column's NA
  d$x[7] <- NA
  g[7] <- "zz"
  expect_identical(fit(g, d), c("x", "gv", "gw"))
})

test_that("an I() numeric target is regression, with or without factors", {
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  d <- withr::with_seed(2, data.frame(a = rnorm(60), i = rnorm(60)))
  d$y <- d$a + withr::with_seed(3, rnorm(60))
  plain <- fs_elastic(d, "y", alpha_seq = 1, seed = 1)
  d$y <- I(d$y)
  expect_identical(fs_elastic(d, "y", alpha_seq = 1, seed = 1)$scores,
                   plain$scores)
})

test_that("dropping unused levels keeps an explicit NA level", {
  skip_if_not_installed("caret")
  skip_if_not_installed("glmnet")
  d <- withr::with_seed(1, data.frame(x = rnorm(60), y = rnorm(60)))
  d$g <- factor(rep(c("u", "v", NA), 20), levels = c("u", "v", "zz", NA),
                exclude = NULL)
  expect_identical(
    names(fs_elastic(d, "y", alpha_seq = 1, seed = 1)$scores),
    c("x", "gv", "gNA")
  )
})
