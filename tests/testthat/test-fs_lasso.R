# Tests for fs_lasso(). Argument validation runs before fs_require() in the
# source, so every validation test below is unconditional; anything that builds
# the design matrix or reaches glmnet::cv.glmnet() is gated on the 'glmnet' and
# 'Matrix' Suggests, plus skip_on_cran() when a model is actually fitted.

lasso_toy_data <- function(n = 10L) {
  data.frame(
    y  = as.numeric(seq_len(n)),
    x1 = as.numeric(seq_len(n)),
    x2 = as.numeric(rev(seq_len(n)))
  )
}

test_that("fs_lasso signature and defaults are stable", {
  fx <- formals(fs_lasso)
  expect_identical(
    names(fx),
    c("data", "target", "alpha", "nfolds", "standardize", "custom_folds",
      "impute", "return_model", "lambda", "seed", "verbose", "parallel",
      "n_cores")
  )
  # lambda.min stays the default; "1se" is opt-in
  expect_identical(eval(fx$lambda), c("min", "1se"))
  expect_identical(fx$alpha, 1)
  expect_identical(fx$nfolds, 5)
  expect_identical(fx$standardize, TRUE)
  expect_null(fx$custom_folds)
  # missing values are an error unless the caller opts into imputation
  expect_identical(eval(fx$impute), c("none", "mean"))
  expect_identical(fx$return_model, FALSE)
  # featR never seeds the RNG unless the caller asks for it
  expect_null(fx$seed)
  expect_identical(fx$verbose, FALSE)
  # sequential by default: no cluster is ever created
  expect_identical(fx$parallel, FALSE)
  expect_identical(fx$n_cores, 2L)
})

test_that("validation rejects bad data/target/alpha/nfolds before any Suggests are needed", {
  d <- lasso_toy_data()

  expect_error(fs_lasso(list(), "y"), "must be a data\\.frame or matrix")
  expect_error(fs_lasso(d[0, ], "y"),
               "must have at least one row and one column")
  expect_error(fs_lasso(d, 1), "'target' must be a single non-empty character string")
  expect_error(fs_lasso(d, "nope"), "Column 'nope' not found in 'data'")
  expect_error(fs_lasso(data.frame(y = as.numeric(1:5)), "y"),
               "at least one predictor column")

  d_chr <- d
  d_chr$y <- letters[seq_len(nrow(d_chr))]
  expect_error(fs_lasso(d_chr, "y"), "must be numeric")

  d_na <- d
  d_na$y[3L] <- NA
  expect_error(fs_lasso(d_na, "y"), "non-finite values")

  expect_error(fs_lasso(d, "y", alpha = 0), "numeric value in \\(0, 1\\]")
  expect_error(fs_lasso(d, "y", alpha = 1.5), "numeric value in \\(0, 1\\]")
  # glmnet::cv.glmnet() refuses nfolds < 3, so featR rejects it up front rather
  # than letting glmnet complain about an argument the caller did not set.
  expect_error(fs_lasso(d, "y", nfolds = 1), "between 3 and Inf")
  expect_error(fs_lasso(d, "y", nfolds = 2), "between 3 and Inf")
  expect_error(fs_lasso(d, "y", seed = 1.5), "single whole number")
  expect_error(fs_lasso(d, "y", return_model = "yes"), "TRUE or FALSE")
  expect_error(fs_lasso(d, "y", standardize = NA), "TRUE or FALSE")
  expect_error(fs_lasso(d, "y", impute = "median"), "should be one of")
})

test_that("a non-numeric matrix is rejected with guidance", {
  xm <- matrix(letters[1:20], nrow = 10)
  expect_error(fs_lasso(xm, "V1"), "Non-numeric matrices are not supported")
})

test_that("custom_folds with a double NA gives a clear error, not a TRUE/FALSE crash", {
  d <- lasso_toy_data(9L)
  bad <- c(1, 2, NA, 1, 2, 3, 1, 2, 3)  # double vector with a genuine NA

  cnd <- tryCatch(fs_lasso(d, "y", nfolds = 3, custom_folds = bad),
                  error = identity)
  expect_s3_class(cnd, "error")
  expect_match(conditionMessage(cnd), "fold IDs must be complete", fixed = TRUE)
  expect_false(grepl("missing value where TRUE/FALSE needed",
                     conditionMessage(cnd), fixed = TRUE))
})

test_that("gapped, oversized, mistyped, or misaligned custom_folds all error", {
  d <- lasso_toy_data(9L)

  # Fold 2 never appears: a hard error, not a warning
  expect_error(fs_lasso(d, "y", nfolds = 3,
                        custom_folds = rep(c(1L, 3L), length.out = 9)),
               "leaves some folds")
  expect_error(fs_lasso(d, "y", nfolds = 3, custom_folds = rep(1L, 9)),
               "leaves some folds")
  expect_error(fs_lasso(d, "y", nfolds = 3,
                        custom_folds = c(rep(1:3, 2), 1L, 2L, 4L)),
               "greater than 'nfolds'")
  expect_error(fs_lasso(d, "y", nfolds = 3, custom_folds = rep(1:3, 5)),
               "one entry per row")
  expect_error(fs_lasso(d, "y", nfolds = 3,
                        custom_folds = c(1.5, rep(1:2, 4))),
               "must be an integer vector")
  expect_error(fs_lasso(d, "y", nfolds = 3, custom_folds = c(0L, rep(1:2, 4))),
               "invalid IDs")
})

test_that("error messages do not carry a legacy 'Error: ' prefix", {
  d <- lasso_toy_data(8L)
  d_chr <- d
  d_chr$y <- letters[1:8]

  bad_calls <- list(
    function() fs_lasso(d_chr, "y"),
    function() fs_lasso(d, "y", alpha = 2),
    function() fs_lasso(d, "y", nfolds = 3, custom_folds = rep(c(1L, 3L), 4))
  )
  for (call_fn in bad_calls) {
    cnd <- tryCatch(call_fn(), error = identity)
    expect_s3_class(cnd, "error")
    expect_false(grepl("^Error: ", conditionMessage(cnd)))
  }
})

test_that("an all-NA predictor column is an error naming the column", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")

  d <- data.frame(y = as.numeric(20:1), x1 = as.numeric(1:20),
                  allna = rep(NA_real_, 20))
  # the all-NA check fires under either impute policy
  expect_error(fs_lasso(d, "y", nfolds = 3),
               "entirely missing \\(all NA\\).*'allna'")
  expect_error(fs_lasso(d, "y", nfolds = 3, impute = "mean"),
               "entirely missing \\(all NA\\).*'allna'")
})

test_that("impute = 'none' errors on NAs and names the offending columns", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")

  set.seed(101)
  n <- 40
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  d$y <- d$x1 + rnorm(n, sd = 0.3)
  d$x1[c(3, 17)] <- NA
  d$x2[8] <- NA

  cnd <- tryCatch(fs_lasso(d, "y", nfolds = 3), error = identity)
  expect_s3_class(cnd, "error")
  expect_match(conditionMessage(cnd), "Missing values in predictor column")
  expect_match(conditionMessage(cnd), "'x1'")
  expect_match(conditionMessage(cnd), "'x2'")
  expect_false(grepl("'x3'", conditionMessage(cnd), fixed = TRUE))
  # the message points at the fix
  expect_match(conditionMessage(cnd), "impute = ", fixed = TRUE)
})

test_that("data.frame with scattered NAs runs end-to-end under impute = 'mean' (NA regression)", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()

  set.seed(101)
  n <- 90
  d <- data.frame(
    x1  = rnorm(n),
    x2  = rnorm(n),
    x3  = rnorm(n),
    cat = sample(c("a", "b", "c"), n, replace = TRUE),
    stringsAsFactors = FALSE
  )
  d$y <- 2 * d$x1 - 3 * d$x2 + rnorm(n, sd = 0.5)
  # Scatter NAs: these rows must survive to imputation, not be dropped by
  # model.matrix() (the old path died with a "different numbers of rows" error)
  d$x1[c(3, 17, 40)] <- NA
  d$x2[c(8, 55)] <- NA
  d$x3[c(1, 30, 62, 88)] <- NA

  expect_warning(
    res <- fs_lasso(d, "y", nfolds = 3, impute = "mean", seed = 7),
    "imputed with column means"
  )
  expect_s3_class(res, "fs_result")
  expect_s3_class(res$scores, "data.frame")
  expect_identical(names(res$scores),
                   c("Variable", "Coefficient", "AbsCoefficient"))
  expect_true(is.numeric(res$details$lambda_min) &&
                length(res$details$lambda_min) == 1L)
  expect_true(is.numeric(res$details$lambda_1se) &&
                length(res$details$lambda_1se) == 1L)
  # All rows were kept: numeric columns and expanded factor levels all present
  expect_true(all(c("x1", "x2", "x3") %in% res$scores$Variable))
  expect_true(any(grepl("^cat", res$scores$Variable)))

  # and the same data is a hard error under the default policy
  expect_error(fs_lasso(d, "y", nfolds = 3, seed = 7),
               "Missing values in predictor column")
})

test_that("fs_lasso returns an fs_result with the documented shape", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()

  set.seed(202)
  n <- 120
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  d$y <- 3 * d$x1 - 2 * d$x2 + rnorm(n, sd = 0.5)

  res <- fs_lasso(d, "y", nfolds = 3, seed = 11)

  expect_s3_class(res, "fs_result")
  expect_named(res, c("selected", "scores", "method", "task", "model",
                      "details", "call"))
  expect_identical(res$method, "lasso")
  expect_identical(res$task, "regression")
  expect_true(is.character(res$selected))
  expect_identical(selected(res), res$selected)
  expect_null(res$model)

  expect_s3_class(res$scores, "data.frame")
  expect_named(res$scores, c("Variable", "Coefficient", "AbsCoefficient"))
  expect_named(res$details,
               c("lambda_min", "lambda_1se", "lambda_used", "coefficients",
                 "n_features"))
  expect_identical(res$details$n_features, nrow(res$scores))
  expect_s3_class(res$details$coefficients, "data.frame")
  expect_identical(names(res$details$coefficients),
                   c("Variable", "Coefficient", "AbsCoefficient"))

  # selected == the non-zero raw coefficients, and nothing else
  raw <- res$details$coefficients
  expect_setequal(res$selected, raw$Variable[raw$Coefficient != 0])
  expect_true(all(res$selected %in% res$scores$Variable))

  # print() works and reports the method
  expect_output(print(res), "fs_result")
  expect_output(print(res), "lasso")
})

test_that("gaussian smoke: sorted importance, stable rownames, model opt-in", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()

  set.seed(202)
  n <- 120
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  d$y <- 3 * d$x1 - 2 * d$x2 + rnorm(n, sd = 0.5)

  res <- fs_lasso(d, "y", nfolds = 3, seed = 11)

  imp <- res$scores
  expect_identical(imp$AbsCoefficient,
                   sort(imp$AbsCoefficient, decreasing = TRUE))
  expect_identical(rownames(imp), as.character(seq_len(nrow(imp))))
  expect_identical(imp$AbsCoefficient, abs(imp$Coefficient))
  # The dominant true signal should top the ranking
  expect_identical(imp$Variable[1L], "x1")

  raw <- res$details$coefficients
  expect_identical(raw$AbsCoefficient,
                   sort(raw$AbsCoefficient, decreasing = TRUE))
  expect_identical(rownames(raw), as.character(seq_len(nrow(raw))))

  res_model <- fs_lasso(d, "y", nfolds = 3, seed = 11, return_model = TRUE)
  expect_s3_class(res_model$model, "cv.glmnet")
})

test_that("scores rank on the standardized scale, details$coefficients stay raw", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()

  set.seed(909)
  n <- 150
  d <- data.frame(
    big   = rnorm(n, sd = 100),
    small = rnorm(n, sd = 1),
    noise = rnorm(n, sd = 1)
  )
  d$y <- 0.05 * d$big + 1 * d$small + rnorm(n, sd = 0.5)

  res <- fs_lasso(d, "y", nfolds = 3, seed = 5)
  raw <- res$details$coefficients
  std <- res$scores

  # the raw ranking is dominated by the narrow-scale predictor's big coefficient
  expect_identical(raw$Variable[1L], "small")
  # the standardized ranking is dominated by the wide-scale predictor
  expect_identical(std$Variable[1L], "big")

  # scores are exactly the raw coefficients times each column's SD
  sds <- vapply(d[, c("big", "small", "noise")], stats::sd, numeric(1))
  raw_v <- stats::setNames(raw$Coefficient, raw$Variable)
  std_v <- stats::setNames(std$Coefficient, std$Variable)
  expect_equal(std_v[names(raw_v)], raw_v * sds[names(raw_v)])

  # standardize = FALSE leaves the raw table as the scores
  res_raw <- fs_lasso(d, "y", nfolds = 3, standardize = FALSE, seed = 5)
  expect_identical(res_raw$scores, res_raw$details$coefficients)
})

test_that("valid custom_folds (as doubles) are accepted end-to-end", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()

  set.seed(404)
  n <- 60
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
  d$y <- d$x1 + rnorm(n, sd = 0.3)
  folds <- as.numeric(rep(1:3, length.out = n))

  res <- fs_lasso(d, "y", nfolds = 3, custom_folds = folds)
  expect_s3_class(res, "fs_result")
  expect_true(is.finite(res$details$lambda_min))
})

test_that("same seed reproduces results and the caller's RNG state is untouched", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()

  set.seed(303)
  n <- 100
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  d$y <- d$x1 - 2 * d$x3 + rnorm(n, sd = 0.4)

  set.seed(777)
  rng_before <- .Random.seed
  res1 <- fs_lasso(d, "y", nfolds = 3, seed = 99)
  expect_identical(.Random.seed, rng_before)

  res2 <- fs_lasso(d, "y", nfolds = 3, seed = 99)
  expect_identical(res1$details$lambda_min, res2$details$lambda_min)
  expect_identical(res1$details$lambda_1se, res2$details$lambda_1se)
  expect_identical(res1$scores, res2$scores)
  expect_identical(res1$details$coefficients, res2$details$coefficients)
  expect_identical(res1$selected, res2$selected)
})

test_that("unbacktick_names strips model.matrix quoting only (helper-level)", {
  expect_identical(
    featR:::unbacktick_names(c("`my var`", "`my grp`b", "x2", "grpa")),
    c("my var", "my grpb", "x2", "grpa")
  )
  expect_null(featR:::unbacktick_names(NULL))
})

test_that("non-syntactic column names are reported without backticks", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()
  i <- seq_len(60)
  d <- data.frame(`my var` = sin(i), x2 = cos(i / 2), noise = sin(i / 7),
                  check.names = FALSE)
  d$y <- 3 * d$`my var` + 2 * d$x2 + 0.05 * cos(11 * i)
  res <- fs_lasso(d, "y", seed = 1)
  expect_true("my var" %in% selected(res))
  expect_false(any(grepl("`", res$scores$Variable, fixed = TRUE)))
  expect_true(all(selected(res) %in% names(d)))
})

test_that("a single-column design matrix is a clear error, not a glmnet one", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  d <- data.frame(x = sin(1:20), y = cos(1:20))
  expect_error(fs_lasso(d, "y"), "at least two design-matrix columns")
})

test_that("lambda = '1se' selects at lambda.1se and matches cv.glmnet", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  skip_on_cran()
  set.seed(8)
  n <- 100
  X <- matrix(rnorm(n * 10), n)
  colnames(X) <- paste0("x", 1:10)
  d <- as.data.frame(X)
  d$y <- 2 * X[, 1] - X[, 2] + rnorm(n)
  folds <- rep_len(1:5, n)

  res <- fs_lasso(d, "y", custom_folds = folds, lambda = "1se")
  ref <- glmnet::cv.glmnet(X, d$y, foldid = folds)
  cf <- as.matrix(stats::coef(ref, s = "lambda.1se"))[-1L, 1L]

  expect_identical(res$details$lambda_used, "lambda.1se")
  expect_equal(res$details$lambda_1se, ref$lambda.1se)
  expect_setequal(selected(res), names(cf)[cf != 0])
  raw <- res$details$coefficients
  expect_equal(raw$Coefficient[match(names(cf), raw$Variable)], unname(cf),
               tolerance = 1e-6)

  res_min <- fs_lasso(d, "y", custom_folds = folds)
  expect_identical(res_min$details$lambda_used, "lambda.min")
  expect_true(all(selected(res) %in% selected(res_min)))
  expect_error(fs_lasso(d, "y", lambda = "max"), "should be one of")
})

test_that("unbacktick_names restores escaped control characters", {
  # REGRESSION: deparse() writes a newline in a name as "\n"; the unescape
  # dropped the backslash and reported "anb" instead of the column "a\nb".
  nms <- c("a\nb", "a\tb", "a`b", "a\\b", "`ab")
  d <- as.data.frame(stats::setNames(replicate(5, rnorm(4), simplify = FALSE),
                                     nms), check.names = FALSE)
  mm <- stats::model.matrix(~ . - 1, d)
  expect_identical(featR:::unbacktick_names(colnames(mm)), nms)
})

test_that("fs_lasso handles a nonzero constant or tiny-unit predictor", {
  skip_if_not_installed("glmnet")
  # REGRESSION: the design matrix was handed to glmnet as a sparse matrix,
  # whose standardization turns a constant column (or one whose squares
  # underflow) into a NaN lambda path; cv.glmnet() then failed with
  # "NA subscripts in x[i,j]" / "need at least two non-NA values to
  # interpolate".
  set.seed(11)
  n <- 40
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
  d$y <- 2 * d$x1 + rnorm(n)
  d$xk <- 5
  res <- fs_lasso(d, "y", nfolds = 3, seed = 1)
  expect_s3_class(res, "fs_result")
  expect_false("xk" %in% selected(res))
  expect_true("x1" %in% selected(res))

  d$xk <- rnorm(n) * 1e-300
  expect_s3_class(fs_lasso(d, "y", nfolds = 3, seed = 1), "fs_result")
})

test_that("fs_lasso keeps its housekeeping arguments last", {
  # REGRESSION: `lambda`, a method option, was appended after `n_cores`,
  # contradicting the documented convention that seed, verbose, parallel and
  # n_cores come last.
  fx <- names(formals(fs_lasso))
  expect_identical(utils::tail(fx, 4L),
                   c("seed", "verbose", "parallel", "n_cores"))
})

test_that("fs_lasso rejects duplicated column names instead of dropping a copy", {
  # REGRESSION: model.frame(~ .) kept one copy of a duplicated name, so the
  # other (here the only informative column) silently vanished from the fit
  # and the scores, and "x1" was reported with the noise copy's coefficient.
  set.seed(12)
  n <- 40
  d <- data.frame(x1 = rnorm(n), x1 = rnorm(n), x3 = rnorm(n),
                  check.names = FALSE)
  d$y <- 3 * d[[2]] + rnorm(n)
  expect_error(fs_lasso(d, "y", nfolds = 3), "duplicated: x1")
})

test_that("a factor dummy colliding with another column name is a clear error", {
  skip_if_not_installed("glmnet")
  # factor g, level b -> dummy "gb", next to a numeric column "gb": selection
  # and scores identify columns by name, so the old code selected "gb" twice
  # (once on a zero coefficient)
  i <- seq_len(60)
  d <- data.frame(g = factor(rep(c("a", "b"), 30)), gb = sin(i), z = cos(i))
  d$y <- 2 * (d$g == "b") + d$z + 0.1 * sin(7 * i)
  expect_error(fs_lasso(d, "y", seed = 1), "collide with existing columns: gb")
  # a dummy named like the target is ambiguous too
  d2 <- data.frame(a = factor(rep(c("x", "y1"), 30)), b = sin(i), c = cos(i),
                   ay1 = sin(i / 3))
  expect_error(fs_lasso(d2, "ay1", seed = 1), "collide")
})

test_that("a single-level categorical predictor is a clear, named error", {
  skip_if_not_installed("glmnet")
  i <- seq_len(30)
  d <- data.frame(y = sin(i), a = cos(i), b = sin(i / 3), f = "u")
  expect_error(fs_lasso(d, "y"), "fewer than two observed levels: 'f'")
  d$f <- factor("u")
  expect_error(fs_lasso(d, "y"), "fewer than two observed levels: 'f'")
})

test_that("the redundant first-factor dummy is not selected on a residue", {
  skip_if_not_installed("glmnet")
  skip_on_cran()
  set.seed(2)
  n <- 150
  d <- data.frame(g = factor(sample(c("lo", "hi"), n, TRUE)),
                  x1 = rnorm(n), x2 = rnorm(n))
  d$y <- 1 * (d$g == "hi") + 0.3 * d$x1 + rnorm(n)
  res <- fs_lasso(d, "y", seed = 1)
  cf <- res$details$coefficients
  # every reported non-zero coefficient is a real one, not ~1e-13 residue
  nz <- cf$Coefficient[cf$Coefficient != 0]
  expect_true(all(abs(nz) > 1e-8))
  expect_setequal(selected(res), cf$Variable[cf$Coefficient != 0])
  expect_false("glo" %in% selected(res))
  expect_false(anyDuplicated(selected(res)) > 0L)
})

test_that("round-off-constant columns are never selected; overflow is an error", {
  skip_if_not_installed("glmnet")
  skip_on_cran()
  set.seed(1)
  n <- 100
  d <- data.frame(a = rnorm(n), b = rnorm(n))
  d$y <- d$a + rnorm(n)
  # two values that both print as 0.3 (sd ~ 4e-17)
  d$roff <- ifelse(d$y > 0, 0.1 + 0.2, 0.3)
  res <- fs_lasso(d, "y", seed = 1)
  expect_false("roff" %in% selected(res))
  cf <- res$details$coefficients
  expect_identical(cf$Coefficient[cf$Variable == "roff"], 0)
  expect_true(all(abs(cf$Coefficient) < 1e6))
  # exact constants keep coefficient 0 as before
  d$k <- 5
  expect_false("k" %in% selected(fs_lasso(d, "y", seed = 1,
                                           standardize = FALSE)))

  d2 <- data.frame(a = rnorm(n) * 1e170, b = rnorm(n))
  d2$y <- d2$a / 1e170 + rnorm(n)
  expect_error(fs_lasso(d2, "y", seed = 1), "variance overflows.*: a\\.")
})

test_that("lasso no longer needs a sparse helper or Matrix directly", {
  expect_false(exists("lasso_sparse", envir = asNamespace("featR"),
                      inherits = FALSE))
  expect_identical(names(formals(featR:::lasso_fit))[1L], "x")
})

test_that("a large-offset predictor (epoch seconds) is not zeroed as constant", {
  # REGRESSION: the near-constant screen used a sqrt(eps) tolerance and
  # set a timestamp varying over ~20 s to 0, so it was never selected.
  skip_if_not_installed("glmnet")
  set.seed(11)
  n <- 120
  ts <- 1.7e9 + sample(0:20, n, replace = TRUE)
  d <- data.frame(ts = ts, z = rnorm(n))
  d$y <- (ts - 1.7e9) + rnorm(n, sd = 0.5)
  res <- fs_lasso(d, "y", seed = 1)
  expect_true("ts" %in% selected(res))
})

test_that("unused factor levels do not become design columns", {
  skip_if_not_installed("glmnet")
  d <- withr::with_seed(1, data.frame(x = rnorm(60), y = rnorm(60)))
  d$g <- factor(rep(c("u", "v", "w"), 20), levels = c("u", "v", "w", "zz"))
  expect_setequal(fs_lasso(d, "y", seed = 1)$scores$Variable,
                  c("x", "gu", "gv", "gw"))
})

test_that("literal backticks in a numeric column's name are reported as is", {
  skip_if_not_installed("glmnet")
  d <- withr::with_seed(1, data.frame(x = rnorm(60), w = rnorm(60),
                                      y = rnorm(60)))
  names(d)[2] <- "`w`"
  expect_true("`w`" %in% fs_lasso(d, "y", seed = 1)$scores$Variable)
})
