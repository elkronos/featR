# Tests for fs_mars().
#
# All argument validation in fs_mars() runs BEFORE fs_require(c("caret",
# "earth")), so those tests need no skips and run everywhere. The pure helpers
# (mars_coerce_response(), mars_importance_vector(), mars_predictor_scores())
# only need data.table, which featR Imports, so they are tested helper-level
# without skips too. Everything that reaches caret::train()/earth is gated on
# the caret and earth Suggests plus skip_on_cran(), and kept small (n <= 120,
# 3 folds, 1 repeat, n_cores = 1).

test_that("fs_mars validates arguments before requiring caret/earth", {
  d <- data.frame(y = c(1, 2, 3, 4), x = c(4, 3, 2, 1))

  expect_error(fs_mars(1L, "y"), "'data' must be a data\\.frame")
  expect_error(fs_mars(d[0, ], "y"),
               "'data' must have at least one row and one column")
  expect_error(fs_mars(d, "nope"), "Column 'nope' not found in 'data'")
  expect_error(fs_mars(d, 1), "single non-empty character string")
  expect_error(fs_mars(d, c("y", "x")), "single non-empty character string")

  # the split proportion is 'train_ratio' everywhere now
  expect_error(fs_mars(d, "y", train_ratio = 0),
               "'train_ratio' must be strictly between 0 and 1")
  expect_error(fs_mars(d, "y", train_ratio = 1),
               "'train_ratio' must be strictly between 0 and 1")
  expect_error(fs_mars(d, "y", train_ratio = 1.5),
               "'train_ratio' must be strictly between 0 and 1")
  expect_error(fs_mars(d, "y", train_ratio = "a"),
               "'train_ratio' must be a single finite number")

  expect_error(fs_mars(d, "y", degree = 0),
               "'degree' must be a vector of positive whole numbers")
  expect_error(fs_mars(d, "y", degree = 1.5),
               "'degree' must be a vector of positive whole numbers")
  expect_error(fs_mars(d, "y", degree = numeric(0)),
               "'degree' must be a vector of positive whole numbers")
  expect_error(fs_mars(d, "y", nprune = 1),
               "'nprune' must be a vector of whole numbers >= 2")
  expect_error(fs_mars(d, "y", nprune = c(3, NA)),
               "'nprune' must be a vector of whole numbers >= 2")
  expect_error(fs_mars(d, "y", tuneLength = 0),
               "'tuneLength' must be between 1 and Inf")
  expect_error(fs_mars(d, "y", search = "nope"), "'search' must be either")
  expect_error(fs_mars(d, "y", number = 1), "'number' must be between 2 and Inf")
  expect_error(fs_mars(d, "y", repeats = 0),
               "'repeats' must be between 1 and Inf")
  expect_error(fs_mars(d, "y", sample_size = 0),
               "'sample_size' must be between 1 and Inf")
  expect_error(fs_mars(d, "y", corr_cut = 1.5),
               "'corr_cut' must be between 0 and 1")
  expect_error(fs_mars(d, "y", remove_nzv = NA),
               "'remove_nzv' must be TRUE or FALSE")
  expect_error(fs_mars(d, "y", seed = 1.5), "single whole number")
  expect_error(fs_mars(d, "y", seed = "a"),
               "'seed' must be a single finite number")
  expect_error(fs_mars(d, "y", verbose = NA), "'verbose' must be TRUE or FALSE")
  expect_error(fs_mars(d, "y", n_cores = 0),
               "'n_cores' must be between 1 and Inf")
})

test_that("the arguments dropped in the API pass are rejected by matching", {
  # No skips: R rejects unmatched arguments before the body (and therefore
  # before fs_require()) ever runs.
  d <- data.frame(y = c(1, 2, 3, 4), x = c(4, 3, 2, 1))

  # 'method' is gone: fs_mars() is earth-only
  expect_error(fs_mars(d, "y", method = "earth"), "unused argument")
  # renamed
  expect_error(fs_mars(d, "y", p = 0.8), "unused argument")
  expect_error(fs_mars(d, "y", sampleSize = 100), "unused argument")
  expect_error(fs_mars(d, responseName = "y"), "unused argument")
  # folded into 'verbose'
  expect_error(fs_mars(d, "y", show_warnings = TRUE), "unused argument")
  expect_error(fs_mars(d, "y", verbose_iter = TRUE), "unused argument")
})

test_that("fs_mars signature and defaults are stable", {
  fx <- formals(fs_mars)
  expect_identical(
    names(fx),
    c("data", "target", "train_ratio", "degree", "nprune", "tuneLength",
      "search", "number", "repeats", "sample_size", "corr_cut", "remove_nzv",
      "seed", "verbose", "n_cores")
  )
  expect_identical(fx$train_ratio, 0.8)
  expect_identical(eval(fx$degree), 1:3)
  expect_identical(eval(fx$nprune), c(5, 10, 15))
  expect_identical(fx$tuneLength, 10L)
  expect_identical(fx$search, "grid")
  expect_identical(fx$number, 5)
  expect_identical(fx$repeats, 3)
  expect_identical(fx$sample_size, 10000)
  expect_identical(fx$corr_cut, 0.95)
  expect_identical(fx$remove_nzv, TRUE)
  # featR never seeds the RNG unless the caller asks for it
  expect_null(fx$seed)
  # quiet by default
  expect_identical(fx$verbose, FALSE)
  # sequential by default: no cluster is ever created
  expect_identical(fx$n_cores, 1L)
})

test_that("mars_coerce_response sanitizes factor levels without merging classes", {
  # mars_coerce_response() runs after fs_require(c("caret", "earth")) inside
  # fs_mars(), but it only needs data.table (an Import), so the level-merging
  # regression is pinned down helper-level and runs everywhere.
  dt <- data.table::data.table(
    y = factor(c("class 1", "class.1", "class 1", "class.1"),
               levels = c("class 1", "class.1")),
    x = c(1, 2, 3, 4)
  )
  out <- featR:::mars_coerce_response(dt, "y", make_factor_names = TRUE,
                                      verbose = FALSE)
  # Both labels sanitize to "class.1"; make.names(unique = TRUE) must keep them
  # apart. Which of the two gets the ".1" suffix depends on level ordering and
  # locale collation, so assert the invariant (no merging, a 1:1 relabeling)
  # rather than a specific assignment.
  expect_length(levels(out$y), 2L)
  expect_setequal(levels(out$y), c("class.1", "class.1.1"))
  labs <- as.character(out$y)
  expect_identical(labs[1L], labs[3L]) # both rows were "class 1"
  expect_identical(labs[2L], labs[4L]) # both rows were "class.1"
  expect_false(labs[1L] == labs[2L])   # the two classes stayed distinct
  expect_length(unique(out$y), 2L)

  dt_chr <- data.table::data.table(y = c("a", "b", "a", "b"), x = c(1, 2, 3, 4))
  expect_message(
    featR:::mars_coerce_response(dt_chr, "y", verbose = TRUE),
    "Coercing character target 'y' to factor"
  )
  expect_s3_class(dt_chr$y, "factor")

  dt_num <- data.table::data.table(y = c(1, 2, 3), x = c(3, 2, 1))
  out_num <- featR:::mars_coerce_response(dt_num, "y", verbose = FALSE)
  expect_true(is.numeric(out_num$y))

  dt_bad <- data.table::data.table(y = as.Date("2024-01-01") + 0:3,
                                   x = c(1, 2, 3, 4))
  expect_error(
    featR:::mars_coerce_response(dt_bad, "y", verbose = FALSE),
    "Target must be numeric \\(regression\\) or factor \\(classification\\)"
  )
})

test_that("mars_importance_vector reads caret's importance table", {
  vi <- list(importance = data.frame(Overall = c(3, 0),
                                     row.names = c("a", "b")))
  expect_identical(featR:::mars_importance_vector(vi), c(a = 3, b = 0))

  # the bare data.frame is accepted too
  expect_identical(featR:::mars_importance_vector(vi$importance),
                   c(a = 3, b = 0))

  # several numeric columns (one per class) are averaged
  vi_multi <- list(importance = data.frame(cls_a = c(2, 4), cls_b = c(4, 8),
                                           row.names = c("p", "q")))
  expect_identical(featR:::mars_importance_vector(vi_multi), c(p = 3, q = 6))

  expect_null(featR:::mars_importance_vector(NULL))
  expect_null(featR:::mars_importance_vector(list(importance = NULL)))
})

test_that("mars_predictor_scores maps encoded names back onto predictors", {
  # caret one-hot encodes factors before earth sees them, so "grpb"/"grpc"
  # belong to the predictor "grp" and the largest of the two is kept.
  imp <- c(x1 = 4, grpb = 2, grpc = 7, unrelated = 1)
  out <- featR:::mars_predictor_scores(imp, c("x1", "grp", "x2"))

  expect_identical(names(out), c("x1", "grp", "x2"))
  expect_identical(out[["x1"]], 4)
  expect_identical(out[["grp"]], 7)
  expect_identical(out[["x2"]], 0) # never used by the model

  # no importance at all: every candidate scores 0
  expect_identical(featR:::mars_predictor_scores(NULL, c("a", "b")),
                   c(a = 0, b = 0))
})

test_that("regression returns an fs_result end-to-end on data.frame and data.table", {
  skip_if_not_installed("caret")
  skip_if_not_installed("earth")
  skip_on_cran()

  set.seed(2024)
  n <- 120
  df <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  df$y <- 2 * df$x1 - df$x2 + rnorm(n, sd = 0.5)

  res_df <- fs_mars(df, "y", degree = 1, nprune = c(3, 5), number = 3,
                    repeats = 1, seed = 42, n_cores = 1)

  expect_s3_class(res_df, "fs_result")
  expect_identical(res_df$method, "mars")
  expect_identical(res_df$task, "regression")
  expect_s3_class(res_df$model, "train")
  expect_false(is.null(res_df$call))

  # documented details, all present and in order
  expect_named(res_df$details,
               c("predictions", "metrics", "confusion_matrix", "varimp",
                 "removed_predictors", "train_index", "test_data",
                 "n_features"))
  expect_named(res_df$details$metrics, c("RMSE", "MAE", "R2"))
  expect_true(all(vapply(res_df$details$metrics, is.numeric, logical(1L))))
  expect_named(res_df$details$removed_predictors, c("nzv", "corr"))
  expect_null(res_df$details$confusion_matrix) # regression
  expect_type(res_df$details$train_index, "integer")
  expect_identical(res_df$details$n_features, 3L)
  expect_gt(length(res_df$details$predictions), 0L)
  expect_identical(length(res_df$details$predictions),
                   nrow(res_df$details$test_data))

  # selection is read off the fitted model
  expect_type(res_df$selected, "character")
  expect_true(all(res_df$selected %in% c("x1", "x2", "x3")))
  expect_true("x1" %in% res_df$selected) # the dominant term
  expect_true(is.numeric(res_df$scores))
  expect_setequal(names(res_df$scores), c("x1", "x2", "x3"))
  expect_true(all(res_df$scores[res_df$selected] > 0))
  expect_true(all(res_df$scores >= 0))

  expect_output(print(res_df), "mars")

  # The regression this suite exists for: fs_split_index() flattens the matrix
  # that caret::createDataPartition(list = FALSE) returns, so subsetting the
  # internal data.table with it must not error. data.table is an Import, so no
  # extra skip is needed for this half of the test.
  dt <- data.table::as.data.table(df)
  res_dt <- fs_mars(dt, "y", degree = 1, nprune = c(3, 5), number = 3,
                    repeats = 1, seed = 42, n_cores = 1)

  expect_s3_class(res_dt, "fs_result")
  expect_s3_class(res_dt$model, "train")
  expect_named(res_dt$details$metrics, c("RMSE", "MAE", "R2"))
  # same data and same seed: the two input classes must agree
  expect_equal(res_dt$details$metrics$RMSE, res_df$details$metrics$RMSE)
  expect_identical(res_dt$selected, res_df$selected)

  # the caller's data.table is never mutated in place
  expect_identical(names(dt), c("x1", "x2", "x3", "y"))
  expect_identical(nrow(dt), 120L)
})

test_that("the same seed reproduces the result and leaves the caller's RNG alone", {
  skip_if_not_installed("caret")
  skip_if_not_installed("earth")
  skip_on_cran()

  set.seed(909)
  n <- 100
  df <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
  df$y <- df$x1 - 0.5 * df$x2 + rnorm(n, sd = 0.4)

  set.seed(1)
  invisible(stats::runif(1))
  state_before <- .Random.seed

  res1 <- fs_mars(df, "y", degree = 1, nprune = c(3, 5), number = 3,
                  repeats = 1, seed = 7, n_cores = 1)

  # a supplied seed must not disturb the caller's RNG state
  expect_identical(.Random.seed, state_before)

  res2 <- fs_mars(df, "y", degree = 1, nprune = c(3, 5), number = 3,
                  repeats = 1, seed = 7, n_cores = 1)

  expect_equal(res2$details$metrics, res1$details$metrics)
  expect_identical(res2$selected, res1$selected)
  expect_equal(res2$scores, res1$scores)
})

test_that("binary classification with non-syntactic labels runs and keeps both classes", {
  skip_if_not_installed("caret")
  skip_if_not_installed("earth")
  skip_on_cran()

  set.seed(77)
  n <- 140
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  raw_levels <- c("class 1", "class-2")
  y <- factor(ifelse(1.5 * x1 - x2 > 0, raw_levels[1L], raw_levels[2L]),
              levels = raw_levels)
  df <- data.frame(y = y, x1 = x1, x2 = x2)

  # The classes are separable by construction, so earth's internal glm emits
  # "fitted probabilities numerically 0 or 1" warnings; they are expected here
  # and only add noise to the check log.
  res <- suppressWarnings(
    fs_mars(df, "y", degree = 1, nprune = c(3, 5), number = 3,
            repeats = 1, seed = 7, n_cores = 1)
  )

  expect_s3_class(res, "fs_result")
  expect_identical(res$method, "mars")
  expect_identical(res$task, "classification")
  expect_s3_class(res$model, "train")
  expect_true(all(c("Accuracy", "Kappa") %in% names(res$details$metrics)))
  expect_true(is.numeric(res$details$metrics$Accuracy))

  cm <- res$details$confusion_matrix
  expect_true(is.table(cm) || is.matrix(cm))

  # The confusion matrix is built from the (sanitized) response levels, so it
  # is the public evidence that make.names(unique = TRUE) kept the classes apart.
  lev <- colnames(cm)
  expect_length(lev, 2L)
  expect_setequal(lev, make.names(raw_levels, unique = TRUE))
  expect_identical(anyDuplicated(lev), 0L)
  expect_identical(lev, make.names(lev))

  expect_true(all(res$selected %in% c("x1", "x2")))
  expect_setequal(names(res$scores), c("x1", "x2"))
  expect_output(print(res), "classification")
})

test_that("mars_predictor_scores strips caret's backticks before matching", {
  imp <- c(`\`my var\`` = 100, `\`my grp\`b` = 30, x2 = 5)
  out <- featR:::mars_predictor_scores(imp, c("my var", "my grp", "x2", "z"))
  expect_identical(out, c(`my var` = 100, `my grp` = 30, x2 = 5, z = 0))
})

test_that("non-syntactic predictors are selected end-to-end", {
  skip_if_not_installed("caret")
  skip_if_not_installed("earth")
  skip_on_cran()
  set.seed(5)
  n <- 120
  d <- data.frame(`x a` = rnorm(n), `g h` = sample(c("p", "q"), n, TRUE),
                  z = rnorm(n), check.names = FALSE)
  d$y <- d$`x a` + 2 * (d$`g h` == "q") + rnorm(n, sd = 0.3)
  res <- fs_mars(d, "y", degree = 1, nprune = c(5, 10), number = 3,
                 repeats = 1, seed = 1)
  expect_true(all(c("x a", "g h") %in% selected(res)))
  expect_gt(res$scores[["x a"]], 0)
})

test_that("random search works for classification even when earth is not attached", {
  skip_if_not_installed("caret")
  skip_if_not_installed("earth")
  skip_on_cran()
  # caret's random grid calls earth::earth() before caret attaches earth, and
  # earth then needs contr.earth.response on the search path.
  if ("package:earth" %in% search()) {
    suppressWarnings(detach("package:earth", character.only = TRUE))
  }
  res <- suppressWarnings(
    fs_mars(iris, "Species", search = "random", tuneLength = 2,
            number = 3, repeats = 1, seed = 1)
  )
  expect_s3_class(res, "fs_result")
  expect_identical(res$task, "classification")
})

test_that("regression metrics and predictions are plain numerics, not matrices", {
  skip_if_not_installed("caret")
  skip_if_not_installed("earth")
  set.seed(3)
  d <- data.frame(x1 = rnorm(80), x2 = rnorm(80))
  d$y <- 2 * d$x1 + rnorm(80, sd = 0.3)
  res <- fs_mars(d, "y", degree = 1, nprune = 5, number = 3, repeats = 1,
                 seed = 1)
  m <- res$details$metrics
  for (nm in c("RMSE", "MAE", "R2")) {
    expect_false(is.matrix(m[[nm]]), info = nm)
    expect_length(m[[nm]], 1L)
    expect_null(names(m[[nm]]))
  }
  expect_false(is.matrix(res$details$predictions))
  expect_true(is.numeric(res$details$predictions))
  expect_equal(m$R2, stats::cor(res$details$predictions,
                                res$details$test_data$y)^2)
})

test_that("fs_mars drops unused target levels and rejects Inf and bad names clearly", {
  # REGRESSION: an unused factor level in the target was counted as a class
  # with zero rows ("Each class must have at least two samples"); a single
  # observed class failed in caret with "dim(X) must have a positive length";
  # Inf predictors failed as "Model training failed: Stopping"; duplicated
  # names failed in earth's formula with "duplicated name ... using '.'".
  skip_if_not_installed("caret")
  skip_if_not_installed("earth")
  set.seed(8)
  n <- 60
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
  d$y <- factor(ifelse(d$x1 + rnorm(n, sd = 0.3) > 0, "yes", "no"),
                levels = c("no", "yes", "unused"))
  res <- fs_mars(d, "y", degree = 1, nprune = c(2, 4), number = 2,
                 repeats = 1, seed = 1)
  expect_s3_class(res, "fs_result")
  expect_true("x1" %in% selected(res))

  d1 <- d
  d1$y <- factor(rep("yes", n), levels = c("no", "yes"))
  expect_error(fs_mars(d1, "y", degree = 1, nprune = 2, number = 2,
                       repeats = 1), "at least two classes")

  d2 <- data.frame(x1 = rnorm(n), x2 = rnorm(n), y = rnorm(n))
  d2$x2[2] <- Inf
  expect_error(fs_mars(d2, "y", degree = 1, nprune = 2, number = 2,
                       repeats = 1), "infinite values.*x2")

  names(d2)[2] <- "x1"
  expect_error(fs_mars(d2, "y", degree = 1, nprune = 2, number = 2,
                       repeats = 1), "duplicated: x1")
})

test_that("predictors in the final earth model are selected even with GCV importance <= 0", {
  # Second-round statistical review: selection used `importance > 0`, but
  # earth's GCV importance can be negative for a predictor that the final,
  # pruned model still uses, so such predictors were silently dropped (and
  # their score floored to 0). With this seed the final model uses v1, v5 and
  # v8, and v8's GCV importance is negative.
  skip_if_not_installed("caret")
  skip_if_not_installed("earth")
  skip_on_cran()
  set.seed(5)
  n <- 80
  x <- as.data.frame(matrix(rnorm(n * 8), n))
  names(x) <- paste0("v", 1:8)
  x$y <- x$v1 + 0.3 * x$v2 + rnorm(n)
  res <- suppressWarnings(suppressMessages(
    fs_mars(x, "y", degree = 1, nprune = 8, number = 2, repeats = 1,
            seed = 5, corr_cut = 0, remove_nzv = FALSE)
  ))
  fm <- res$model$finalModel
  dirs <- fm$dirs[fm$selected.terms, , drop = FALSE]
  used <- colnames(dirs)[colSums(abs(dirs)) > 0]
  expect_setequal(res$selected, used)
  # the scenario this test exists for actually occurs
  vi <- res$details$varimp$importance
  expect_true(any(vi[intersect(used, rownames(vi)), "Overall"] <= 0))
  # a used predictor keeps its signed importance; unused ones score 0
  expect_true(all(res$scores[setdiff(names(res$scores), used)] == 0))
})

# ---- Regression tests for the fs_mars fix round ------------------------------

skip_mars_engine <- function() {
  skip_if_not_installed("caret")
  skip_if_not_installed("earth")
  skip_on_cran()
}

test_that("a column named .mars_train_idx cannot hijack the train/test split", {
  skip_mars_engine()
  set.seed(1)
  n <- 100
  d <- data.frame(a = rnorm(n), b = rnorm(n))
  d$.mars_train_idx <- rep(1:2, n / 2)
  d$y <- d$a * 2 + rnorm(n)
  res <- fs_mars(d, "y", degree = 1, nprune = c(3, 5), number = 2,
                 repeats = 1, seed = 1)
  tr <- res$details$train_index
  expect_equal(nrow(res$details$test_data), n - length(tr))
  expect_length(res$details$predictions, n - length(tr))
})

test_that("targets containing a backtick or backslash build a valid formula", {
  skip_mars_engine()
  set.seed(1)
  n <- 100
  for (nm in c("y`z", "y\\z", "y\\n")) {
    d <- data.frame(a = rnorm(n), b = rnorm(n))
    d[[nm]] <- d$a * 2 + rnorm(n)
    res <- fs_mars(d, nm, degree = 1, nprune = c(3, 5), number = 2,
                   repeats = 1, seed = 1)
    expect_s3_class(res, "fs_result")
    expect_true("a" %in% res$selected)
  }
})

test_that("a binary test split with one class gives ROC_AUC = NA, not an error", {
  skip_mars_engine()
  skip_if_not_installed("pROC")
  set.seed(1)
  n <- 60
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  d$y <- factor(c(rep("a", 56), rep("b", 4)))
  res <- suppressWarnings(
    fs_mars(d, "y", seed = 1, number = 2, repeats = 1, nprune = 2:4,
            degree = 1)
  )
  expect_s3_class(res, "fs_result")
  # the scenario: no 'b' rows held out
  expect_false("b" %in% as.character(res$details$test_data$y))
  expect_true(is.na(res$details$metrics$ROC_AUC))
  expect_null(res$details$metrics$PR_AUC)
})

test_that("random search on a factor target leaves the search path as it was", {
  skip_mars_engine()
  # make sure earth (and so its Depends) are detached first
  for (p in c("package:earth", "package:plotmo", "package:plotrix",
              "package:TeachingDemos", "package:Formula")) {
    if (p %in% search()) {
      suppressWarnings(try(detach(p, character.only = TRUE), silent = TRUE))
    }
  }
  set.seed(1)
  d <- data.frame(y = factor(sample(c("a", "b"), 80, TRUE)),
                  x1 = rnorm(80), x2 = rnorm(80), x3 = rnorm(80))
  invisible(suppressWarnings(fs_mars(d, "y", search = "random",
                                     tuneLength = 2, number = 2,
                                     repeats = 1, seed = 1)))
  # earth and its Depends (Formula, plotmo, ...) are all detached again
  expect_false(any(c("package:earth", "package:plotmo", "package:plotrix",
                     "package:TeachingDemos", "package:Formula") %in% search()))
})

test_that("classification up-sampling resolves caret without caret attached", {
  skip_if_not_installed("caret")
  ctrl <- featR:::mars_train_control(
    number = 2, repeats = 1, search = "grid",
    train = data.table::data.table(y = factor(c("a", "b", "a")), x = 1:3),
    target = "y", seed = NULL
  )
  expect_identical(ctrl$sampling$name, "up")
  expect_true(isTRUE(ctrl$sampling$first))
  # Evaluate the sampler where only base is visible -- as on a bare PSOCK
  # worker. caret's built-in "up" calls upSample() by bare name and fails.
  f <- ctrl$sampling$func
  environment(f) <- baseenv()
  x <- data.frame(x = 1:5)
  y <- factor(c("a", "a", "a", "b", "b"))
  out <- f(x, y)
  expect_identical(as.vector(table(out$y)), c(3L, 3L))
})

test_that("classification checks for e1071 before any training", {
  skip_if_not_installed("caret")
  skip_if_not_installed("earth")
  d <- data.frame(y = factor(rep(c("a", "b"), 20)), x1 = rnorm(40))
  testthat::local_mocked_bindings(
    fs_require = function(pkgs, purpose = NULL) {
      if ("e1071" %in% pkgs) stop("Package 'e1071' is required", call. = FALSE)
      invisible(TRUE)
    },
    mars_train_model = function(...) stop("training should not start")
  )
  expect_error(fs_mars(d, "y"), "Package 'e1071' is required")
  # regression does not need it
  d$y <- rnorm(40)
  expect_error(fs_mars(d, "y"), "training should not start")
})

test_that("an empty predictor set after NZV removal is a clear error", {
  skip_mars_engine()
  set.seed(1)
  d <- data.frame(y = rnorm(80), a = 1, b = c(rep(0, 79), 1))
  expect_error(fs_mars(d, "y", degree = 1, nprune = 5, repeats = 1, seed = 1),
               "No predictors remain after preprocessing.*remove_nzv = FALSE")
})

test_that("mars_predictor_scores peels the double quoting of classification fits", {
  imp <- c("`\\`x 1\\``" = 100, "`\\`b-2\\``" = 51.6, c3 = 0, noise = 8)
  out <- featR:::mars_predictor_scores(imp, c("x 1", "b-2", "c3", "noise"))
  expect_identical(out, c(`x 1` = 100, `b-2` = 51.6, c3 = 0, noise = 8))
})

test_that("non-syntactic predictors are selected for a factor target", {
  skip_mars_engine()
  set.seed(1)
  n <- 120
  d <- data.frame(`x 1` = rnorm(n), `b-2` = rnorm(n), c3 = rnorm(n),
                  noise = rnorm(n), check.names = FALSE)
  d$y <- factor(ifelse(d$`x 1` * 2 + d$`b-2` + rnorm(n) > 0, "pos", "neg"))
  res <- suppressWarnings(fs_mars(d, "y", seed = 1, degree = 1,
                                  nprune = c(5, 10), number = 3, repeats = 1))
  expect_true(all(c("x 1", "b-2") %in% res$selected))
  expect_gt(res$scores[["x 1"]], 0)
  expect_gt(res$scores[["b-2"]], 0)
})

test_that("a caret::varImp() failure warns and falls back to the model's terms", {
  skip_mars_engine()
  set.seed(1)
  n <- 150
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  d$y <- 3 * d$x1 + 2 * d$x2 + rnorm(n, sd = 0.3)
  testthat::local_mocked_bindings(
    varImp = function(...) stop("simulated varImp failure"),
    .package = "caret"
  )
  expect_warning(
    res <- fs_mars(d, "y", degree = 1, nprune = c(5, 10), number = 2,
                   repeats = 1, seed = 1),
    "simulated varImp failure"
  )
  expect_null(res$scores)
  expect_true(all(c("x1", "x2") %in% res$selected))
})

mars_quick <- function(d, ...) {
  fs_mars(d, "y", degree = 1, nprune = 5, number = 3, repeats = 1, seed = 1, ...)
}

test_that("a dummy column is credited to its own factor, not a name prefix", {
  skip_if_not_installed("caret")
  skip_if_not_installed("earth")
  # Factor x, level 10 encodes as "x10", which starts with "x1"
  d <- withr::with_seed(1, data.frame(
    x1 = rnorm(150), x = factor(sample(c("a", "10"), 150, TRUE), c("a", "10")),
    e = rnorm(150, sd = 0.3)
  ))
  d$y <- 3 * (d$x == "10") + d$e
  d$e <- NULL
  res <- mars_quick(d)
  expect_identical(selected(res), "x")
  expect_identical(res$scores[["x1"]], 0)
})

test_that("a dummy column colliding with another predictor is a clear error", {
  skip_if_not_installed("caret")
  skip_if_not_installed("earth")
  d <- withr::with_seed(1, data.frame(g = factor(sample(0:1, 60, TRUE)),
                                      g1 = rnorm(60), y = rnorm(60)))
  expect_error(mars_quick(d), "collide with existing columns: g1")
})

test_that("levels seen only in held-out rows drop those rows with a warning", {
  skip_if_not_installed("caret")
  skip_if_not_installed("earth")
  d <- withr::with_seed(1, data.frame(a = rnorm(100),
                                      ch = sample(c("p", "q"), 100, TRUE)))
  d$y <- d$a + withr::with_seed(2, rnorm(100, sd = 0.2))
  held_out <- setdiff(1:100, featR:::fs_split_index(d$y, 0.8, seed = 1))
  d$ch[held_out[1]] <- "rare"

  expect_warning(res <- mars_quick(d), "Dropped 1 test row")
  expect_length(res$details$predictions, length(held_out) - 1L)
  expect_identical(nrow(res$details$test_data), length(held_out) - 1L)

  d$ch <- factor(d$ch)
  expect_warning(res_f <- mars_quick(d), "Dropped 1 test row")
  expect_equal(res_f$details$metrics, res$details$metrics)
})

test_that("a one-level factor predictor is a clear error", {
  skip_if_not_installed("caret")
  skip_if_not_installed("earth")
  d <- withr::with_seed(1, data.frame(a = rnorm(60), y = rnorm(60)))
  d$g <- factor("only")
  expect_error(mars_quick(d, remove_nzv = FALSE), "fewer than two observed levels")
})

test_that("an explicit NA level is a level like any other", {
  train <- data.table::data.table(
    k = addNA(factor(c("m", NA, "w", "m"))), a = 1:4
  )
  test <- data.table::data.table(k = addNA(factor(c(NA, "w"))), a = 1:2)
  expect_no_warning(out <- featR:::mars_align_levels(train, test, c("k", "a")))
  expect_identical(nrow(out$test), 2L)
  expect_identical(as.integer(out$test$k), c(3L, 2L))
})
