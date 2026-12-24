# Bayesian feature selection via brms model comparison.
# brms, loo, and pbapply are Suggests and are only touched at run time.

###############################################################################
# Helpers
###############################################################################

# Columns bayes_add_metrics_to_data() appends to the modeling data.
bayes_metric_columns <- c("fitted_values", "residuals", "abs_residuals",
                          "squared_residuals")

#' Validate data columns and types for fs_bayes()
#'
#' Checks that the target, predictor, and (if provided) date columns exist
#' in the data. Performs minimal family-aware checks on the target.
#'
#' @param data A data.frame or data.table.
#' @param target Character. Name of the target column.
#' @param predictors Character vector. Names of predictor columns.
#' @param date_col Character or NULL. Name of the date column.
#' @param brm_family A model family used for basic type checks.
#' @return Invisibly TRUE if validation passes.
#' @noRd
bayes_validate_data <- function(data,
                                target,
                                predictors,
                                date_col = NULL,
                                brm_family = stats::gaussian()) {
  if (!target %in% names(data)) {
    stop("Response column '", target, "' not found in data.")
  }
  if (length(predictors) < 1L) {
    stop("At least one predictor column must be provided.")
  }
  if (any(!predictors %in% names(data))) {
    missing_preds <- predictors[!predictors %in% names(data)]
    stop("Missing predictor columns: ", paste(missing_preds, collapse = ", "))
  }
  if (target %in% predictors) {
    stop("'target' must not also appear in 'predictors'; otherwise one ",
         "candidate model regresses '", target, "' on itself.")
  }
  # brms refuses such names, which would make every candidate fit fail.
  model_vars <- c(target, predictors)
  bad <- model_vars[model_vars != make.names(model_vars) |
                      model_vars %in% c(".", "...") |
                      grepl("^[.]{2}[0-9]+$", model_vars) |
                      grepl("__", model_vars, fixed = TRUE) |
                      grepl("_$", model_vars)]
  # brms reserves the name for the intercept.
  bad <- c(bad, intersect(predictors, "Intercept"))
  if (length(bad) > 0L) {
    stop("brms cannot use these column names: ",
         paste0("'", bad, "'", collapse = ", "),
         ". Rename them to syntactic names without a trailing '_' or a '__' ",
         "('Intercept' is reserved).",
         call. = FALSE)
  }
  if (!is.null(date_col) && !date_col %in% names(data)) {
    stop("Date column '", date_col, "' not found in data.")
  }
  # A repeated predictor produced duplicate candidate models (and an
  # "x1 + x1" formula), counted twice towards the search.
  if (anyDuplicated(predictors) > 0L) {
    stop("'predictors' must not contain duplicates; repeated: ",
         paste(unique(predictors[duplicated(predictors)]), collapse = ", "),
         ".", call. = FALSE)
  }
  # Columns are looked up by name, so a duplicated name silently used the
  # first copy only.
  used <- c(target, predictors, date_col)
  dup_used <- intersect(used, names(data)[duplicated(names(data))])
  if (length(dup_used) > 0L) {
    stop("'data' has duplicated column names among the columns used: ",
         paste(dup_used, collapse = ", "), ". Rename the duplicates first.",
         call. = FALSE)
  }
  # date_col adds a column named "iso_week_id" by reference, which silently
  # overwrote a user column of that name -- including the target, which the
  # search then regressed on its own replacement.
  if (!is.null(date_col) && "iso_week_id" %in% used) {
    stop("With 'date_col', fs_bayes() adds a predictor named 'iso_week_id', ",
         "which would overwrite the column of that name used as the target, ",
         "a predictor, or the date column. Rename that column first.",
         call. = FALSE)
  }

  # A family object is a list carrying a single character `family`. Passing the
  # generator without parentheses (brms::bernoulli rather than
  # brms::bernoulli()) is a common slip and otherwise dies with the opaque
  # "object of type 'closure' is not subsettable".
  if (!is.list(brm_family) ||
      !is.character(brm_family$family) ||
      length(brm_family$family) != 1L ||
      is.na(brm_family$family)) {
    stop("'brm_family' must be a family object carrying a single character ",
         "'family' element, such as stats::gaussian() or brms::bernoulli(). ",
         "Note the parentheses: the function itself (for example ",
         "brms::bernoulli) is not a family object.", call. = FALSE)
  }

  # The fitted-metric columns are added to details$data by reference; a
  # used column of the same name was silently overwritten there.
  clash <- intersect(used, bayes_metric_columns)
  if (length(clash) > 0L) {
    stop("fs_bayes() appends columns named ",
         paste(bayes_metric_columns, collapse = ", "),
         " to the returned data, which would overwrite the column(s) used as ",
         "the target, a predictor, or the date column: ",
         paste(clash, collapse = ", "), ". Rename them first.", call. = FALSE)
  }

  # Minimal sanity checks re: family/response
  fam <- brm_family$family
  y <- data[[target]]

  if (identical(fam, "gaussian") && !is.numeric(y)) {
    stop(
      "gaussian() family requires a numeric response; got class: ",
      paste(class(y), collapse = "/")
    )
  }

  if (identical(fam, "bernoulli")) {
    uy <- unique(stats::na.omit(y))
    if (!is.numeric(y) && !is.logical(y)) {
      stop("bernoulli() family expects binary numeric or logical response.")
    }
    if (length(uy) > 2L || !all(uy %in% c(0, 1, TRUE, FALSE))) {
      stop("bernoulli() family expects values in {0,1} (or logical).")
    }
  }

  invisible(TRUE)
}

#' Map a brms family to a featR task label
#'
#' Only the families whose response is unambiguously categorical are reported
#' as classification; everything else (including unrecognised or malformed
#' family objects) falls back to "regression", which is what `fs_bayes()`
#' assumes by default.
#'
#' @param brm_family A family object accepted by brms::brm().
#' @return "classification" or "regression".
#' @noRd
bayes_task_from_family <- function(brm_family) {
  fam <- tryCatch(brm_family$family, error = function(e) NULL)
  if (is.null(fam) || !is.character(fam) || length(fam) != 1L || is.na(fam)) {
    return("regression")
  }
  categorical <- c("bernoulli", "binomial", "beta_binomial", "categorical",
                   "multinomial", "cumulative", "sratio", "cratio", "acat")
  if (fam %in% categorical) "classification" else "regression"
}

#' Add ISO week feature from a date column
#'
#' Converts the date column to Date class if needed, adds "iso_week_id"
#' (ISO year * 100 + ISO week) to the data.table, and appends it to the
#' predictors. Note: iso_week_id later enters the models as a continuous
#' covariate, which is a rough encoding of seasonality.
#'
#' @param data A data.table (modified by reference).
#' @param date_col Character. Name of the date column.
#' @param predictors Character vector. Current predictor columns.
#' @return A list with updated `data` and `predictors`.
#' @noRd
bayes_add_week_feature <- function(data, date_col, predictors) {
  if (!inherits(data[[date_col]], "Date")) {
    x <- data[[date_col]]
    if (is.factor(x)) x <- as.character(x)
    as_date <- if (inherits(x, "POSIXt")) {
      as_local_date(x)
    } else if (is.character(x)) {
      # as.Date() reads "01/02/2024" as year 1, so insist on a year-first
      # layout with a four-digit year; anything else becomes NA.
      x <- trimws(x)
      iso <- grepl("^[0-9]{4}[-/][0-9]{1,2}[-/][0-9]{1,2}([^0-9]|$)", x)
      as.Date(ifelse(iso, gsub("/", "-", x, fixed = TRUE), NA_character_),
              format = "%Y-%m-%d")
    } else {
      # as.Date(20240102) is a day count from 1970, not 2 January 2024.
      stop(sprintf(paste(
        "Date column '%s' could not be converted to Date: it is %s, not a",
        "date, a date-time, or text."
      ), date_col, class(x)[1L]), call. = FALSE)
    }
    if (all(is.na(as_date))) {
      stop(sprintf(paste(
        "Date column '%s' could not be converted to Date: text dates must be",
        "written year first, such as \"2024-01-31\"."
      ), date_col), call. = FALSE)
    }
    data.table::set(data, j = date_col, value = as_date)
  }

  iso_year <- as.integer(strftime(data[[date_col]], "%G"))
  iso_week <- as.integer(strftime(data[[date_col]], "%V"))

  data.table::set(data, j = "iso_week_id", value = iso_year * 100L + iso_week)
  predictors <- unique(c(predictors, "iso_week_id"))

  list(data = data, predictors = predictors)
}

#' Generate predictor combinations
#'
#' Enumerates every non-empty subset up to `max_comb_size` when that is
#' feasible, and otherwise draws a random sample of distinct subsets *without*
#' enumerating them.
#'
#' The distinction matters: the number of subsets is `sum(choose(n, k))` over
#' the allowed sizes, which passes a billion by about 30 predictors. Building
#' that list only to sample a few hundred from it exhausts memory, so
#' `sample_combinations` would fail at exactly the scale it exists to handle.
#' The sampled path instead draws a size `k` with probability proportional to
#' `choose(n, k)` -- which makes every subset equally likely -- then draws the
#' `k` members directly, keying each draw to reject duplicates.
#'
#' @param predictors Character vector of predictor names.
#' @param max_comb_size Integer or NULL. Maximum subset size. If NULL, uses
#'   `length(predictors)`. Must be at least 1 if non-NULL.
#' @param sample_combinations Integer or NULL. If not NULL, return at most this
#'   many subsets, sampled without enumeration when the full set is larger.
#' @param seed Optional seed for the sampling step, applied locally and
#'   restored on exit (see local_seed()). Default NULL: never seeds.
#' @param max_enumerate Ceiling on how many subsets will be materialized when
#'   no sample size was requested. Above it the caller is told to set a bound
#'   rather than being allowed to exhaust memory.
#' @return A list of character vectors (predictor subsets).
#' @noRd
bayes_generate_predictor_combinations <- function(predictors,
                                                  max_comb_size = NULL,
                                                  sample_combinations = NULL,
                                                  seed = NULL,
                                                  max_enumerate = 1e5) {
  n <- length(predictors)
  if (n < 1L) {
    stop("'predictors' must contain at least one predictor.")
  }

  if (!is.null(max_comb_size)) {
    max_comb_size <- assert_count(max_comb_size, "max_comb_size")
    max_comb_size <- min(max_comb_size, n)
  } else {
    max_comb_size <- n
  }
  if (!is.null(sample_combinations)) {
    sample_combinations <- assert_count(sample_combinations,
                                        "sample_combinations")
  }

  sizes <- seq_len(max_comb_size)
  # choose() returns doubles, so this stays finite far past the point where
  # the subsets themselves could be held in memory.
  size_counts <- choose(n, sizes)
  total <- sum(size_counts)

  # Exhaustive path: the caller wants everything, or everything is fewer than
  # the sample they asked for. Preserves the historical enumeration order.
  if (is.null(sample_combinations) || total <= sample_combinations) {
    if (total > max_enumerate) {
      stop(sprintf(
        paste0(
          "%.0f predictor combinations would have to be enumerated, which ",
          "will exhaust memory. Reduce 'max_comb_size' (currently %d) or set ",
          "'sample_combinations' to search a random subset instead."
        ),
        total, max_comb_size
      ), call. = FALSE)
    }
    comb_list <- lapply(
      X = sizes,
      FUN = function(i) utils::combn(predictors, i, simplify = FALSE)
    )
    return(unlist(comb_list, recursive = FALSE))
  }

  # Sampled path: draw distinct subsets directly, never building the full set.
  local_seed(seed)
  out <- vector("list", sample_combinations)
  seen <- new.env(hash = TRUE, parent = emptyenv())
  found <- 0L
  attempts <- 0L
  max_attempts <- 50L * sample_combinations + 1000L

  while (found < sample_combinations && attempts < max_attempts) {
    attempts <- attempts + 1L
    # sample.int() on the index avoids sample()'s length-1 "sample from 1:x"
    # trap, and normalizes `prob` itself.
    k <- sizes[sample.int(length(sizes), size = 1L, prob = size_counts)]
    idx <- sort(sample.int(n, size = k))
    key <- paste(idx, collapse = ",")
    if (exists(key, envir = seen, inherits = FALSE)) {
      next
    }
    assign(key, TRUE, envir = seen)
    found <- found + 1L
    out[[found]] <- predictors[idx]
  }

  if (found < sample_combinations) {
    stop(sprintf(
      paste0(
        "Could only draw %d distinct predictor combinations out of the %d ",
        "requested in %d attempts. Lower 'sample_combinations' or raise ",
        "'max_comb_size' to widen the pool."
      ),
      found, sample_combinations, attempts
    ), call. = FALSE)
  }

  out
}

#' Fit a Bayesian model using brms
#'
#' Applies featR's defaults (iter = 2000, adapt_delta = 0.99,
#' max_treedepth = 15, refresh = 0) and then lets `brm_args` override any of
#' them; `warmup` is left to brms' own default of iter / 2. Fitting warnings
#' (divergent transitions, R-hat, low ESS, ...) never abort the fit: they are
#' muffled so that a search over many models does not bury the console, but
#' they are recorded and returned so that `fs_bayes()` can report them, and
#' logged immediately when `verbose`. A fit that errors returns a NULL model so
#' that the remaining combinations still run.
#'
#' @param data A data.frame or data.table containing the data.
#' @param formula_str Character. The model formula as a string.
#' @param brm_family A model family accepted by brms::brm().
#' @param prior A brms prior specification, or NULL.
#' @param brm_args List. Additional arguments for brms::brm().
#' @param verbose Logical. Print progress and warnings.
#' @return A list with `model` (the fitted brms model, or NULL if fitting
#'   failed), `warnings` (character vector of the muffled warning messages)
#'   and `error` (the brm() error message when fitting failed, else NULL).
#' @noRd
bayes_fit_model <- function(data,
                            formula_str,
                            brm_family,
                            prior,
                            brm_args,
                            verbose = FALSE) {
  if (verbose) {
    message("Fitting model: ", formula_str)
  }

  default_args <- list(
    formula = stats::as.formula(formula_str),
    data    = data,
    family  = brm_family,
    prior   = prior,
    iter    = 2000,
    control = list(adapt_delta = 0.99, max_treedepth = 15),
    refresh = 0
  )

  model_args <- utils::modifyList(default_args, brm_args)

  # If using fixed_param, remove control settings, as they are not relevant
  if (!is.null(model_args$algorithm) && identical(model_args$algorithm, "fixed_param")) {
    model_args$control <- NULL
  }

  fit_warnings <- character(0)
  fit_error <- NULL
  model <- tryCatch({
    # Record and (optionally) log warnings, but do not fail the fit because
    # of them. They used to be discarded outright, so a selected model with
    # divergences or unconverged chains was returned without any signal.
    withCallingHandlers(
      do.call(brms::brm, model_args),
      warning = function(w) {
        fit_warnings <<- c(fit_warnings, conditionMessage(w))
        if (verbose) {
          message("Warning [", formula_str, "]: ", conditionMessage(w))
        }
        invokeRestart("muffleWarning")
      }
    )
  }, error = function(e) {
    # Kept, so that fs_bayes() can quote it: discarding it forced a re-run of
    # the whole search with verbose = TRUE just to learn why fits failed.
    fit_error <<- conditionMessage(e)
    if (verbose) {
      message("Error [", formula_str, "]: ", conditionMessage(e))
    }
    NULL
  })

  if (!is.null(model) && verbose) {
    message("Successfully fitted: ", formula_str)
  }

  list(model = model, warnings = fit_warnings, error = fit_error)
}

#' Is this a two-dimensional draws summary with an Estimate column?
#'
#' `fitted.brmsfit()` returns an n x summary matrix for univariate families,
#' but a 3-D array for categorical, multinomial, and multivariate responses.
#' Only the matrix form can be reduced to one fitted value per row.
#'
#' @param x The result of `fitted()` or `residuals()` on a brmsfit.
#' @return `TRUE` when `x[, "Estimate"]` is meaningful.
#' @noRd
bayes_is_estimate_matrix <- function(x) {
  d <- dim(x)
  !is.null(d) && length(d) == 2L &&
    !is.null(colnames(x)) && "Estimate" %in% colnames(x)
}

#' Append fitted metrics to data
#'
#' Adds fitted values and residual-based metrics to the data.table.
#'
#' For families whose `fitted()` is a 3-D array -- categorical, multinomial,
#' and multivariate responses -- there is no single fitted value per row on the
#' response scale, so no residual can be formed and in-sample MAE/RMSE are
#' undefined. Those families are supported: the columns are not added
#' and the caller reports `NA` metrics, rather than the function failing.
#'
#' @param data A data.table (modified by reference).
#' @param model A brmsfit object.
#' @param verbose Logical; explain when metrics are unavailable.
#' @return The data.table. When the family permits it, with the added columns
#'   `fitted_values`, `residuals`, `abs_residuals`, `squared_residuals`;
#'   otherwise unchanged.
#' @noRd
bayes_add_metrics_to_data <- function(data, model, verbose = FALSE) {
  fitted_raw <- stats::fitted(model)
  resid_raw  <- stats::residuals(model)

  if (!bayes_is_estimate_matrix(fitted_raw) ||
      !bayes_is_estimate_matrix(resid_raw)) {
    if (isTRUE(verbose)) {
      message(
        "This family's fitted values are not a single draws summary per row ",
        "(categorical, multinomial, and multivariate responses give a 3-D ",
        "array), so residuals and in-sample MAE/RMSE are undefined and are ",
        "reported as NA. Model selection is unaffected."
      )
    }
    return(data)
  }

  fitted_vals <- as.numeric(fitted_raw[, "Estimate"])
  resid_vals  <- as.numeric(resid_raw[, "Estimate"])

  data[, `:=`(
    fitted_values     = fitted_vals,
    residuals         = resid_vals,
    abs_residuals     = abs(resid_vals),
    squared_residuals = resid_vals^2
  )]

  data
}

#' Evaluate a predictor combination
#'
#' Fits and scores a model (LOO when applicable). The `loo` object itself is
#' returned alongside its elpd estimate so that `loo::loo_compare()` can be
#' run across every successful fit.
#'
#' @param preds Character vector of predictor names for this combination.
#' @param data A data.table.
#' @param target Name of the target column.
#' @param brm_family A model family accepted by brms::brm().
#' @param prior A brms prior specification, or NULL.
#' @param brm_args List. Additional arguments for brms::brm().
#' @param verbose Logical.
#' loo's own Pareto-k warnings are muffled (they would name every model
#' "model") and summarized instead as `n_bad_k`, the number of observations
#' with a Pareto k above 0.7, for which the PSIS estimate of that
#' observation's contribution to elpd_loo is unreliable.
#'
#' @return A list with elements preds, model, loo, loo_val, formula_str,
#'   fit_warnings (character), n_bad_k (integer, `NA` without a loo),
#'   fit_error (brm() error message or NULL) and loo_error (loo() error
#'   message, or a note that elpd_loo was not finite, or NULL). loo() runs
#'   on `brm_args$cores` cores (1 when unset), never on getOption("mc.cores").
#' @noRd
bayes_evaluate_combination <- function(preds,
                                       data,
                                       target,
                                       brm_family,
                                       prior,
                                       brm_args,
                                       verbose = FALSE) {
  formula_str <- paste0(
    backtick(target), " ~ ",
    paste(backtick(preds), collapse = " + ")
  )
  fit <- bayes_fit_model(
    data        = data,
    formula_str = formula_str,
    brm_family  = brm_family,
    prior       = prior,
    brm_args    = brm_args,
    verbose     = verbose
  )
  model <- fit$model

  loo_obj <- NULL
  loo_val <- NA_real_
  n_bad_k <- NA_integer_
  loo_error <- NULL
  loo_cores <- if (is.null(brm_args$cores)) 1L else brm_args$cores

  if (!is.null(model)) {
    if (!is.null(brm_args$algorithm) && identical(brm_args$algorithm, "fixed_param")) {
      if (verbose) {
        message("Skipping LOO for fixed_param algorithm: ", formula_str)
      }
    } else {
      loo_obj <- tryCatch(
        withCallingHandlers(
          # Pin loo's cores to the brms core budget: loo otherwise defaults to
          # getOption("mc.cores"), which oversubscribed the machine (and every
          # parallel_combinations worker) for users who set that option.
          loo::loo(model, cores = loo_cores),
          warning = function(w) {
            if (verbose) {
              message("LOO warning [", formula_str, "]: ", conditionMessage(w))
            }
            invokeRestart("muffleWarning")
          }
        ),
        error = function(e) {
          loo_error <<- conditionMessage(e)
          if (verbose) {
            message("LOO failed [", formula_str, "]: ", conditionMessage(e))
          }
          NULL
        }
      )
      if (!is.null(loo_obj)) {
        loo_val <- tryCatch(
          loo_obj$estimates["elpd_loo", "Estimate"],
          error = function(e) NA_real_
        )
        if (!is.finite(loo_val)) {
          loo_error <- "loo() returned no finite elpd_loo estimate."
        }
        k <- loo_obj$diagnostics$pareto_k
        if (is.numeric(k)) {
          n_bad_k <- sum(k > 0.7, na.rm = TRUE)
        }
      }
    }
  }

  list(
    preds        = preds,
    model        = model,
    loo          = loo_obj,
    loo_val      = loo_val,
    formula_str  = formula_str,
    fit_warnings = fit$warnings,
    n_bad_k      = n_bad_k,
    fit_error    = fit$error,
    loo_error    = loo_error
  )
}

#' Summarize sampler and PSIS diagnostics as at most two warnings
#'
#' Per-fit warnings are muffled during the search, so without this summary a
#' selected model with divergent transitions, unconverged chains or
#' unreliable PSIS-LOO estimates would be returned silently.
#'
#' @param results List of `bayes_evaluate_combination()` results (non-list
#'   entries, from crashed workers, are ignored).
#' @param chosen Position in `results` of the selected model, or NA.
#' @return Invisibly, a list with the counts; called for its warnings.
#' @noRd
bayes_warn_diagnostics <- function(results, chosen = NA_integer_) {
  ok <- vapply(results, function(x) is.list(x) && !is.null(x$model),
               logical(1L))
  has_fit_warn <- vapply(results, function(x) {
    is.list(x) && !is.null(x$model) && length(x$fit_warnings) > 0L
  }, logical(1L))
  has_bad_k <- vapply(results, function(x) {
    is.list(x) && !is.null(x$model) && isTRUE(x$n_bad_k > 0L)
  }, logical(1L))
  chosen_ok <- length(chosen) == 1L && !is.na(chosen)

  if (any(has_fit_warn)) {
    first <- if (chosen_ok && has_fit_warn[chosen]) chosen else which(has_fit_warn)[1L]
    warning(sprintf(
      paste0(
        "brms/Stan reported sampling warnings for %d of %d fitted model(s)%s ",
        "(for example divergent transitions, R-hat or effective sample size); ",
        "those fits may be unreliable. First warning for %s: %s ",
        "Re-run with verbose = TRUE to see every warning, or adjust 'brm_args'."
      ),
      sum(has_fit_warn), sum(ok),
      if (chosen_ok && has_fit_warn[chosen]) ", INCLUDING the selected model" else "",
      results[[first]]$formula_str,
      trimws(results[[first]]$fit_warnings[1L])
    ), call. = FALSE)
  }
  if (any(has_bad_k)) {
    warning(sprintf(
      paste0(
        "%d of %d fitted model(s)%s have observations with Pareto k > 0.7, so ",
        "their PSIS-LOO elpd estimates -- and the comparison built on them -- ",
        "may be unreliable. Consider moment matching or exact refits for ",
        "those observations (see loo::loo_moment_match())."
      ),
      sum(has_bad_k), sum(ok),
      if (chosen_ok && has_bad_k[chosen]) ", INCLUDING the selected model" else ""
    ), call. = FALSE)
  }
  invisible(list(n_fit_warn = sum(has_fit_warn), n_bad_k = sum(has_bad_k)))
}

#' Build the loo_compare() table across successful fits
#'
#' @param results List of `bayes_evaluate_combination()` results.
#' @param idx Integer positions in `results` that are usable (fitted model and
#'   a finite elpd).
#' @return The `loo::loo_compare()` table (a matrix or data.frame depending on
#'   the loo version), labelled `"model<i>"` for the corresponding position `i`
#'   in `results`. Where those labels live is version dependent: loo <= 2.9 put
#'   them in the rownames, loo >= 2.10.0 returns a data.frame with no rownames
#'   and a `"model"` column instead. Returns NULL when fewer than two
#'   comparable models exist or the comparison fails (the latter with a
#'   warning).
#' @noRd
bayes_loo_comparison <- function(results, idx) {
  if (length(idx) < 2L) {
    return(NULL)
  }
  loo_objs <- lapply(results[idx], function(x) x$loo)
  if (!all(vapply(loo_objs, function(l) inherits(l, "loo"), logical(1L)))) {
    return(NULL)
  }
  names(loo_objs) <- paste0("model", idx)
  # A failure here makes both rules fall back to the raw elpd maximum, which
  # silently replaced a requested rule = "1se"; say so.
  tryCatch(loo::loo_compare(loo_objs), error = function(e) {
    warning("loo::loo_compare() failed (", conditionMessage(e), "); ",
            "selecting the raw elpd maximum instead, so rule = \"1se\" is ",
            "not applied and details$loo_comparison is NULL.", call. = FALSE)
    NULL
  })
}

#' Choose one model from the loo comparison
#'
#' `rule = "best"` keeps the raw elpd maximum (the first row of the
#' comparison). `rule = "1se"` keeps the most parsimonious model -- fewest
#' predictors, ties broken by the higher elpd -- among those whose elpd
#' difference from the best model is no larger than one standard error of
#' that difference (the `se_diff` column of `loo::loo_compare()`). When no
#' usable comparison table is available the raw maximum is used.
#'
#' @param results List of `bayes_evaluate_combination()` results.
#' @param idx Integer positions in `results` that are usable.
#' @param comparison A `loo::loo_compare()` table (matrix or data.frame,
#'   depending on the loo version), or NULL.
#' @param rule "1se" or "best".
#' @return A single integer position in `results`, or `NA_integer_` when
#'   `idx` is empty.
#' @noRd
bayes_pick_model <- function(results, idx, comparison = NULL,
                             rule = c("1se", "best")) {
  rule <- match.arg(rule)
  if (length(idx) == 0L) {
    return(NA_integer_)
  }

  elpd <- vapply(results[idx], function(x) as.numeric(x$loo_val), numeric(1L))
  n_pred <- vapply(results[idx], function(x) length(x$preds), integer(1L))
  raw_best <- idx[order(-elpd, n_pred)][1L]

  # loo::loo_compare() has returned a matrix in some loo versions and a
  # data.frame in others. Test for a two-dimensional object with the columns
  # we need rather than for a specific container class: gating on is.matrix()
  # here silently disabled the whole 1se rule under any loo release that
  # returns a data.frame.
  usable <- !is.null(comparison) &&
    !is.null(dim(comparison)) &&
    all(c("elpd_diff", "se_diff") %in% colnames(comparison))
  if (!usable) {
    return(raw_best)
  }

  # Which position in `results` each comparison row refers to. loo <= 2.9
  # carried bayes_loo_comparison()'s "model<i>" labels in the rownames; loo
  # >= 2.10.0 returns a data.frame that ends with `rownames(comp) <- NULL`
  # and puts the labels in a "model" column instead. Reading rownames() there
  # yields "1", "2", ... -- positions in the elpd-sorted table, not positions
  # in `results` -- which passed every guard below and made both rules select
  # the wrong model. So take the labels from the "model" column when it is
  # present, and insist they really are "model<i>" names before trusting them:
  # anything else is not a mapping we can invert, so fall back to raw_best.
  labels <- if ("model" %in% colnames(comparison)) {
    as.character(comparison[, "model"])
  } else {
    rownames(comparison)
  }
  if (length(labels) == 0L || !all(grepl("^model[0-9]+$", labels))) {
    return(raw_best)
  }
  row_idx <- as.integer(sub("^model", "", labels))
  if (anyNA(row_idx) || !all(row_idx %in% idx)) {
    return(raw_best)
  }

  if (rule == "best") {
    return(row_idx[1L])
  }

  elpd_diff <- as.numeric(comparison[, "elpd_diff"])
  se_diff <- as.numeric(comparison[, "se_diff"])
  within <- !is.na(elpd_diff) & !is.na(se_diff) & abs(elpd_diff) <= se_diff
  within[1L] <- TRUE

  candidates <- row_idx[within]
  cand_n_pred <- vapply(results[candidates], function(x) length(x$preds),
                        integer(1L))
  cand_elpd <- vapply(results[candidates], function(x) as.numeric(x$loo_val),
                      numeric(1L))
  candidates[order(cand_n_pred, -cand_elpd)][1L]
}

###############################################################################
# Main function
###############################################################################

#' Bayesian predictor-subset selection with brms and LOO
#'
#' Fits one brms model for each candidate combination of predictors,
#' estimates each model's out-of-sample fit with PSIS-LOO, and picks a
#' combination from the `loo::loo_compare()` table. The selected `brmsfit` is
#' returned as the `model` of an `fs_result`.
#'
#' @details
#' PSIS-LOO (Pareto-smoothed importance sampling leave-one-out) approximates
#' leave-one-out cross-validation from a single posterior fit. It yields
#' `elpd_loo`, an estimate of the expected log predictive density for new
#' data; higher is better. Use `fs_bayes()` when you want the predictor subset chosen by that
#' criterion under a fully Bayesian model and can afford one model per
#' subset.
#'
#' ## Cost of the search
#'
#' The search is exhaustive by default. With `p` candidate predictors it fits
#' every non-empty subset, `2^p - 1` models, and each one compiles and samples
#' its own Stan program: 4 predictors mean 15 models, 10 predictors mean
#' 1023. Use `max_comb_size` or `sample_combinations` to bound the search,
#' and `parallel_combinations` to spread it over cores.
#'
#' ## How a model is chosen
#'
#' With `rule = "1se"` (the default), the chosen model is the one with the
#' fewest predictors, ties broken by the higher elpd, among those whose elpd
#' difference from the best model is at most one standard error of that
#' difference (the `se_diff` column of the comparison table) in absolute
#' value. With `rule = "best"`, the raw elpd maximum wins; that was the older
#' behavior and is more prone to over-fitting the comparison. When no usable
#' comparison table is available, both rules fall back to the raw elpd
#' maximum, ties broken by fewer predictors.
#'
#' ## Failures and diagnostics
#'
#' Combinations whose model fails to fit are left out of the selection,
#' counted in `details$n_failed_fits`, and reported in a warning that quotes
#' the first brms error. Fitted models for which `loo::loo()` fails or gives
#' no finite elpd are left out in the same way, counted in
#' `details$n_loo_failed`, and reported in a warning. If `loo::loo_compare()`
#' itself fails, a warning says that the raw elpd maximum is used and
#' `rule = "1se"` is not applied. If no fit yields a finite `elpd_loo` at
#' all, the first successfully fitted model is returned with a warning. That
#' model is an arbitrary fallback that no criterion chose.
#'
#' Sampler warnings (divergent transitions, R-hat, effective sample size)
#' and loo's Pareto-k warnings are muffled while the models are fitted, so a
#' search over many subsets does not flood the console. They are counted
#' instead: after the search, one warning reports how many fits raised
#' sampler warnings and another how many have observations with Pareto
#' k > 0.7 (unreliable PSIS-LOO estimates), and each says whether the
#' selected model is among them. `verbose = TRUE` shows every individual
#' warning.
#'
#' ## What is optimistic
#'
#' `details$mae` and `details$rmse` are in-sample errors, computed on the
#' same rows used to fit and to select, so they are optimistic.
#'
#' `details$best_elpd` and the `loo_comparison` table are optimistic too.
#' PSIS-LOO is roughly unbiased for one fixed model, but the selected model's
#' `elpd_loo` is the maximum (or, under `rule = "1se"`, a near-maximum) over
#' `details$n_compared` candidates. It therefore overstates the chosen
#' model's out-of-sample performance, and more so the larger the search
#' (selection-induced bias; Piironen and Vehtari, 2017). An honest estimate
#' needs the whole search repeated inside an outer cross-validation, or
#' held-out data.
#'
#' Anything read off the returned `brmsfit`, such as posterior intervals or
#' effect sizes, is post-selection inference: the model was chosen using the
#' same data it is reported on. The
#' [Validation and leakage](https://elkronos.github.io/featR/articles/validation-and-leakage.html)
#' article covers both points.
#'
#' @references
#' Piironen, J. and Vehtari, A. (2017). Comparison of Bayesian predictive
#' methods for model selection. *Statistics and Computing*, 27(3), 711-735.
#'
#' @param data A data.frame or data.table. It is copied, never modified. Only
#'   `target`, `predictors`, and `date_col` are kept, and rows with a missing
#'   value in any of them are dropped before any model is fitted. Infinite
#'   values in those columns are an error. None of those columns may be named
#'   `fitted_values`, `residuals`, `abs_residuals`, or `squared_residuals`,
#'   because those columns are appended to `details$data`.
#' @param target Name of the target (response) column. It must exist in
#'   `data` and suit `brm_family`: numeric for `stats::gaussian()`, 0/1 or
#'   logical for `brms::bernoulli()`.
#' @param predictors Character vector naming the candidate predictor columns:
#'   at least one, without duplicates, all present in `data`. brms needs
#'   syntactic names without a trailing `_` or a `__`, for these and `target`.
#' @param date_col Name of a date column, or `NULL`. When given, an
#'   `iso_week_id` feature (ISO year * 100 + ISO week) is added to the
#'   predictors, so no target, predictor, or date column may itself be named
#'   `iso_week_id`. `iso_week_id` enters the models as a continuous
#'   covariate, a rough encoding of seasonality; a categorical or cyclic
#'   encoding may come in a future version. A date-time is assigned to the
#'   week of its calendar date in its own time zone. Text dates must be
#'   written year first (`"2024-01-31"` or `"2024/01/31"`), and rows whose value
#'   cannot be read as a date are dropped with a warning. The date column
#'   itself is never used as a predictor. Default `NULL` (no date feature).
#' @param brm_family A model family accepted by `brms::brm()`, for example
#'   `stats::gaussian()` (the default) or `brms::bernoulli()`.
#' @param prior A brms prior specification. Default `NULL` (the brms default
#'   priors).
#' @param brm_args List of extra arguments for `brms::brm()`, such as `iter`,
#'   `warmup`, or `seed`. They override featR's defaults of `iter = 2000`,
#'   `adapt_delta = 0.99`, `max_treedepth = 15`, and `refresh = 0`. `chains`
#'   and `cores` are respected when combinations are evaluated sequentially
#'   (the defaults are 4 chains on 1 core, and `cores` is capped at the
#'   detected core count), but both are forced to 1 when
#'   `parallel_combinations = TRUE`. The PSIS-LOO step uses the same core
#'   count, never `getOption("mc.cores")`. Default `list()`.
#' @param rule Selection rule. `"1se"` (default) keeps the most parsimonious
#'   model within one standard error of the best elpd; `"best"` keeps the raw
#'   elpd maximum. See Details.
#' @param max_comb_size Largest number of predictors in a combination, a
#'   whole number >= 1, or `NULL`. Values above the number of candidate
#'   predictors are capped. Default `NULL` (all sizes).
#' @param sample_combinations Number of combinations to draw at random
#'   instead of evaluating all of them, a whole number >= 1, or `NULL`.
#'   Ignored when fewer combinations exist. Pass `seed` to make the draw
#'   reproducible. Default `NULL` (evaluate every combination).
#' @param parallel_combinations Logical. If `TRUE`, evaluate combinations in
#'   parallel with `parallel::mclapply()`. Each model is then limited to a
#'   single MCMC chain, so cross-chain convergence diagnostics such as R-hat
#'   are unavailable; a warning says so. On Windows, or when `n_cores`
#'   resolves to 1, evaluation falls back to sequential with a message.
#'   Default `FALSE`.
#' @param seed Optional whole number within the R integer range; fractional
#'   values are an error. When supplied, the whole call runs on a local RNG
#'   stream and your RNG state is restored on exit. The seed drives the
#'   random draw of combinations (see `sample_combinations`) and, unless
#'   `brm_args$seed` is given, one Stan seed per combination, so the MCMC fits
#'   are reproducible too, including with `parallel_combinations = TRUE`. An
#'   explicit `brm_args$seed` is used for every model instead. Default `NULL`:
#'   `fs_bayes()` never seeds the RNG unless you ask, and brms and rstan then
#'   draw their seeds from the global stream.
#' @param verbose Logical. If `TRUE`, print progress and every per-model
#'   warning, and show a progress bar for sequential evaluation when the
#'   suggested package 'pbapply' is installed. Default `FALSE`.
#' @param n_cores Number of workers when `parallel_combinations = TRUE`, a
#'   whole number >= 1; ignored otherwise. Requests are capped at the
#'   detected core count. Default 1 (sequential).
#'
#' @return An object of class `fs_result` with:
#' \describe{
#'   \item{selected}{Character vector of the predictors in the chosen model.}
#'   \item{scores}{`NULL`, because no per-feature score is comparable across
#'     models with different predictors. `details$n_features` records how
#'     many candidate predictors were offered.}
#'   \item{method}{`"bayes"`.}
#'   \item{task}{`"classification"` when `brm_family` is a binary,
#'     categorical, or ordinal family (`bernoulli`, `binomial`,
#'     `beta_binomial`, `categorical`, `multinomial`, `cumulative`, `sratio`,
#'     `cratio`, `acat`), otherwise `"regression"`.}
#'   \item{model}{The selected `brmsfit`.}
#'   \item{details}{A list with:
#'     \itemize{
#'       \item `data`: the complete-case modeling data.table (`target`,
#'         `predictors`, and `date_col` and `iso_week_id` where applicable),
#'         with `fitted_values`, `residuals`, `abs_residuals`, and
#'         `squared_residuals` columns appended. Families without a single
#'         fitted value per row (categorical, multinomial, and multivariate
#'         responses) get no appended columns.
#'       \item `mae`, `rmse`: in-sample errors on the rows used to fit and
#'         select, so optimistic; `NA` for the families without a single
#'         fitted value per row.
#'       \item `formula`: the selected model's formula, as a string.
#'       \item `best_elpd`: the selected model's `elpd_loo`, possibly `NA`;
#'         optimistic because it was selected (see Details).
#'       \item `loo_comparison`: the `loo::loo_compare()` table (a matrix or
#'         a data.frame, depending on the loo version), or `NULL` when fewer
#'         than two models could be compared or the comparison failed.
#'       \item `n_failed_fits`: how many combinations failed to fit.
#'       \item `n_loo_failed`: how many fitted models were left out because
#'         `loo()` failed.
#'       \item `n_compared`: how many models with a finite `elpd_loo` competed
#'         in the selection.
#'       \item `n_features`: the number of candidate predictors, including
#'         `iso_week_id` when `date_col` is given.
#'     }}
#'   \item{call}{The matched call.}
#' }
#'
#' @examples
#' # Fitting needs more than the brms package: brms compiles and samples a
#' # Stan program for each candidate model, which requires a working C++
#' # toolchain. The call is therefore guarded on brms being installed, limited
#' # to two single-predictor fits via max_comb_size = 1, and wrapped in try()
#' # so that a machine without a usable Stan toolchain skips the example
#' # instead of failing it.
#' \donttest{
#' if (requireNamespace("brms", quietly = TRUE)) {
#'   x1 <- seq(-2, 2, length.out = 40)
#'   x2 <- rep(c(-1, 1), 20)
#'   d <- data.frame(
#'     y  = 1 + 2 * x1 + sin(seq_len(40)),
#'     x1 = x1,
#'     x2 = x2
#'   )
#'   res <- try(
#'     fs_bayes(
#'       d, target = "y", predictors = c("x1", "x2"),
#'       max_comb_size = 1,
#'       brm_args = list(chains = 1, iter = 500, refresh = 0),
#'       rule = "1se", verbose = FALSE
#'     ),
#'     silent = TRUE
#'   )
#'   if (!inherits(res, "try-error")) {
#'     print(res$selected)
#'     print(res$details$loo_comparison)
#'   }
#' }
#' }
#' @seealso The [Wrapper methods](https://elkronos.github.io/featR/articles/wrappers.html)
#'   guide, which runs this function on a worked example.
#' @export
fs_bayes <- function(data,
                     target,
                     predictors,
                     date_col = NULL,
                     brm_family = stats::gaussian(),
                     prior = NULL,
                     brm_args = list(),
                     rule = c("1se", "best"),
                     max_comb_size = NULL,
                     sample_combinations = NULL,
                     parallel_combinations = FALSE,
                     seed = NULL,
                     verbose = FALSE,
                     n_cores = 1L) {
  cl_call <- match.call()

  # ---- Input validation ----
  rule <- match.arg(rule)
  assert_data_frame(data, "data")
  assert_string(target, "target")
  if (!is.character(predictors) || length(predictors) < 1L ||
      anyNA(predictors)) {
    stop("'predictors' must be a character vector with at least one column name.")
  }
  if (!is.null(date_col)) {
    assert_string(date_col, "date_col")
  }
  if (!is.list(brm_args)) {
    stop("'brm_args' must be a list.")
  }
  assert_flag(parallel_combinations, "parallel_combinations")
  if (!is.null(max_comb_size)) {
    max_comb_size <- assert_count(max_comb_size, "max_comb_size")
  }
  if (!is.null(sample_combinations)) {
    sample_combinations <- assert_count(sample_combinations, "sample_combinations")
  }
  if (!is.null(seed)) {
    # Validate here, not only where local_seed() runs (the sampling path),
    # so a fractional seed is rejected even when no sampling happens.
    assert_count(seed, "seed", lower = -.Machine$integer.max)
  }
  assert_flag(verbose, "verbose")
  n_cores <- resolve_cores(n_cores)

  fs_require(c("brms", "loo"), "Bayesian feature selection")

  # With a seed, the whole call runs on a local RNG stream: the caller's
  # state is restored on exit, and every Stan seed below is drawn from it.
  local_seed(seed)

  # Normalize to data.table (always a copy; user data is never mutated)
  data <- as_dt(data)

  # Validate (with family-aware checks)
  bayes_validate_data(
    data       = data,
    target     = target,
    predictors = predictors,
    date_col   = date_col,
    brm_family = brm_family
  )

  task <- bayes_task_from_family(brm_family)

  # Keep only required columns initially, drop NAs
  req_cols <- unique(c(target, predictors, date_col))
  data <- stats::na.omit(data[, req_cols, with = FALSE])
  if (nrow(data) == 0L) {
    stop("No complete cases in the data after removing missing values.")
  }
  # na.omit() keeps Inf, which brms passes on to Stan unchanged; every fit
  # then failed behind a generic "no valid models" error after the whole
  # search had been compiled and sampled.
  assert_finite_columns(data, req_cols, "fs_bayes")

  # Add ISO week feature if requested
  if (!is.null(date_col)) {
    week <- bayes_add_week_feature(data, date_col, predictors)
    data <- week$data
    predictors <- week$predictors
    # Drop rows where iso_week_id could not be formed (should be rare)
    # A single-symbol i is evaluated in the calling scope; the former call
    # `data[!is.na(data[["iso_week_id"]])]` resolved `data` to a predictor
    # column of that name and failed with "subscript out of bounds".
    keep_rows <- !is.na(data[["iso_week_id"]])
    if (!all(keep_rows)) {
      warning(sprintf(
        "Dropped %d row(s) whose '%s' value could not be read as a date.",
        sum(!keep_rows), date_col
      ), call. = FALSE)
    }
    data <- data[keep_rows]
    if (nrow(data) == 0L) {
      stop("No rows remain after constructing iso_week_id and removing NAs.")
    }
  }

  n_candidates <- length(predictors)

  # Build combinations (optionally sampled; seeding is local and opt-in)
  combinations <- bayes_generate_predictor_combinations(
    predictors          = predictors,
    max_comb_size       = max_comb_size,
    sample_combinations = sample_combinations,
    seed                = seed
  )

  if (verbose) {
    message("Total combinations to evaluate: ", length(combinations))
  }

  if (length(combinations) == 0L) {
    stop("No predictor combinations generated. Check predictors/max_comb_size/sample_combinations.")
  }

  # ---- Resolve outer parallelism (opt-in, capped, POSIX only) ----
  if (parallel_combinations && .Platform$OS.type == "windows") {
    message("parallel_combinations = TRUE is not supported on Windows; ",
            "evaluating combinations sequentially.")
    parallel_combinations <- FALSE
  }
  n_cores_outer <- 1L
  if (parallel_combinations) {
    n_cores_outer <- n_cores
    if (n_cores_outer < 2L) {
      message("parallel_combinations = TRUE but 'n_cores' resolves to 1; ",
              "evaluating combinations sequentially.")
      parallel_combinations <- FALSE
    }
  }

  # ---- Decide brms chains/cores (never parallel unless requested) ----
  if (parallel_combinations) {
    # When parallelizing over combinations, keep each model single-chain and
    # single-core to avoid oversubscription.
    brms_chains <- 1L
    brms_cores  <- 1L
    warning("parallel_combinations = TRUE forces each model to a single MCMC chain; ",
            "cross-chain convergence diagnostics (such as R-hat) will be unavailable.")
  } else {
    brms_chains <- if (!is.null(brm_args$chains)) {
      assert_count(brm_args$chains, "brm_args$chains")
    } else {
      4L
    }
    brms_cores <- if (!is.null(brm_args$cores)) {
      resolve_cores(brm_args$cores, arg = "brm_args$cores")
    } else {
      1L
    }
  }

  # Finalize brm args (user overrides respected within the limits above)
  safe_brm_args <- brm_args
  safe_brm_args$chains <- brms_chains
  safe_brm_args$cores  <- brms_cores

  # Per-combination Stan seeds. Without them brms passes seed = NA to rstan,
  # which draws one from the global stream: a seeded call then advanced the
  # caller's RNG once per fit and sampled differently on every run, and under
  # mclapply the forked workers' streams were not reproducible at all. An
  # explicit brm_args$seed still wins and is used for every model.
  stan_seeds <- if (!is.null(seed) && is.null(brm_args$seed)) {
    sample.int(.Machine$integer.max, length(combinations))
  } else {
    NULL
  }

  # Evaluation function for one combination
  eval_func <- function(i) {
    args_i <- safe_brm_args
    if (!is.null(stan_seeds)) {
      args_i$seed <- stan_seeds[[i]]
    }
    bayes_evaluate_combination(
      preds      = combinations[[i]],
      data       = data,
      target     = target,
      brm_family = brm_family,
      prior      = prior,
      brm_args   = args_i,
      verbose    = verbose
    )
  }

  # Start timer
  start_time <- Sys.time()

  # ---- Evaluate all combinations ----
  if (parallel_combinations) {
    results_list <- parallel::mclapply(seq_along(combinations), eval_func,
                                       mc.cores = n_cores_outer)
  } else if (verbose && requireNamespace("pbapply", quietly = TRUE)) {
    old_pbo <- pbapply::pboptions(type = "txt")
    on.exit(pbapply::pboptions(old_pbo), add = TRUE)
    results_list <- pbapply::pblapply(seq_along(combinations), eval_func)
  } else {
    results_list <- lapply(seq_along(combinations), eval_func)
  }

  # End timer
  elapsed_time <- difftime(Sys.time(), start_time, units = "secs")
  if (verbose) {
    message(
      "Time elapsed for model evaluation: ",
      round(as.numeric(elapsed_time), 2),
      " seconds"
    )
  }

  # ---- Select best model ----
  # A crashed parallel worker yields a 'try-error' (not a list), on which
  # `x$model` would itself error; guard with is.list() before any `$` access.
  failed <- vapply(
    results_list,
    function(x) !is.list(x) || is.null(x$model),
    logical(1L)
  )
  n_failed_fits <- sum(failed)
  # The first underlying error, quoted so that a long search need not be
  # re-run with verbose = TRUE just to learn why fits failed.
  fit_errors <- vapply(results_list, function(x) {
    if (inherits(x, "try-error")) {
      cond <- attr(x, "condition")
      return(if (inherits(cond, "condition")) conditionMessage(cond) else
        trimws(as.character(x)))
    }
    if (!is.list(x)) return(NA_character_)
    if (is.null(x$model) && length(x$fit_error) == 1L) x$fit_error else
      NA_character_
  }, character(1L))
  first_fit_error <- if (any(!is.na(fit_errors))) {
    i <- which(!is.na(fit_errors))[1L]
    sprintf(" First error (%s): %s",
            if (is.list(results_list[[i]])) results_list[[i]]$formula_str else
              "worker crash",
            trimws(fit_errors[i]))
  } else {
    ""
  }
  if (n_failed_fits > 0L) {
    warning(sprintf(
      "%d of %d model fits failed and were excluded from selection.%s",
      n_failed_fits, length(results_list), first_fit_error
    ), call. = FALSE)
  }

  # Fitted models whose loo() failed (or gave no finite elpd) cannot be
  # compared; they used to be dropped from selection without any notice.
  loo_failed <- vapply(results_list, function(x) {
    is.list(x) && !is.null(x$model) && !is.null(x$loo_error)
  }, logical(1L))
  n_loo_failed <- sum(loo_failed)
  if (n_loo_failed > 0L) {
    i <- which(loo_failed)[1L]
    warning(sprintf(
      paste0("%d of %d fitted model(s) have no finite elpd_loo because ",
             "loo() failed, and were excluded from selection. First (%s): %s"),
      n_loo_failed, sum(!failed), results_list[[i]]$formula_str,
      trimws(results_list[[i]]$loo_error)
    ), call. = FALSE)
  }

  usable <- vapply(
    results_list,
    function(x) is.list(x) && !is.null(x$model) && is.finite(x$loo_val),
    logical(1L)
  )
  usable_idx <- which(usable)

  loo_comparison <- NULL
  if (length(usable_idx) == 0L) {
    # If no finite LOO, fall back to any fitted model
    fitted_idx <- which(vapply(
      results_list,
      function(x) is.list(x) && !is.null(x$model),
      logical(1L)
    ))
    if (length(fitted_idx) == 0L) {
      stop("No valid models were fitted. Every candidate model failed to ",
           "sample, so there is nothing to select from. The usual causes are ",
           "a Stan toolchain that brms cannot use (installing brms is not ",
           "enough; a working C++ compiler must be configured), invalid ",
           "'brm_args' such as a 'warmup' that is not smaller than 'iter', ",
           "or a model specification the data cannot support.",
           first_fit_error, " Re-run with verbose = TRUE to see the ",
           "per-model failure messages.", call. = FALSE)
    }
    warning("No finite LOO selection criterion was available; ",
            "returning the first successfully fitted model, which is an arbitrary choice.")
    chosen <- fitted_idx[1L]
    best <- results_list[[chosen]]
  } else {
    loo_comparison <- bayes_loo_comparison(results_list, usable_idx)
    chosen <- bayes_pick_model(results_list, usable_idx, loo_comparison, rule)
    best <- results_list[[chosen]]
    if (verbose) {
      message("Selected model formula (rule = '", rule, "'): ",
              best$formula_str)
      message("elpd_loo of the selected model: ", best$loo_val)
    }
  }

  bayes_warn_diagnostics(results_list, chosen)

  # Append metrics and compute summary errors (in-sample, post-selection).
  # A brmsfit can exist without posterior draws when sampling itself failed
  # (bad brm_args, divergent initialisation); fitted() would then fail deep
  # inside brms, so surface an actionable error here instead.
  data_with_metrics <- tryCatch(
    bayes_add_metrics_to_data(data.table::copy(data), best$model,
                              verbose = verbose),
    error = function(e) {
      msg <- conditionMessage(e)
      # Only claim a draws problem when that is what brms actually reported;
      # relabelling every error here once disguised a shape mismatch as a
      # sampling failure.
      if (grepl("draws", msg, ignore.case = TRUE)) {
        stop("The selected model contains no usable posterior draws, so ",
             "fitted values could not be computed (", msg, "). This usually ",
             "means sampling failed for every candidate model; check ",
             "'brm_args' (for example that 'warmup' is smaller than 'iter') ",
             "and the model specification.", call. = FALSE)
      }
      stop("Could not compute fitted values for the selected model: ", msg,
           call. = FALSE)
    }
  )

  # NULL when the family has no single fitted value per row (see
  # bayes_add_metrics_to_data), in which case these metrics are undefined.
  # [[ ]] matches exactly; `$` partial-matched a user column such as
  # "abs_residuals_cm" when the metric columns were absent.
  abs_res <- data_with_metrics[["abs_residuals"]]
  sq_res <- data_with_metrics[["squared_residuals"]]
  mae <- if (is.null(abs_res)) NA_real_ else mean(abs_res, na.rm = TRUE)
  rmse <- if (is.null(sq_res)) NA_real_ else sqrt(mean(sq_res, na.rm = TRUE))

  if (verbose) {
    message("MAE: ", signif(mae, 6), " | RMSE: ", signif(rmse, 6))
  }

  new_fs_result(
    selected = best$preds,
    scores   = NULL,
    method   = "bayes",
    task     = task,
    model    = best$model,
    details  = list(
      data           = data_with_metrics,
      mae            = mae,
      rmse           = rmse,
      formula        = best$formula_str,
      best_elpd      = best$loo_val,
      loo_comparison = loo_comparison,
      n_failed_fits  = n_failed_fits,
      n_loo_failed   = n_loo_failed,
      n_compared     = length(usable_idx),
      n_features     = n_candidates
    ),
    call = cl_call
  )
}
