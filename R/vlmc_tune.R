#' Fit an optimal Variable Length Markov Chain (VLMC)
#'
#' This function fits a Variable Length Markov Chain (VLMC) to a discrete time
#' series by optimising an information criterion (BIC or AIC).
#'
#' This function automates the process of fitting a large VLMC to a discrete
#' time series with [vlmc()] and of pruning the tree (with [cutoff()] and
#' [prune()]) to get an optimal model with respect to an information criterion.
#' To avoid missing long term dependencies, the function uses the `max_depth`
#' parameter as an initial guess but then relies on an automatic increase of the
#' value to make sure the initial context tree is only limited by the `min_size`
#' parameter. The initial value of the `cutoff` parameter of [vlmc()] is also
#' set to conservative values (depending on the criterion) to avoid prior
#' simplification of the context tree: in native scale, it is set to
#' `0.25 * log(n)` for the BIC (where `n` is the length of the time series) and
#' to 1 for the AIC. This default value can be overridden using the
#' `cutoff_init` or `alpha_init` parameter.
#'
#' Once the initial VLMC is obtained, the [cutoff()] and [prune()] functions are
#' used to build all the VLMC models that could be generated using larger values
#' of the initial cut off parameter. The best model is selected from this
#' collection, including the initial complex tree, as the one that minimises the
#' chosen information criterion.
#'
#' @param x an object that can be interpreted as a discrete time series: a
#'  numeric, character, factor or logical vector, or a `dts` object (see
#'  [dts()]). Its state space must contain at least two states.
#' @param criterion criterion used to select the best model. Either `"BIC"`
#'   (default) or `"AIC"` (see details).
#' @param initial specifies the likelihood function, more precisely the way the
#'   first few observations for which contexts cannot be calculated are
#'   integrated in the likelihood. Defaults to `"truncated"`. See
#'   [loglikelihood()] for details.
#' @param alpha_init if non `NULL` used as the initial cut off parameter (in
#'   quantile scale) to build the initial VLMC.
#' @param cutoff_init if non `NULL` used as the initial cut off parameter (in
#'   native scale) to build the initial VLMC. Takes precedence over
#'   `alpha_init` if specified.
#' @param min_size integer >= 1 (default: 2). Minimum number of observations for
#'   a context in the growing phase of the initial context tree.
#' @param max_depth integer >= 0 (default: 100). Longest context considered in
#'   the growing phase of the initial context tree (see details).
#' @param backend "R" or "C++" (default: as specified by the "mixvlmc.backend"
#'   option). Specifies the implementation used to represent the context tree
#'   and to build it. See [vlmc()] for details.
#' @param verbose integer >= 0 (default: 0). Verbosity level of the pruning
#'   process. The progress is reported with [message()], which can be silenced
#'   with [suppressMessages()].
#' @param save specifies which models are saved during the pruning process.
#'   The default value `"best"` asks the function to keep only the best model
#'   according to the `criterion`. When `save="initial"` the function keeps *in
#'   addition* the initial (complex) model which is then pruned during the
#'   selection process. When `save="all"`, the function returns all the models
#'   considered during the selection process.
#'
#' @returns an object of class `tune_vlmc`, a list with the following
#'   components:
#'
#'   - `best_model`: the optimal VLMC
#'   - `criterion`: the criterion used to select the optimal VLMC
#'   - `initial`: the likelihood function used to select the optimal VLMC
#'   - `results`: a data frame with details about the pruning process, with
#'   one row per model considered (cut off in native and quantile scales,
#'   depth, number of contexts, log-likelihood, AIC and BIC)
#'   - `saved_models`: a list of intermediate VLMCs if `save="initial"` or
#'   `save="all"`. It contains an `initial` component with the large VLMC
#'   obtained first and, if `save="all"`, an `all` component with a list of all
#'   the *other* VLMCs obtained by pruning the initial one.
#'   - `cutoffs`: the cut offs in native scale of the models considered (the
#'   `cutoff` column of `results`): the one of the initial model followed by
#'   the ones used to prune it.
#'
#' @export
#' @seealso [vlmc()], [cutoff()] and [prune()], as well as [as_vlmc()],
#'   [plot.tune_vlmc()] and [autoplot.tune_vlmc()] to use the results.
#'
#' @examples
#' pc <- powerconsumption[powerconsumption$week == 5, ]
#' rdts <- cut(pc$active_power,
#'   breaks = c(0, quantile(pc$active_power, probs = c(0.25, 0.5, 0.75, 1)))
#' )
#' tune_result <- tune_vlmc(rdts)
#' tune_result
#' draw(as_vlmc(tune_result))
#' summary(tune_result)
#' ## selection with the AIC
#' tune_result_aic <- tune_vlmc(rdts, criterion = "AIC")
#' draw(as_vlmc(tune_result_aic))
tune_vlmc <- function(x, criterion = c("BIC", "AIC"),
                      initial = c("truncated", "specific", "extended"),
                      alpha_init = NULL, cutoff_init = NULL,
                      min_size = 2L, max_depth = 100L,
                      backend = getOption("mixvlmc.backend", "C++"),
                      verbose = 0,
                      save = c("best", "initial", "all")) {
  criterion <- match.arg(criterion)
  initial <- match.arg(initial)
  backend <- match.arg(backend, c("R", "C++"))
  assert_min_size(min_size)
  assert_max_depth(max_depth)
  save <- match.arg(save)
  ## make sure that x is a dts
  if (!is_dts(x)) {
    x <- dts(x)
  }
  if (is.null(alpha_init) && is.null(cutoff_init)) {
    if (criterion == "BIC") {
      cutoff <- 0.25 * log(length(x))
      f_criterion <- stats::BIC
    } else {
      cutoff <- 1
      f_criterion <- stats::AIC
    }
  } else {
    if (is.null(cutoff_init)) {
      if (is.null(alpha_init) || !is.numeric(alpha_init) || alpha_init <= 0 || alpha_init > 1) {
        stop("the alpha_init parameter must be in (0, 1]")
      }
      ## we need to compute the state model
      cutoff <- to_native(alpha_init, length(states(x)))
    } else {
      ## cutoff takes precedence
      if (!is.numeric(cutoff_init) || cutoff_init < 0) {
        stop("the cutoff_init parameter must be a non negative number")
      }
      cutoff <- cutoff_init
    }
  }
  if (criterion == "BIC") {
    f_criterion <- stats::BIC
  } else {
    f_criterion <- stats::AIC
  }
  if (backend == "C++") {
    ## the C++ backend builds the complete suffix tree and uses max_depth only
    ## during pruning: the automatic increase of max_depth is done at once
    max_depth <- max(max_depth, length(x) - 1)
  }
  if (verbose > 0) {
    message("Fitting a vlmc with max_depth = ", max_depth, " and cutoff = ", format(cutoff))
  }
  saved_models <- list()
  base_model <- vlmc(x,
    cutoff = cutoff, min_size = min_size,
    max_depth = max_depth, backend = backend
  )
  while (base_model$max_depth) {
    n_max_depth <- min(max(1, 2 * max_depth), length(x) - 1)
    if (n_max_depth > max_depth) {
      if (verbose > 0) {
        message("Max depth reached, increasing it to ", n_max_depth)
      }
      max_depth <- n_max_depth
      base_model <- vlmc(x,
        cutoff = cutoff, min_size = min_size,
        max_depth = max_depth, backend = backend
      )
    } else {
      warning("cannot find a suitable value for max_depth")
      break
    }
  }
  cutoffs <- cutoff(base_model, scale = "native")
  results <- data.frame(
    cutoff = c(cutoff, cutoffs),
    alpha = to_quantile(c(cutoff, cutoffs), length(states(base_model))),
    depth = rep(NA, length(cutoffs) + 1),
    nb_contexts = rep(NA, length(cutoffs) + 1),
    loglikelihood = rep(NA, length(cutoffs) + 1),
    AIC = rep(NA, length(cutoffs) + 1),
    BIC = rep(NA, length(cutoffs) + 1)
  )
  k <- 1
  model <- base_model
  best_crit <- Inf
  if (verbose > 0) {
    message("Initial criterion = ", format(best_crit))
  }
  if (save == "all") {
    all_models <- vector(mode = "list", length = length(cutoffs))
  }
  max_order <- depth(model)
  ## with the C++ backend, the characteristics of all the pruned models are
  ## computed in a single pass (NULL if this is not possible)
  path <- NULL
  if (backend == "C++") {
    path <- tune_path_cpp(base_model, cutoffs, x, initial, max_order)
  }
  best_k <- 1
  repeat {
    if (!is.null(path)) {
      ll <- path$ll[[k]]
    } else if (initial == "truncated") {
      ll <- loglikelihood(model,
        initial = "truncated", newdata = x,
        ignore = max_order
      )
    } else {
      ll <- stats::logLik(model, initial = initial)
    }
    crit <- f_criterion(ll)
    if (crit <= best_crit) {
      best_crit <- crit
      best_k <- k
      if (is.null(path)) {
        best_model <- model
      }
      if (verbose > 0) {
        message(
          "Improving criterion = ", format(best_crit), ", likelihood = ", format(ll),
          ", df = ", attr(ll, "df"), ", nobs = ", attr(ll, "nobs")
        )
      }
    }
    if (!is.null(path)) {
      results$depth[k] <- path$depth[k]
      results$nb_contexts[k] <- path$nb_ctx[k]
    } else {
      results$depth[k] <- depth(model)
      results$nb_contexts[k] <- context_number(model)
    }
    results$loglikelihood[k] <- ll
    results$AIC[k] <- stats::AIC(ll)
    results$BIC[k] <- stats::BIC(ll)
    if (k <= length(cutoffs)) {
      if (verbose > 0) {
        message("Pruning vlmc with cutoff = ", format(cutoffs[k]))
      }
      if (is.null(path) || save == "all") {
        model <- prune(model, cutoff = cutoffs[k])
        if (save == "all") {
          all_models[[k]] <- model
        }
      }
      k <- k + 1
    } else {
      break
    }
  }
  if (!is.null(path)) {
    ## only the selected model is built
    if (best_k == 1) {
      best_model <- base_model
    } else if (save == "all") {
      best_model <- all_models[[best_k - 1]]
    } else {
      best_model <- prune(base_model, cutoff = cutoffs[best_k - 1])
    }
  }
  pre_result <- list(
    best_model = best_model,
    criterion = criterion,
    initial = initial,
    results = results,
    cutoffs = c(cutoff, cutoffs)
  )
  if (save == "all") {
    pre_result[["saved_models"]] <- list(initial = base_model, all = all_models)
  } else if (save == "initial") {
    pre_result[["saved_models"]] <- list(initial = base_model)
  }
  structure(pre_result, class = "tune_vlmc")
}

#' @export
print.tune_vlmc <- function(x, ...) {
  print(x$best_model)
  cat(" Selected by", x$criterion, "(")
  if (x$criterion == "BIC") {
    cat(min(x$results$BIC))
  } else {
    cat(min(x$results$AIC))
  }
  cat(") with likelihood function \"", x$initial, "\" (", sep = "")
  cat(tune_best_loglikelihood(x))
  cat(")\n")
  invisible(x)
}

## Log likelihoods (as returned by loglikelihood() or logLik()) and
## characteristics of the models obtained by pruning a C++ VLMC with each of the
## cutoffs (in increasing order), computed in a single pass. The first model is
## the VLMC itself. Returns NULL when the single pass cannot be used.
tune_path_cpp <- function(model, cutoffs, x, initial, max_order) {
  restore_model(model)
  if (model$cutoff <= 0) {
    ## the tree may contain sentinel nodes
    return(NULL)
  }
  ix <- convert_with_check(x, model$vals, "newdata")$ix
  if (initial == "truncated" && max_order >= length(ix)) {
    ## loglikelihood() reports an error in this case
    return(NULL)
  }
  path <- model$root$tune_path(cutoffs, ix, max_order)
  if (!isTRUE(path$ok)) {
    return(NULL)
  }
  nb_vals <- length(model$vals)
  path$ll <- lapply(seq_along(path$depth), function(m) {
    if (initial == "truncated") {
      value <- path$truncated_ll[m]
      nobs <- max(0, length(ix) - max_order)
      df <- path$nb_ctx[m] * (nb_vals - 1)
    } else if (initial == "extended") {
      value <- path$tree_ll[m]
      nobs <- max(0, model$data_size)
      df <- (path$nb_ctx[m] + path$full_nodes[m]) * (nb_vals - 1)
    } else {
      value <- path$tree_ll[m] - path$extended_ll[m]
      nobs <- max(0, model$data_size)
      df <- path$nb_ctx[m] * (nb_vals - 1) + path$depth[m]
    }
    attr(value, "nobs") <- nobs
    attr(value, "df") <- df
    attr(value, "initial") <- initial
    structure(value, class = c("logLikMixVLMC", "logLik"))
  })
  path
}
