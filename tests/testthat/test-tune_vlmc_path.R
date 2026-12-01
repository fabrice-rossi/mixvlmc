## With the C++ backend, tune_vlmc() computes the characteristics of all the
## pruned models in a single pass. These tests compare its results to the
## step by step approach (successive prunings and likelihood calculations).

## the contexts as sorted strings (the order of the contexts of a C++ model
## depends on how the model was obtained)
context_sequences <- function(model) {
  sort(sapply(contexts(model), function(ctx) paste(as_sequence(ctx), collapse = "|")))
}

## detailed contexts sorted by context
sorted_detailed_contexts <- function(model) {
  ctxs <- as.data.frame(contexts(model, frequency = "detailed"))
  ctxs <- ctxs[order(sapply(ctxs$context, paste, collapse = "|")), ]
  rownames(ctxs) <- NULL
  ctxs
}

step_by_step_tune <- function(x, initial, criterion) {
  base <- vlmc(x,
    cutoff = if (criterion == "BIC") 0.25 * log(length(x)) else 1,
    max_depth = length(x) - 1, backend = "C++"
  )
  cutoffs <- cutoff(base, scale = "native")
  max_order <- depth(base)
  model <- base
  models <- list(base)
  lls <- list()
  for (k in seq_len(length(cutoffs) + 1)) {
    if (initial == "truncated") {
      lls[[k]] <- loglikelihood(model,
        initial = "truncated", newdata = x,
        ignore = max_order
      )
    } else {
      lls[[k]] <- stats::logLik(model, initial = initial)
    }
    if (k <= length(cutoffs)) {
      model <- prune(model, cutoff = cutoffs[k])
      models[[k + 1]] <- model
    }
  }
  f_criterion <- if (criterion == "BIC") stats::BIC else stats::AIC
  crits <- sapply(lls, f_criterion)
  best <- max(which(crits == min(crits)))
  list(lls = lls, best = models[[best]], models = models)
}

test_that("the single pass tuning gives the step by step results", {
  skip_on_cran()
  withr::local_seed(10)
  data_sets <- list(
    sample(c("a", "b", "c"), 1000, replace = TRUE),
    build_markov_chain(1000, 2, seed = 4)$x,
    rep(c("B", "A", "C", "A", "D", "C", "B", "B", "A", "C"), 50)
  )
  for (x in data_sets) {
    for (initial in c("truncated", "specific", "extended")) {
      for (criterion in c("BIC", "AIC")) {
        ref <- step_by_step_tune(x, initial, criterion)
        tuned <- tune_vlmc(x,
          initial = initial, criterion = criterion,
          backend = "C++"
        )
        expect_equal(tuned$results$loglikelihood, sapply(ref$lls, as.numeric))
        expect_equal(tuned$results$AIC, sapply(ref$lls, stats::AIC))
        expect_equal(tuned$results$BIC, sapply(ref$lls, stats::BIC))
        ## the selected model is identical
        expect_identical(
          context_sequences(tuned$best_model),
          context_sequences(ref$best)
        )
        expect_identical(
          sorted_detailed_contexts(tuned$best_model),
          sorted_detailed_contexts(ref$best)
        )
        expect_equal(tuned$best_model$cutoff, ref$best$cutoff)
        expect_equal(tuned$best_model$extended_ll, ref$best$extended_ll)
      }
    }
  }
})

test_that("the single pass tuning saves the same models", {
  skip_on_cran()
  withr::local_seed(11)
  x <- sample(c("a", "b", "c"), 500, replace = TRUE)
  ref <- step_by_step_tune(x, "truncated", "BIC")
  tuned <- tune_vlmc(x, save = "all", backend = "C++")
  expect_equal(length(tuned$saved_models$all), length(ref$models) - 1)
  for (k in seq_along(tuned$saved_models$all)) {
    expect_identical(
      context_sequences(tuned$saved_models$all[[k]]),
      context_sequences(ref$models[[k + 1]])
    )
  }
})
