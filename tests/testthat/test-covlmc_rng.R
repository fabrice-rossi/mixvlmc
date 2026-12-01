## VGAM breaks ties at random when it computes probabilities (max.col() in
## multilogitlink(inverse = TRUE)), which consumes random numbers. COVLMC must
## not depend on this: fitting and evaluating models must not change the state
## of the random number generator, and simulation must use exactly one random
## number per simulated value from a non constant model.

rng_test_data <- function(seed, numeric = FALSE) {
  withr::local_seed(seed)
  rdts <- sample(c("A", "B", "C"), 1000, replace = TRUE)
  y <- ifelse(stats::runif(length(rdts)) > 0.5,
    c(rdts[-1], sample(c("A", "B", "C"), 1)),
    c(rdts[-c(1, 2)], sample(c("A", "B", "C"), 2, replace = TRUE))
  )
  y <- as.factor(ifelse(stats::runif(length(rdts)) > 0.2, y,
    sample(c("A", "B", "C"), length(rdts), replace = TRUE)
  ))
  if (numeric) {
    ## indicators of the levels of y: this gives intercept only multinomial
    ## models with exactly tied probabilities for some seeds
    list(x = rdts, cov = data.frame(yB = as.numeric(y == "B"), yC = as.numeric(y == "C")))
  } else {
    list(x = rdts, cov = data.frame(y = y))
  }
}

## evaluates expr and reports whether the state of the random number
## generator has changed
changes_rng_state <- function(expr) {
  set.seed(1)
  before <- .Random.seed
  force(expr)
  !identical(before, .Random.seed)
}

test_that("covlmc() does not change the state of the random number generator", {
  skip_on_cran()
  for (seed in c(0, 1, 8)) {
    dt <- rng_test_data(seed)
    expect_false(changes_rng_state(
      model <- covlmc(dt$x, dt$cov, alpha = 0.01, min_size = 3 / 2)
    ))
    expect_false(changes_rng_state(loglikelihood(model, newdata = dt$x, newcov = dt$cov)))
    expect_false(changes_rng_state(predict(model, newdata = dt$x[1:100], newcov = dt$cov[1:100, , drop = FALSE])))
    expect_false(changes_rng_state(
      predict(model, newdata = dt$x[1:100], newcov = dt$cov[1:100, , drop = FALSE], type = "probs")
    ))
    expect_false(changes_rng_state(metrics(model)))
    expect_false(changes_rng_state(contexts(model, model = "full", metrics = TRUE)))
  }
})

test_that("tune_covlmc() does not change the state of the random number generator", {
  skip_on_cran()
  dt <- rng_test_data(0)
  expect_false(changes_rng_state(
    tune_covlmc(dt$x[1:500], dt$cov[1:500, , drop = FALSE], min_size = 3 / 2)
  ))
})

test_that("covlmc models do not depend on the state of the random number generator", {
  skip_on_cran()
  dt <- rng_test_data(0)
  set.seed(1)
  model_1 <- covlmc(dt$x, dt$cov, alpha = 0.01, min_size = 3 / 2)
  set.seed(2)
  model_2 <- covlmc(dt$x, dt$cov, alpha = 0.01, min_size = 3 / 2)
  expect_identical(
    contexts(model_1, model = "coef", frequency = "detailed"),
    contexts(model_2, model = "coef", frequency = "detailed")
  )
})

test_that("simulate.covlmc() uses one random number per value of a non constant model", {
  skip_on_cran()
  ## with seed 8 and numeric covariates, the extended model of context "A" (used
  ## for the second value when the first one is "A") is an intercept only
  ## multinomial model whose probabilities of "A" and "C" are tied
  configs <- list(
    list(seed = 0, numeric = FALSE, init = NULL),
    list(seed = 8, numeric = TRUE, init = "A")
  )
  for (cfg in configs) {
    dt <- rng_test_data(cfg$seed, cfg$numeric)
    model <- suppressWarnings(covlmc(dt$x, dt$cov, alpha = 0.01, min_size = 3 / 2))
    nsim <- 200
    newcov <- dt$cov[1:nsim, , drop = FALSE]
    set.seed(3)
    xs <- simulate(model, nsim, covariate = newcov, init = cfg$init)
    after_simulation <- .Random.seed
    ## number of values simulated by non constant models
    ix <- match(as.character(xs), model$vals)
    nb_random <- 0
    for (i in (length(cfg$init) + 1):nsim) {
      ctx <- if (i > 1) rev(ix[1:(i - 1)])[seq_len(min(depth(model), i - 1))] else c()
      subtree <- match_context_co(model, ctx)
      if (subtree$merged) {
        local_model <- subtree$tree$merged_model
      } else if (is.null(subtree$tree[["model"]])) {
        local_model <- subtree$tree$extended_model
      } else {
        local_model <- subtree$tree$model
      }
      if (!inherits(local_model$model, "constant_model")) {
        nb_random <- nb_random + 1
      }
    }
    set.seed(3)
    stats::runif(nb_random)
    expect_identical(after_simulation, .Random.seed)
  }
})
