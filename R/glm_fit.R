glm_warning_ignore <- function(w) {
  to_ignore <- stringr::coll(
    c(
      gettext(c(
        "glm.fit: fitted probabilities numerically 0 or 1 occurred",
        "glm.fit: algorithm did not converge"
      ), domain = "R-stats"),
      ## keep the English text to circumvent inconsistency in locale setting
      "glm.fit: fitted probabilities numerically 0 or 1 occurred",
      "glm.fit: algorithm did not converge"
    )
  )
  for (msg in to_ignore) {
    if (stringr::str_detect(conditionMessage(w), msg)) {
      rlang::cnd_muffle(w)
    }
  }
}

vgam_warning_ignore <- function(w) {
  to_ignore <- list(
    ".* diagonal elements of the working weights variable 'wz' have been replaced by",
    stringr::coll("fitted values close to 0 or 1"),
    stringr::coll("fitted probabilities numerically 0 or 1 occurred"),
    stringr::coll("some quantities such as z, residuals, SEs may be inaccurate due to convergence at a half-step"),
    stringr::coll("iterations terminated because half-step sizes are very small"),
    stringr::coll("there are NAs here in slot linkinv"),
    stringr::coll("there are NAs in eta in slot inverse"),
    ## non convergence is reported by fit_glm()
    "convergence not obtained in [0-9]+ IRLS iterations"
  )
  for (msg in to_ignore) {
    if (stringr::str_detect(conditionMessage(w), msg)) {
      rlang::cnd_muffle(w)
    }
  }
}

multinom_warning_ignore_generator <- function(target, target_dist) {
  missing <- levels(target)[target_dist == 0L]
  if (length(missing) > 0) {
    ## the messages of nnet are translated only once it is loaded
    loadNamespace("nnet")
    the_missing <- paste(sQuote(missing), collapse = " ")
    the_msgs <- vapply(c(TRUE, FALSE), function(translated) {
      if (translated) {
        msg <- ngettext(length(missing),
          "group %s is empty",
          "groups %s are empty",
          domain = "R-nnet"
        )
      } else {
        ## keep the English text to circumvent inconsistency in locale setting
        msg <- if (length(missing) == 1L) "group %s is empty" else "groups %s are empty"
      }
      stringr::str_replace(msg, stringr::fixed("%s"), the_missing)
    }, "")
    function(w) {
      if (any(stringr::str_detect(conditionMessage(w), stringr::fixed(the_msgs)))) {
        rlang::cnd_muffle(w)
      }
    }
  } else {
    function(w) {}
  }
}

## rank of a multinom model, consistent with the rank deficiency detection of
## glm: unused levels of factors are dropped and a factor with a single level
## makes the model rank deficient
multinom_rank <- function(model, mm, nb_outputs) {
  nb_coeffs <- length(stats::coef(model))
  if (ncol(mm) == 0) {
    nb_coeffs
  } else {
    mm <- droplevels(mm)
    if (any(sapply(mm, function(v) is.factor(v) && nlevels(v) < 2L))) {
      0
    } else {
      X <- stats::model.matrix(~., data = mm)
      X_rank <- qr(X, tol = min(1e-07, stats::glm.control()$epsilon / 1000))$rank
      nb_coeffs - (ncol(X) - X_rank) * nb_outputs
    }
  }
}

fit_glm <- function(target, mm, nb_vals, control) {
  ## the engines keep the environment of their formula (this function): an
  ## unforced argument would keep its whole chain of calling frames
  force(target)
  force(mm)
  force(nb_vals)
  force(control)
  assertthat::assert_that(nrow(mm) > 0)
  engine <- getOption("mixvlmc.predictive")
  assertthat::assert_that(engine %in% c("glm", "multinom"))
  target_dist <- table(target)
  non_empty <- target_dist[target_dist > 0]
  if (length(non_empty) == 1) {
    ## degenerate case
    constant_model(target, mm, nb_vals, control$pseudo_obs)
  } else {
    if (engine == "glm") {
      if (nb_vals == 2) {
        if (ncol(mm) > 0) {
          mm$target <- target
          try_glm <- try(
            withCallingHandlers(
              warning = glm_warning_ignore,
              result <-
                stats::glm(target ~ .,
                  data = mm, family = stats::binomial(),
                  x = FALSE, y = FALSE,
                  model = FALSE, control = stats::glm.control(maxit = getOption("mixvlmc.maxit"))
                )
            ),
            silent = TRUE
          )
          if (inherits(try_glm, "try-error")) {
            err_cond <- as.character(attr(try_glm, "condition"))
            if (stringr::str_detect(
              err_cond,
              stringr::coll(gettext("contrasts can be applied only to factors with 2 or more levels",
                domain = "R-stats"
              ))
            ) || stringr::str_detect(
              err_cond, "contrasts can be applied only to factors with 2 or more levels"
            )) {
              ## fake result, interpreted as a low rank result
              result <- structure(list(coefficients = c(NA), ll = NA, rank = 0, target = NA), class = "constant_model")
            } else {
              stop(attr(try_glm, "condition"))
            }
          }
        } else {
          withCallingHandlers(
            warning = glm_warning_ignore,
            result <-
              stats::glm(target ~ 1,
                family = stats::binomial(),
                x = FALSE, y = FALSE,
                model = FALSE, control = stats::glm.control(maxit = getOption("mixvlmc.maxit"))
              )
          )
        }
        if (inherits(result, "glm")) {
          if (!is_glm_low_rank(result)) {
            ## check only convergence for full rank models
            if (!result$converged) {
              warning("glm.fit did not converge")
            }
          } else {
            ## signal non convergence
            if (!result$converged) {
              message("glm.fit did not converge for a discarded low rank model")
            }
          }
        }
      } else {
        if (ncol(mm) > 0) {
          mm$target <- target
          try_vglm <- try(
            withCallingHandlers(
              warning = vgam_warning_ignore,
              ## VGAM breaks ties at random during the fit (see
              ## multilogit_inverse()): a fixed seed makes the fit reproducible
              ## and leaves the random number generator of the user unchanged
              result <- withr::with_seed(0L, VGAM::vglm(target ~ .,
                data = mm, family = VGAM::multinomial(refLevel = 1),
                x.arg = FALSE, y.arg = FALSE, model = FALSE,
                maxit = getOption("mixvlmc.maxit")
              ))
            ),
            silent = TRUE
          )
          if (inherits(try_vglm, "try-error")) {
            err_cond <- as.character(attr(try_vglm, "condition"))
            err_to_ignore <- list(
              stringr::coll("vglm() only handles full-rank models (currently)"),
              stringr::coll("Error in if (min(ans) == 0 || max(ans) == 1)"),
              stringr::coll("there are NAs in eta in @inverse")
            )
            catched <- FALSE
            for (msg in err_to_ignore) {
              if (stringr::str_detect(err_cond, msg)) {
                ## "fake" result, interpreted as a low rank result
                result <- structure(list(coefficients = c(NA), ll = NA, rank = 0, target = NA), class = "constant_model")
                catched <- TRUE
                break
              }
            }
            if (!catched) {
              stop(attr(try_vglm, "condition"))
            }
          }
        } else {
          try_vglm <- try(
            withCallingHandlers(
              warning = vgam_warning_ignore,
              ## fixed seed: see above
              result <- withr::with_seed(0L, VGAM::vglm(target ~ 1,
                data = mm, family = VGAM::multinomial(refLevel = 1),
                x.arg = FALSE, y.arg = FALSE, model = FALSE,
                maxit = getOption("mixvlmc.maxit")
              ))
            ),
            silent = TRUE
          )
          if (inherits(try_vglm, "try-error")) {
            stop(attr(try_vglm, "condition"))
          }
        }
        if (inherits(result, "vglm")) {
          if (is_glm_low_rank(result)) {
            if (result@iter >= getOption("mixvlmc.maxit")) {
              message("vglm.fit did not converge for a discarded low rank model")
            }
          } else {
            if (result@iter >= getOption("mixvlmc.maxit")) {
              warning("vglm.fit did not converge")
            }
          }
        }
      }
      result
    } else if (engine == "multinom") {
      if (ncol(mm) > 0) {
        ## upper bound of the number of weights (nnet limits it to 1000 by default)
        max_weights <- (2L + sum(sapply(mm, function(v) if (is.factor(v)) nlevels(v) else 1L))) * nb_vals
        mm$target <- target
        try_nnet <- try(
          withCallingHandlers(
            warning = multinom_warning_ignore_generator(target, target_dist),
            result <- nnet::multinom(target ~ .,
              data = mm, trace = FALSE, maxit = getOption("mixvlmc.maxit"),
              MaxNWts = max_weights
            )
          ),
          silent = TRUE
        )
      } else {
        try_nnet <- try(
          withCallingHandlers(
            warning = multinom_warning_ignore_generator(target, target_dist),
            result <- nnet::multinom(target ~ 1, trace = FALSE, maxit = getOption("mixvlmc.maxit"))
          ),
          silent = TRUE
        )
      }
      if (inherits(try_nnet, "try-error")) {
        stop(attr(try_nnet, "condition"))
      }
      result$rank <- multinom_rank(result, mm[setdiff(names(mm), "target")], length(non_empty) - 1L)
      result
    } else {
      ## should not happen
      NULL
    }
  }
}
