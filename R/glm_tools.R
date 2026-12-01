prepare_covariate <- function(covariate, ctx_match, d, from, ...) {
  UseMethod("prepare_covariate")
}

#' @exportS3Method
prepare_covariate.matrix <- function(covariate, ctx_match, d, from, with_intercept = FALSE, ...) {
  if (d > 0) {
    ncols <- ncol(covariate) * d
    if (with_intercept) {
      ncols <- ncols + 1
    }
    mm <- matrix(0, nrow = length(ctx_match), ncol = ncols)
    if (with_intercept) {
      mm[, 1] <- 1
    }
    tcol <- ncols
    for (step in 1:d) {
      for (p in ncol(covariate):1) {
        mm[, tcol] <- covariate[ctx_match + from + step, p]
        tcol <- tcol - 1
      }
    }
    mm
  } else {
    matrix(double(), ncol = 0, nrow = 1)
  }
}

#' @exportS3Method
prepare_covariate.data.frame <- function(covariate, ctx_match, d, from, ...) {
  if (d > 0) {
    res <- list()
    the_names <- names(covariate)
    for (step in 1:d) {
      for (p in 1:ncol(covariate)) {
        pre <- covariate[ctx_match + from + d - step + 1, p]
        if (is.list(pre)) {
          pre <- covariate[ctx_match + from + d - step + 1, ][[p]]
        }
        res[[paste0(the_names[p], "_", step)]] <- pre
      }
    }
    list2DF(res)
  } else {
    as.data.frame(matrix(double(), ncol = 0, nrow = 1))
  }
}

prepare_glm <- function(covariate, ctx_match, d, y, from = 0) {
  local_mm <- prepare_covariate(covariate, ctx_match, d, from)
  target <- y[ctx_match + from + d + 1]
  to_keep <- !is.na(target)
  list(local_mm = local_mm[to_keep, , drop = FALSE], target = target[to_keep])
}

sum_log_prob <- function(prob, indic) {
  pre_res <- sum(log(prob)[indic != 0])
  if (length(pre_res) == 0) {
    0
  } else {
    pre_res
  }
}

glm_drop_level_correction <- function(model, newdata, xlevels) {
  #  xlevels <- model$xlevels
  if (!is.null(xlevels)) {
    for (var in names(xlevels)) {
      nv <- newdata[[var]]
      if (length(levels(nv)) > length(xlevels[[var]])) {
        to_replace <- is.na(match(newdata[[var]], xlevels[[var]]))
        newdata[[var]][to_replace] <- xlevels[[var]][1]
      }
    }
  }
  newdata
}

vglm_predict_warning_ignore <- function(w) {
  if (stringr::str_detect(
    conditionMessage(w),
    stringr::coll("fitted probabilities numerically 0 or 1 occurred")
  )) {
    rlang::cnd_muffle(w)
  }
}

## Probabilities of the multinomial logistic model from its linear predictors
## eta (a matrix with one row per observation), with the first level (or the
## last one if ref_first is FALSE) as the reference level. This replaces
## VGAM::multilogitlink(eta, inverse = TRUE): VGAM normalises the exponentials
## with max.col(), which breaks ties at random and thus consumes random numbers
## (changing the state of the random number generator of the user and making
## simulations depend on the size of the training data).
multilogit_inverse <- function(eta, ref_first = TRUE) {
  if (ref_first) {
    x <- cbind(0, eta)
  } else {
    x <- cbind(eta, 0)
  }
  x_max <- x[cbind(seq_len(nrow(x)), max.col(x, ties.method = "first"))]
  probs <- exp(x - x_max)
  probs / rowSums(probs)
}

## Probabilities predicted by a vglm model (multinomial with the first level as
## the reference one) for the covariates mm. The linear predictors are computed
## by VGAM (without random numbers) and the probabilities by
## multilogit_inverse().
vglm_predict <- function(model, mm) {
  if (ncol(mm) == 0) {
    ## model without covariates: the linear predictors are the intercepts
    one_prob <- multilogit_inverse(matrix(stats::coef(model), nrow = 1))[1, ]
    probs <- matrix(one_prob, nrow = nrow(mm), ncol = length(one_prob), byrow = TRUE)
  } else {
    eta <- VGAM::predictvglm(model, mm, type = "link")
    probs <- multilogit_inverse(eta)
    dimnames(probs) <- list(rownames(eta), model@extra$colnames.y)
  }
  probs
}

## Probabilities predicted by a vglm model for its training data (see
## vglm_predict())
vglm_fitted <- function(model) {
  eta <- model@predictors
  probs <- multilogit_inverse(eta)
  dimnames(probs) <- list(rownames(eta), model@extra$colnames.y)
  probs
}

vglm_predict_no_warning <- function(model, mm) {
  try_vglm <- try(
    withCallingHandlers(
      warning = vglm_predict_warning_ignore,
      probs <- vglm_predict(model, mm)
    ),
    silent = TRUE
  )
  if (inherits(try_vglm, "try-error")) {
    stop(attr(try_vglm, "condition"))
  }
  probs
}
