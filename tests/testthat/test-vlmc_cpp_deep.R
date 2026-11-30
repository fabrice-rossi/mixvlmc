## The C++ backend builds the complete suffix tree, whose depth is the length of
## the longest repeat in the time series. A long run of a single state gives a
## tree with one explicit node per position along the run: the functions that
## walk the tree must not use recursion (or the C stack overflows).

deep_run <- function(n) {
  c(rep(0L, n), 1L, 0L)
}

test_that("the C++ backend handles very deep unpruned trees", {
  skip_on_cran()
  x <- deep_run(3e5)
  expect_no_error(model <- vlmc(x, max_depth = length(x), backend = "C++"))
  expect_no_error(cutoff(model))
  ## positions are not kept: their storage is quadratic for this time series
  expect_no_error(model_ctx <- ctx_tree(x,
    max_depth = length(x), keep_position = FALSE,
    backend = "C++"
  ))
  expect_no_error(depth(model_ctx))
})

test_that("tune_vlmc works on time series with long runs with the C++ backend", {
  skip_on_cran()
  x <- deep_run(3e5)
  expect_no_error(tuned <- tune_vlmc(x, backend = "C++"))
  expect_s3_class(as_vlmc(tuned), "vlmc_cpp")
})

test_that("deep trees give the same results as moderately deep ones", {
  ## on a shorter run (the R backend uses recursion in R, which limits the
  ## depth), the C++ backend must agree with the R backend
  x <- deep_run(100)
  r_model <- vlmc(x, max_depth = length(x), cutoff = 0.1, backend = "R")
  cpp_model <- vlmc(x, max_depth = length(x), cutoff = 0.1, backend = "C++")
  expect_equal(depth(cpp_model), depth(r_model))
  expect_equal(context_number(cpp_model), context_number(r_model))
  expect_equal(cutoff(cpp_model), cutoff(r_model))
  expect_equal(
    tune_vlmc(x, backend = "C++")$results,
    tune_vlmc(x, backend = "R")$results
  )
})
