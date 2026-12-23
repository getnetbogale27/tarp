test_that("TARP leaves the user's random numbers as they were", {
  P <- tarp_simulate(seed = 11)
  set.seed(5); want <- runif(3)
  set.seed(5); tarp_simulate(seed = 1); expect_equal(runif(3), want)
  set.seed(5); res <- tarp_run(P); expect_equal(runif(3), want)
  expect_true("imputation" %in% res$repairs$method || any(is.finite(res$repairs$imputed)))
  set.seed(5); tarp_repair_review(P, res); expect_equal(runif(3), want)
})

test_that("a seed is not left behind where there was none", {
  g <- globalenv(); old <- .rng_state()
  on.exit(.rng_restore(old))
  .rng_restore(NULL)
  tarp_simulate(seed = 1)
  expect_false(exists(".Random.seed", envir = g, inherits = FALSE))
})

test_that("simulating without a seed gives a new panel each time", {
  set.seed(2); a <- tarp_simulate()$seed; b <- tarp_simulate()$seed
  expect_false(a == b)
})
