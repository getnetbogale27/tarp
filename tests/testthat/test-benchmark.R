## The simulated benchmark: reproducible, consistent with its truth, scored right.
bm <- tarp_benchmark()

test_that("the generator gives the same panel from the same seed", {
  env <- new.env(parent = globalenv()); sys.source(tarp_benchmark_script(), envir = env)
  again <- env$tarp_benchmark_generate()
  expect_identical(again$panel, bm$panel)
  expect_identical(again$errors, bm$errors)
  expect_equal(bm$info$countries, 195); expect_equal(bm$info$indicators, 85)
  expect_equal(nrow(bm$panel), 195 * 35)
})

test_that("objects of the user's workspace do not disturb the generator", {
  g <- globalenv(); g$t <- function(...) stop("the user's t()"); on.exit(rm("t", envir = g))
  old <- .bm_cache$bm; .bm_cache$bm <- NULL
  expect_identical(tarp_benchmark()$panel, old$panel)
})

test_that("every injected error changes its cell, and nothing else differs", {
  ind <- bm$dictionary$indicator
  A <- as.matrix(bm$panel[, ind]); B <- as.matrix(bm$clean[, ind])
  diff <- which(!(A == B | (is.na(A) & is.na(B))), arr.ind = TRUE)
  got <- paste(bm$panel$country[diff[, 1]], bm$panel$year[diff[, 1]], ind[diff[, 2]])
  want <- paste(bm$errors$country, bm$errors$year, bm$errors$indicator)
  expect_setequal(got, want)
  expect_true(all(bm$errors$value_reported != bm$errors$value_clean))
})

test_that("the score is right for a perfect and for an empty detector", {
  e <- bm$errors
  perfect <- list(verdicts = data.frame(country = e$country, year = e$year, variable = e$indicator,
                                        verdict = "error", error_type = "spike", stringsAsFactors = FALSE))
  s <- tarp_benchmark_score(perfect)
  expect_equal(unname(s$summary[["errors_caught_pct"]]), 100)
  expect_equal(unname(s$summary[["error_verdicts_correct_pct"]]), 100)
  expect_equal(s$clean$error, 0)
  none <- list(verdicts = perfect$verdicts[0, ])
  s0 <- tarp_benchmark_score(none)
  expect_equal(unname(s0$summary[["errors_caught_pct"]]), 0)
  expect_equal(s0$events$not_flagged, s0$events$cells)
})
