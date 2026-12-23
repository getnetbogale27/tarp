P <- tarp_simulate(seed = 11)
res <- tarp_run(P)

test_that("the value as recorded gives the verdict of the run, its repair does not", {
  e <- res$repairs[res$repairs$method == "interpolation", ][1, ]
  w <- tarp_what_if(P, e$country, e$variable, e$year, c(e$original, e$repaired))
  expect_equal(w$value, c(e$original, e$repaired))
  expect_equal(w$verdict[1], "error"); expect_equal(round(w$score[1], 3), e$error_score)
  expect_false(w$verdict[2] == "error")
  ex <- tarp_explain(P, e$country, e$variable, e$year)
  expect_equal(w$own_trend_z[1], ex$evidence$own_trend_z)
  expect_equal(w$peers_z[1], ex$evidence$peers_z)
})

test_that("a wrong cell or value is refused", {
  expect_error(tarp_what_if(P, "Nowhere", P$ind[1], 2005, 1), "No such country and year")
  expect_error(tarp_what_if(P, P$countries[1], P$ind[1], 1900, 1), "No such country and year")
  expect_error(tarp_what_if(P, P$countries[1], "none", 2005, 1), "No such indicator")
  expect_error(tarp_what_if(P, P$countries[1], P$ind[1], 2005, NA_real_), "numbers")
})
