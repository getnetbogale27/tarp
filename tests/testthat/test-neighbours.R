africa <- .africa_geo()$centroids$country

test_that("African neighbours follow the rule of the paper (Section 3.3)", {
  nb <- tarp_neighbours(africa)
  expect_setequal(nb[["Ethiopia"]], c("Djibouti", "Eritrea", "Kenya", "Somalia", "South Sudan", "Sudan", "Uganda", "Rwanda"))
  expect_equal(names(nb)[lengths(nb) != 8], "DRC")
  expect_length(nb[["DRC"]], 9)
  expect_false(any(mapply(function(i, p) i %in% p, names(nb), nb)))
})

test_that("other names are recognised, unknown countries are not guessed", {
  nb <- tarp_neighbours(c("Côte d’Ivoire", "Congo, Dem. Rep.", "Congo, Rep.", "Central African Republic", "The Gambia"))
  expect_length(nb, 5)
  expect_true(all(lengths(nb) == 4))                       # few countries: all the others
  expect_null(tarp_neighbours(c("Kenya", "France")))
  expect_equal(tarp_unknown_countries(c("Kenya", "France")), "France")
  expect_null(tarp_neighbours(c("Eswatini", "Swaziland"))) # the same country twice
})

test_that("the peers of a panel follow the choice, and the region is the fallback", {
  d <- expand.grid(year = 2001:2012, country = c("Kenya", "Uganda", "Ghana", "Togo"), stringsAsFactors = FALSE)
  d$region <- rep(c("E", "W"), each = 24); d$x <- sin(seq_len(48)); d$y <- cos(seq_len(48) / 3)
  chk <- tarp_validate(d)
  expect_equal(tarp_run(tarp_prepare(d, chk))$peers, "neighbours")
  expect_equal(tarp_run(tarp_prepare(d, chk, peers = "region"))$peers, "region")
  d$country <- paste("Area", d$country); chk <- tarp_validate(d)
  P <- tarp_prepare(d, chk); expect_null(P$nb)
  expect_error(tarp_prepare(d, chk, peers = "neighbours"), "neighbours are known only")
  expect_equal(tarp_run(tarp_prepare(d[, -3], tarp_validate(d[, -3])))$peers, "all")
})

test_that("the benchmark's countries have neighbours on its map", {
  P <- tarp_panel_benchmark()
  expect_setequal(names(P$nb), P$countries)
  expect_true(all(lengths(P$nb) >= 8))
  expect_null(tarp_panel_benchmark(peers = "region")$nb)
})

test_that("a file that is too large is stopped by the check, not by the run", {
  d <- cbind(tarp_simulate(seed = 1)$df, tarp_simulate(seed = 1)$X)
  chk <- tarp_validate(d, max_cells = 1000)
  expect_false(chk$ok); expect_true("too_large" %in% chk$issues$code)
  expect_true(tarp_validate(tarp_benchmark()$panel)$ok)    # 580,125 cells
})
