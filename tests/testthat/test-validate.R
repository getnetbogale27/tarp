## 12 countries x 25 years = 300 rows, sorted as tarp_prepare() sorts them
sim <- tarp_simulate(seed = 4, n_region = 3, n_per_region = 4)
sample_table <- cbind(sim$df, sim$X)
names(sample_table)[names(sample_table) == "infant_mortality"] <- "under5_mortality_rate"

test_that("a clean sample table passes the check", {
  chk <- tarp_validate(sample_table)
  expect_true(chk$ok)
  expect_equal(chk$mapping$country, "country")
  expect_equal(length(chk$indicators), 20)
  expect_false(any(chk$issues$severity == "error"))
})

test_that("blocking and warning issues are found", {
  d <- sample_table
  d$under5_mortality_rate <- as.character(d$under5_mortality_rate)
  d$under5_mortality_rate[5] <- "n/a!"
  d <- rbind(d, d[10, ])
  d$notes <- "free text"
  chk <- tarp_validate(d)
  expect_false(chk$ok)
  expect_true("text_in_numeric" %in% chk$issues$code)
  expect_true("duplicates" %in% chk$issues$code)
  expect_true("non_numeric_column" %in% chk$issues$code)
  expect_equal(nrow(chk$text_cells), 1)
  expect_equal(chk$text_cells$value, "n/a!")
})

test_that("missing key columns are reported and can be mapped by hand", {
  d <- sample_table
  names(d)[names(d) == "country"] <- "nation_name"
  expect_false(tarp_validate(d)$ok)
  expect_true(tarp_validate(d, country = "nation_name")$ok)
})

test_that("tarp_prepare fixes text cells and drops duplicates", {
  d <- sample_table
  d$under5_mortality_rate <- as.character(d$under5_mortality_rate)
  d$under5_mortality_rate[5] <- "n/a!"
  d <- rbind(d, d[10, ])
  chk <- tarp_validate(d)
  P <- tarp_prepare(d, chk, text_fixes = data.frame(row = 5, column = "under5_mortality_rate",
                                                   value = "40.1"))
  expect_equal(nrow(P$X), 300)
  expect_equal(unname(P$X[5, "under5_mortality_rate"]), 40.1)
  P2 <- tarp_prepare(d, chk)
  expect_true(is.na(P2$X[5, "under5_mortality_rate"]))
})

test_that("the published constants are used, and can be overridden one by one", {
  expect_equal(tarp_config()$err_cut, 0.70)
  expect_equal(tarp_config(err_cut = 0.8)$err_cut, 0.8)
  expect_error(tarp_config(nonsense = 1), "Unknown")
})
