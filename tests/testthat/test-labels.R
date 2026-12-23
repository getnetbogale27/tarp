test_that("indicators are shown by name, not by column name", {
  # common SDG indicators: their usual names
  expect_equal(tarp_indicator_label(c("under5_mortality_rate", "immunization_polio")),
               c("Under-five mortality rate", "Polio immunization"))
  P <- list(label = c(a_b = "My indicator"))
  expect_equal(tarp_indicator_label("a_b", P), "My indicator")
  # a user's own columns, written out in words
  expect_equal(tarp_indicator_label(c("school_enrolment_pct", "under5_deaths", "gdp_per_capita_usd", "electricity_access")),
               c("School enrolment (%)", "Under-five deaths", "GDP per capita (USD)", "Electricity access"))
  # names already written as names are kept; flags across indicators name each of them
  expect_equal(tarp_indicator_label("Life expectancy"), "Life expectancy")
  expect_equal(tarp_indicator_label("infant_mortality_rate = maternal_mortality_ratio"),
               "Infant mortality rate = Maternal mortality ratio")
  # every one of these indicators has its own name
  dd <- read.csv(system.file("labels", "indicator_names.csv", package = "tarp"), stringsAsFactors = FALSE, encoding = "UTF-8")
  expect_false(anyNA(dd$label)); expect_false(any(dd$label == "")); expect_false(anyDuplicated(dd$label) > 0)
  expect_false(any(grepl("_", dd$label)))
})

test_that("the explanation of a column duplication names the indicators", {
  P <- tarp_simulate(seed = 1)
  P$X[P$df$year == 2024, "literacy_rate"] <- P$X[P$df$year == 2024, "clinic_density"]
  ex <- tarp_explain(P, "ALL", "clinic_density = literacy_rate", 2024)
  expect_match(ex$sentence, "Clinic density and Literacy rate|Simulated clinic density and Simulated literacy rate")
  expect_false(grepl("_", ex$sentence))
})
