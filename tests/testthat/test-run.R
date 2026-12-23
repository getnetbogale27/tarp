P <- tarp_simulate(seed = 11)
res <- tarp_run(P)

test_that("tarp_run classifies a simulated panel with known truth", {
  expect_s3_class(res, "tarp_result")
  expect_equal(res$counts[["cells"]], length(P$X))
  err <- res$verdicts[res$verdicts$verdict == "error", ]
  truth <- P$truth[cbind(match(paste(err$country, err$year), paste(P$df$country, P$df$year)),
                         match(err$variable, P$ind))]
  expect_gt(mean(truth == "error"), 0.8)          # flagged errors are mostly real errors
  expect_equal(nrow(res$repairs), nrow(err))       # one repair per error
})

test_that("tarp_explain gives a plain-language reason", {
  e1 <- res$verdicts[res$verdicts$verdict == "error", ][1, ]
  ex <- tarp_explain(P, e1$country, e1$variable, e1$year)
  expect_equal(ex$verdict, "error")
  expect_match(ex$sentence, "data error")
  expect_true(all(c("own_trend_z", "peers_z", "related_moved") %in% names(ex$evidence)))
  expect_equal(nrow(ex$series), length(P$years))
})

test_that("decisions are applied and logged", {
  e <- res$repairs[1:2, ]
  dec <- data.frame(country = e$country, year = e$year, variable = e$variable,
                    action = c("accept", "keep"), value = NA, note = c("", "checked"))
  out <- tarp_apply_decisions(P, res, dec)
  r1 <- which(out$cleaned$country == e$country[1] & out$cleaned$year == e$year[1])
  expect_equal(out$cleaned[[e$variable[1]]][r1], signif(e$repaired[1], 7))
  expect_equal(out$log$final[2], out$log$original[2])
  expect_match(out$cleaned$repaired_cells[r1], e$variable[1])
})

test_that("exports are safe for spreadsheets", {
  d <- tarp_safe_export(data.frame(a = c("=SUM(A1)", "ok", "-3"), stringsAsFactors = FALSE))
  expect_equal(d$a, c("'=SUM(A1)", "ok", "-3"))
})

test_that("methods text and settings json describe the run", {
  expect_match(tarp_methods_text(res), "Begashaw, Zewotir and Harrar, 2026", fixed = TRUE)
  js <- jsonlite::fromJSON(tarp_settings_json(res))
  expect_equal(js$settings$err_cut, 0.70)
})

test_that("methods text reports what was done with the flagged values", {
  nfl <- sum(res$verdicts$verdict %in% c("error", "review"))
  m0 <- tarp_methods_text(res)
  expect_false(grepl("repaired after review", m0))
  expect_match(m0, sprintf("None of the %s flagged values has been reviewed, so no value was changed.",
                           format(nfl, big.mark = ",")), fixed = TRUE)
  k <- res$repairs[1, ]
  m2 <- tarp_methods_text(res, data.frame(country = k$country, year = k$year, variable = k$variable, action = "keep"))
  expect_match(m2, "1 was kept as recorded and", fixed = TRUE)
  expect_match(m2, "No value was changed.", fixed = TRUE)
  e <- res$repairs[1:3, ]
  dec <- data.frame(country = e$country, year = e$year, variable = e$variable,
                    action = c("accept", "custom", "checked"), value = c(NA, 1.5, NA), note = "")
  m1 <- tarp_methods_text(res, dec)
  expect_match(m1, "1 was replaced by the proposed repair, 1 was replaced by a corrected value entered by the analyst, 1 was kept as recorded (1 of them after checking at the source) and", fixed = TRUE)
  expect_match(m1, sprintf("%s were not reviewed and left unchanged.", format(nfl - 3, big.mark = ",")), fixed = TRUE)
  expect_false(grepl("No value was changed", m1))
})

test_that("isolated spikes are interpolated, other error cells imputed", {
  R <- res$repairs
  expect_true(all(R$method %in% c("interpolation", "imputation")))
  key <- paste(P$df$country, P$df$year)
  E <- res$verdicts[res$verdicts$verdict == "error", ]
  X <- P$X; X[cbind(match(paste(E$country, E$year), key), match(E$variable, P$ind))] <- NA
  i <- R$method == "interpolation"
  ci <- match(R$variable[i], P$ind)
  nb <- (X[cbind(match(paste(R$country[i], R$year[i] - 1), key), ci)] +
         X[cbind(match(paste(R$country[i], R$year[i] + 1), key), ci)]) / 2
  expect_equal(R$repaired[i], round(nb, 4))
  expect_equal(R$repaired[!i], R$imputed[!i])
})

test_that("twin values and a duplicated column are found, explained and never repaired", {
  P2 <- P
  P2$X[3, 2] <- P2$X[3, 1] <- 12.3456                          # a twin in one country-year
  y <- P2$years[length(P2$years)]; r <- which(P2$df$year == y)
  P2$X[r, 4] <- P2$X[r, 5]                                      # a column filled with another
  P2$base <- NULL                                               # values changed: recompute the baseline
  Q <- tarp_consistency(P2)
  expect_true(any(Q$error_type == "twin" & Q$country == P2$df$country[3] & Q$year == P2$df$year[3] &
                  Q$variable == paste(P2$ind[1:2], collapse = " = ")))
  expect_true(any(Q$error_type == "systematic" & Q$year == y &
                  Q$variable == paste(P2$ind[4:5], collapse = " = ")))
  expect_equal(Q$verdict[Q$error_type == "twin"][1], "review")
  expect_equal(Q$verdict[Q$error_type == "systematic"][1], "error")
  ex <- tarp_explain(P2, P2$df$country[3], paste(P2$ind[1:2], collapse = " = "), P2$df$year[3])
  expect_equal(ex$kind, "twin"); expect_match(ex$sentence, "exactly the same value")
  ex2 <- tarp_explain(P2, "ALL", paste(P2$ind[4:5], collapse = " = "), y)
  expect_equal(ex2$kind, "systematic"); expect_match(ex2$sentence, "identical for")
  res2 <- tarp_run(P2)
  expect_false(any(grepl(" = ", res2$repairs$variable, fixed = TRUE)))
  dec <- data.frame(country = "ALL", year = y, variable = paste(P2$ind[4:5], collapse = " = "),
                    action = "accept", value = NA, note = "")
  out <- tarp_apply_decisions(P2, res2, dec)
  expect_equal(out$log$decision, "keep")                     # nothing to accept: kept as reported
})

test_that("values referred for checking can be repaired as data errors", {
  rv <- res$verdicts[res$verdicts$verdict == "review" & !tarp:::.is_consistency(res$verdicts), ]
  skip_if(nrow(rv) < 2)
  all <- tarp_repair_review(P, res)
  expect_equal(nrow(all), nrow(rv))
  expect_true(all(is.finite(all$repaired)))
  expect_true(all(all$method %in% c("interpolation", "imputation")))
  # the same repair alone as in bulk
  k <- function(d) paste(d$country, d$year, d$variable)
  one <- tarp_repair_review(P, res, rv[2, ])
  expect_equal(one$repaired, all$repaired[match(k(rv[2, ]), k(all))])
  # data errors and cells kept as real are not repaired here
  other <- res$verdicts[res$verdicts$verdict != "review", ][1:3, ]
  expect_equal(nrow(tarp_repair_review(P, res, other)), 0)
  # a decision without a value uses the repair; one with a value uses the value
  dec <- data.frame(country = rv$country[1:2], year = rv$year[1:2], variable = rv$variable[1:2],
                    action = "repair_unchecked", value = c(NA, 42), note = "")
  out <- tarp_apply_decisions(P, res, dec)
  expect_equal(out$log$final[1], all$repaired[match(k(rv[1, ]), k(all))])
  expect_equal(out$log$final[2], 42)
  expect_match(tarp_methods_text(res, dec), "2 referred for checking could not be checked at the source and were repaired as data errors")
})
