sim <- tarp_simulate(seed = 11, n_region = 2, n_errors = 12, n_shocks = 3)
d <- cbind(sim$df, sim$X)
x <- tarp(d, progress = FALSE)

test_that("tarp() gives the same result as the single steps", {
  chk <- tarp_validate(d); P <- tarp_prepare(d, chk); r <- tarp_run(P)
  same <- c("verdicts", "repairs", "counts", "settings", "peers")
  expect_equal(x$result[same], r[same])
  expect_equal(nrow(x$flags), nrow(r$verdicts))
  expect_equal(sum(is.finite(x$flags$proposed)), nrow(r$repairs))
  expect_false(is.unsorted(match(x$flags$verdict, c("error", "review", "keep"))))
})

test_that("columns can be named, and a wrong call is explained", {
  e <- d; names(e)[1:3] <- c("Nation state", "area", "period")
  expect_error(tarp(e, progress = FALSE), "Name it with year")
  y <- tarp(e, country = "Nation state", year = "period", region = "area", progress = FALSE)
  expect_equal(y$flags, x$flags)
  expect_error(tarp("file.csv"), "data frame")
  expect_error(tarp(d, pct = "nothing"), "Not a column")
  expect_error(tarp(d[d$year < 2005, ], progress = FALSE), "at least 8")
})

test_that("cells with text stop the run, or are missing on request", {
  e <- d; e$literacy_rate <- as.character(e$literacy_rate); e$literacy_rate[4] <- "n/a!"
  expect_error(tarp(e, progress = FALSE), "\"n/a!\" (literacy_rate, row 4)", fixed = TRUE)
  y <- tarp(e, text = "missing", progress = FALSE)
  expect_true(is.na(y$panel$X[y$panel$df$country == e$country[4] & y$panel$df$year == e$year[4], "literacy_rate"]))
  expect_output(print(y), "treated as missing")
})

test_that("limits of an indicator are used", {
  e <- d; e$poverty_rate[7] <- -500
  expect_false("impossible" %in% tarp(e, progress = FALSE)$flags$error_type)
  y <- tarp(e, nonneg = "poverty_rate", progress = FALSE)
  expect_equal(y$flags$error_type[y$flags$value == -500], "impossible")
})

test_that("tarp_clean() repairs data errors only, or what the decisions say", {
  out <- tarp_clean(x)
  E <- x$flags[x$flags$verdict == "error" & is.finite(x$flags$proposed), ]
  expect_equal(nrow(out$log), nrow(E)); expect_true(all(out$log$decision == "accept"))
  M <- as.matrix(out$cleaned[, x$panel$ind]); O <- x$panel$X
  at <- cbind(match(paste(E$country, E$year), paste(out$cleaned$country, out$cleaned$year)), match(E$variable, x$panel$ind))
  expect_identical(unname(M[at]), E$proposed)
  M[at] <- O[at]; expect_identical(unname(M), unname(O))                # nothing else changed
  k <- x$flags[1:3, ]; k$action <- c("accept", "keep", "custom"); k$value <- c(NA, NA, 9)
  log <- tarp_clean(x, k)$log
  expect_equal(log$final, c(k$proposed[1], x$flags$value[2], 9))
  k$action[1] <- "delete"; expect_error(tarp_clean(x, k), "Unknown action")
  k$action[1] <- "keep"; k$year[1] <- 1900; expect_error(tarp_clean(x, k), "not flagged")
  expect_equal(nrow(tarp_clean(x, k[0, ])$log), 0)
})

test_that("the cleaned table does not round the numbers", {
  e <- d; e$people <- 123456789 + 1000003 * (e$year - 2000) + seq_len(nrow(e)); e$rate <- e$literacy_rate / 7
  y <- tarp(e, progress = FALSE)
  k <- y$flags[1:2, ]; k$action <- c("accept", "custom"); k$value <- c(NA, 987654321.25)
  out <- tarp_clean(y, k[0, ])$cleaned
  m <- match(paste(e$country, e$year), paste(out$country, out$year))
  expect_identical(out$people[m], e$people); expect_equal(out$rate[m], e$rate, tolerance = 1e-13)
  z <- tarp_clean(y, k)
  expect_identical(z$cleaned[[k$variable[1]]][z$cleaned$country == k$country[1] & z$cleaned$year == k$year[1]], z$log$final[1])
  expect_identical(z$cleaned[[k$variable[2]]][z$cleaned$country == k$country[2] & z$cleaned$year == k$year[2]], 987654321.25)
})

test_that("the summary counts every flag of one country once", {
  s <- summary(x)
  one <- !grepl(" = ", x$flags$variable, fixed = TRUE)
  expect_equal(sum(s$countries$error), sum(x$flags$verdict == "error" & x$flags$country != "ALL"))
  expect_gte(sum(s$indicators$review), sum(x$flags$verdict == "review" & one))
  expect_setequal(s$indicators$variable, x$panel$ind)
  expect_output(print(s), "Clearest data errors"); expect_output(print(x), "Nothing was changed")
})

test_that("the plots draw and give back what they show", {
  f <- tempfile(fileext = ".pdf"); grDevices::pdf(f); on.exit({ grDevices::dev.off(); unlink(f) })
  before <- graphics::par("mar", "las")
  expect_true(all(c("error", "review") %in% names(plot(x))))
  e <- x$flags[1, ]; s <- plot(x, e$country, e$variable, main = "My title", col.lab = "red")
  expect_equal(s$proposed[s$year == e$year], e$proposed)
  expect_equal(graphics::par("mar", "las"), before)
  expect_error(plot(x, e$country), "both"); expect_error(plot(x, "Nowhere", e$variable), "No such country")
})

test_that("the other functions take a tarp object", {
  e <- x$flags[1, ]
  expect_equal(tarp_explain(x, e$country, e$variable, e$year), tarp_explain(x$panel, e$country, e$variable, e$year))
  expect_equal(tarp_what_if(x, e$country, e$variable, e$year, 50)$value, 50)
  expect_equal(tarp_methods_text(x), tarp_methods_text(x$result))
  y <- tarp(d, p = tarp_config(err_cut = 0.99), progress = FALSE)        # the settings of the run are used
  v <- y$flags[y$flags$country == e$country & y$flags$variable == e$variable & y$flags$year == e$year, ]
  expect_equal(tarp_explain(y, e$country, e$variable, e$year)$verdict, v$verdict)
})

test_that("a clean table, or a run without repairs, is not an error", {
  q <- expand.grid(year = 2001:2012, country = paste("Area", 1:4), stringsAsFactors = FALSE)
  q$a <- q$year; q$b <- 2 * q$year + 1
  y <- tarp(q, progress = FALSE)
  expect_output(print(y), "0 data errors"); expect_output(print(summary(y)), "0 data errors")
  if (!any(y$flags$verdict != "keep")) expect_message(plot(y), "nothing to plot")
  expect_equal(nrow(tarp_clean(y)$cleaned), nrow(q))
  z <- tarp(d, repair = FALSE, progress = FALSE)
  expect_true(all(is.na(z$flags$proposed))); expect_equal(nrow(tarp_clean(z)$log), 0)
})
