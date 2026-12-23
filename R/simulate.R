## Ported verbatim from Manuscripts/paper1_data_quality/shiny_app/tar_core.R
## (lines 373-469). Do not change the logic here without re-running the
## paper-match test of the research repository.

## =====================================================================
## Simulated panel with KNOWN truth
## =====================================================================
## A small panel built to behave like the SDG data: every series has a
## country level and a trend, indicators are correlated through a latent
## "development" factor and through group-level shocks, and two kinds of
## anomaly are inserted and remembered:
##   * data errors - one isolated cell (a spike or a x10 decimal slip)
##   * real shocks - one country-year in which many indicators move together
## Because the truth is known, the app can score TARP's verdicts against it.
SIM_INDICATORS <- list(
  Health      = c("infant_mortality", "life_expectancy", "immunisation_rate",
                  "clinic_density", "malnutrition_rate"),
  Economy     = c("income_per_capita", "unemployment_rate", "export_share",
                  "electricity_access", "poverty_rate"),
  Environment = c("forest_cover", "co2_per_capita", "clean_water_access",
                  "air_pollution", "crop_yield"),
  Education   = c("primary_enrolment", "literacy_rate", "pupil_teacher_ratio",
                  "secondary_completion", "years_of_schooling"))
SIM_BAD <- c("infant_mortality", "malnutrition_rate", "unemployment_rate", "poverty_rate",
             "air_pollution", "pupil_teacher_ratio")    # fall as development rises

## shape = "straight": near-linear trends, linear relations between indicators
## shape = "curved"  : S-curves, plateaus and kinks over time, and half of the
##                     indicators tied to the latent factor through a curved link
tarp_simulate <- function(seed = NULL, n_region = 4, n_per_region = 5, years = 2000:2024,
                         n_errors = 25, n_shocks = 7, p = TARP_DEFAULTS,
                         shape = c("straight", "curved")) {
  shape <- match.arg(shape)
  if (is.null(seed)) seed <- sample.int(1e6, 1)
  rng <- .rng_state(); on.exit(.rng_restore(rng))     # leave the user's random numbers as they were
  set.seed(seed)
  regions <- c("North", "East", "South", "West", "Central")[seq_len(n_region)]
  countries <- sprintf("Country %02d", seq_len(n_region * n_per_region))
  creg <- rep(regions, each = n_per_region)
  ind <- unlist(SIM_INDICATORS, use.names = FALSE); V <- length(ind)
  grp <- rep(names(SIM_INDICATORS), lengths(SIM_INDICATORS))
  Tn <- length(years); Cn <- length(countries); N <- Cn * Tn
  df <- data.frame(country = rep(countries, each = Tn), region = rep(creg, each = Tn),
                   year = rep(years, Cn), stringsAsFactors = FALSE)
  sgn <- ifelse(ind %in% SIM_BAD, -1, 1)
  dev <- rnorm(Cn) + rep(rnorm(n_region, 0, 0.6), each = n_per_region)  # development level
  load <- runif(V, 6, 10); slope <- runif(V, 0.5, 1.3); curve <- runif(V, -0.012, 0.012)
  X <- matrix(NA_real_, N, V, dimnames = list(NULL, ind))
  tt <- seq_len(Tn) - 1
  bent <- if (shape == "curved") sample(V, V %/% 2) else integer(0)   # curved link
  path <- function(pace) {                    # time path of one series
    if (shape == "straight") return(pace * tt)
    total <- pace * max(tt)
    switch(sample(3, 1),
      total / (1 + exp(-(tt - runif(1, 8, 16)) / runif(1, 2, 4))),          # S-curve
      total * (1 - exp(-tt / runif(1, 4, 9))) / (1 - exp(-max(tt) / 6.5)),  # plateau
      { k <- sample(7:17, 1); a <- runif(1, 0.2, 0.5)                       # kink
        ifelse(tt < k, a * pace * tt, a * pace * k + (2 - a) * pace * (tt - k)) })
  }
  for (ci in seq_len(Cn)) {
    rows <- (ci - 1) * Tn + seq_len(Tn)
    gf <- sapply(names(SIM_INDICATORS), function(g)           # group factor, AR(1)
      as.numeric(stats::filter(rnorm(Tn, 0, 0.45), 0.5, method = "recursive")))
    for (j in seq_len(V)) {
      pace <- slope[j] * (1 + 0.25 * dev[ci]) * runif(1, 0.8, 1.2)
      level <- if (j %in% bent) load[j] * 2.2 * (exp(0.7 * dev[ci]) - 1) else load[j] * dev[ci]
      X[rows, j] <- 50 + sgn[j] * (level + path(pace) + curve[j] * tt^2 * 10 +
                                     0.8 * gf[, grp[j]]) + rnorm(Tn, 0, 0.55)
    }
  }
  for (j in seq_len(V)) if (min(X[, j]) < 5) X[, j] <- X[, j] + (5 - min(X[, j]))  # keep values positive
  truth <- matrix("", N, V, dimnames = list(NULL, ind))
  noise <- 1.0                                              # residual scale used to size anomalies
  inner <- which(df$year > min(years) + 1 & df$year < max(years) - 1)
  ## real shocks: many indicators of one country-year move in a consistent direction
  shock_rows <- sample(inner, n_shocks)
  for (r in shock_rows) {
    hit <- sample(V, sample(10:14, 1)); dir <- sample(c(-1, 1), 1)
    X[r, hit] <- X[r, hit] + dir * sgn[hit] * runif(length(hit), 7, 11) * noise
    truth[r, hit] <- "shock"
  }
  ## data errors: isolated cells, never in a shock year or next to one
  near <- unlist(lapply(shock_rows, function(r) r + (-1:1)))
  pool <- setdiff(inner, near); err_rows <- sample(pool, n_errors)
  for (r in err_rows) {
    j <- sample(V, 1)
    X[r, j] <- if (runif(1) < 0.25) X[r, j] * 10 else
      X[r, j] + sample(c(-1, 1), 1) * runif(1, 8, 14) * noise
    truth[r, j] <- "error"
  }
  P <- list(df = df, X = X, Xclean = X, ind = ind, countries = countries, years = years,
            giqr = apply(X, 2, IQR, na.rm = TRUE),
            C = suppressWarnings(cor(X, use = "pairwise.complete.obs")),
            Cs = suppressWarnings(cor(X, use = "pairwise.complete.obs", method = "spearman")),
            shape = shape,
            unit = setNames(rep("simulated units", V), ind),
            label = setNames(paste("Simulated", gsub("_", " ", ind)), ind),
            group = setNames(grp, ind), truth = truth, seed = seed, source = "sim")
  P$base <- tarp_baseline(P, p)
  P
}

