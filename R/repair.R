## Ported verbatim from Manuscripts/paper1_data_quality/shiny_app/tar_core.R
## (lines 330-371, 562-599). Do not change the logic here without re-running the
## paper-match test of the research repository.
## tarp_repair_panel() adds the repair rule of the paper (Section 3.8; 04_impute.R,
## lines 120-132): isolated spikes are interpolated, other error cells imputed.

## ---- repair: single-variable PMM pass (04_impute.R, one target) -------
## Flagged cells are set to missing and re-drawn m times by predictive mean
## matching from a regression on the series' own lag & lead, its most
## correlated indicators, year and country fixed effects.
tarp_repair <- function(P, A, which_years, m = 20, ncorr = 10, k = 5, seed = 1) {
  if (!length(which_years)) return(NULL)
  rng <- .rng_state(); on.exit(.rng_restore(rng))     # leave the user's random numbers as they were
  set.seed(seed)
  v <- A$variable; N <- nrow(P$X)
  X <- P$Xclean; X[A$idx, ] <- ifelse(is.na(A$Xc), P$Xclean[A$idx, ], A$Xc)
  y <- P$X[, v]; y[A$idx] <- A$Xc[, v]
  tgt <- A$idx[match(which_years, A$tab$year)]
  y[tgt] <- NA
  ctr <- colMeans(X, na.rm = TRUE)
  scl <- apply(X, 2, function(z) { s <- sd(z, na.rm = TRUE); if (is.na(s) || s == 0) 1 else s })
  Z <- sweep(sweep(X, 2, ctr, "-"), 2, scl, "/")
  yz <- (y - ctr[[v]]) / scl[[v]]
  cc <- abs(P$C[, v]); cc[v] <- NA
  top <- head(order(cc, decreasing = TRUE, na.last = NA), ncorr)
  key <- paste(P$df$country, P$df$year)
  prev <- match(paste(P$df$country, P$df$year - 1), key)
  nxt  <- match(paste(P$df$country, P$df$year + 1), key)
  fill <- function(z) {            # neighbours: observed value, else series median
    med <- ave(z, P$df$country, FUN = function(q) median(q, na.rm = TRUE))
    ifelse(is.na(z), med, z)
  }
  yf <- fill(yz)
  lag <- ifelse(is.na(prev), yf, yf[prev]); lead <- ifelse(is.na(nxt), yf, yf[nxt])
  Xc <- cbind(lag = lag, lead = lead, Z[, top, drop = FALSE], year = as.numeric(scale(P$df$year)))
  obs <- which(!is.na(yz))
  ## the fit with country fixed effects; .fe_fitted gives the same fitted values
  ## without the country dummies when that is exact, and NULL otherwise
  yh <- .fe_fitted(Xc, yz, obs, P$df$country)
  if (is.null(yh)) {
    Pm <- cbind(1, Xc, model.matrix(~ factor(P$df$country))[, -1, drop = FALSE])
    fit <- lm.fit(x = Pm[obs, , drop = FALSE], y = yz[obs])
    b <- fit$coefficients; b[is.na(b)] <- 0
    yh <- as.numeric(Pm %*% b)
  }
  out <- lapply(tgt, function(t) {
    donors <- obs[order(abs(yh[obs] - yh[t]))[1:min(k, length(obs))]]
    draws <- yz[sample(donors, m, replace = TRUE)] * scl[[v]] + ctr[[v]]
    data.frame(year = P$df$year[t], imputed = mean(draws), sd = sd(draws),
               lo = min(draws), hi = max(draws))
  })
  do.call(rbind, out)
}

## Fitted values of a regression with country fixed effects, by removing each
## country's mean (the within estimator) instead of fitting one dummy column per
## country: the same fit, much faster for many countries. Used only when it is
## exactly the dummy-variable fit: every country has observed rows and the
## demeaned predictors have full rank. Otherwise NULL, and the caller fits the
## dummies.
.fe_fitted <- function(Xc, y, obs, country) {
  g <- factor(country); go <- g[obs]
  n_g <- tabulate(go, nlevels(g))
  if (any(n_g == 0) || anyNA(Xc[obs, ])) return(NULL)
  mx <- rowsum(Xc[obs, , drop = FALSE], go) / n_g
  my <- as.numeric(rowsum(y[obs], go)) / n_g
  fit <- lm.fit(x = Xc[obs, , drop = FALSE] - mx[as.integer(go), , drop = FALSE],
                y = y[obs] - my[as.integer(go)])
  if (fit$rank < ncol(Xc)) return(NULL)
  b <- fit$coefficients
  alpha <- my - as.numeric(mx %*% b)
  as.numeric(Xc %*% b) + alpha[as.integer(g)]
}

## ---- repair every cell classed as an error -------------------------------
## V: the verdict table of tarp_classify_panel. Returns one row per error cell
## with the original value and the proposed replacement (tarp_repair).
tarp_repair_panel <- function(P, V, p = TARP_DEFAULTS, progress = NULL) {
  E <- V[V$verdict == "error" & !.is_consistency(V), , drop = FALSE]   # duplications are not repaired
  if (!nrow(E)) return(data.frame(country = character(0), year = integer(0),
    variable = character(0), original = numeric(0), repaired = numeric(0), method = character(0),
    imputed = numeric(0), sd = numeric(0),
    error_type = character(0), error_score = numeric(0), stringsAsFactors = FALSE))
  key <- paste(E$country, E$variable, sep = "\r"); grp <- split(seq_len(nrow(E)), key)
  out <- vector("list", length(grp))
  ## no error cell may serve as a donor for another one
  Pd <- P
  Pd$X[cbind(match(paste(E$country, E$year), paste(P$df$country, P$df$year)),
             match(E$variable, P$ind))] <- NA
  ## repair rule of the paper (Section 3.8; 04_impute.R): an error cell whose two
  ## neighbouring years are observed and are not errors themselves is an isolated
  ## spike and is corrected by linear interpolation between them; any other error
  ## cell (at the end of a series, next to a gap or another error) keeps the
  ## imputation. The imputation sd is kept as the range of every repair.
  key <- paste(P$df$country, P$df$year)
  ci <- match(E$variable, P$ind)
  xp <- Pd$X[cbind(match(paste(E$country, E$year - 1), key), ci)]
  xn <- Pd$X[cbind(match(paste(E$country, E$year + 1), key), ci)]
  E$interp <- round((xp + xn) / 2, 4)
  for (g in seq_along(grp)) {
    e <- E[grp[[g]], , drop = FALSE]
    A <- tarp_analyse(P, e$country[1], e$variable[1], list(), p, light = TRUE)
    r <- tarp_repair(Pd, A, e$year)
    lo <- -Inf; hi <- Inf
    if (!is.null(P$bounds)) { lo <- P$bounds[e$variable[1], "lo"]; hi <- P$bounds[e$variable[1], "hi"] }
    imp <- pmin(pmax(r$imputed[match(e$year, r$year)], lo), hi)
    out[[g]] <- data.frame(country = e$country, year = e$year, variable = e$variable,
      original = A$tab$original[match(e$year, A$tab$year)],
      repaired = ifelse(is.na(e$interp), imp, e$interp),
      method = ifelse(is.na(e$interp), "imputation", "interpolation"),
      imputed = imp,
      sd = r$sd[match(e$year, r$year)], error_type = e$error_type,
      error_score = e$error_score, stringsAsFactors = FALSE)
    if (!is.null(progress)) progress(g / length(grp))
  }
  do.call(rbind, out)
}

## the panel as a table, with every repaired cell put in place
tarp_cleaned_table <- function(P, R) {
  X <- P$X
  if (nrow(R)) X[cbind(match(paste(R$country, R$year), paste(P$df$country, P$df$year)),
                       match(R$variable, P$ind))] <- R$repaired
  keep <- c("country", if (!identical(P$has_region, FALSE)) "region", "year")
  cbind(P$df[, keep, drop = FALSE], as.data.frame(signif(X, 7), check.names = FALSE))
}
