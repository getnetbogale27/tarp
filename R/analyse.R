## Ported verbatim from Manuscripts/paper1_data_quality/shiny_app/tar_core.R
## (lines 215-328, 471-485), except that the peers of the cross-sectional
## score are the panel's neighbours (P$nb, neighbours.R) when it has them. Do not change the logic here without re-running the
## paper-match test of the research repository.

## ---- the full analysis of one (country, indicator) series -------------
tarp_analyse <- function(P, country, variable, mods = list(), p = TARP_DEFAULTS,
                        light = FALSE) {   # light: skip the per-year peer tables
  base <- if (identical(P$base$p, p)) P$base else tarp_baseline(P, p)
  m <- tarp_apply_mods(P, country, variable, mods, p)
  idx <- m$idx; yr <- m$yr; Xc <- m$Xc; n <- length(yr)
  vi <- match(variable, P$ind)

  ## evidence for this country's block (recompute only the touched series)
  ZWc <- base$ZW[idx, , drop = FALSE]; MATc <- base$MAT[idx, , drop = FALSE]
  for (v in m$touched) {
    e <- series_evidence(yr, Xc[, v], P$giqr[[v]], p)
    ZWc[, v] <- e$zw; MATc[, v] <- e$material
  }
  x  <- Xc[, variable]; x0 <- P$X[idx, variable]
  ev <- series_evidence(yr, x, P$giqr[[variable]], p)

  ## naive robust z on the RAW (trending) values - for the masking contrast
  zraw <- rz(x)

  ## cross-section: robust z among the country's peers, itself included, same year:
  ## its geographic neighbours, or its region for a panel without neighbours
  region <- P$df$region[idx][1]
  peers_idx <- if (is.null(P$nb)) which(P$df$region == region) else
    which(P$df$country %in% c(country, P$nb[[country]]))
  zc <- rep(NA_real_, n); peers <- vector("list", n)
  for (t in seq_len(n)) {
    rows <- peers_idx[P$df$year[peers_idx] == yr[t]]
    vals <- P$X[rows, variable]
    me <- which(P$df$country[rows] == country)
    vals[me] <- x[t]
    zc[t] <- rz(vals)[me]
    if (!light) peers[[t]] <- data.frame(country = P$df$country[rows], value = vals,
                             me = seq_along(rows) == me, stringsAsFactors = FALSE)
  }

  ## cross-indicator corroboration
  part <- tarp_partners(P, variable, p)
  corrob <- rep(0, n); PZ <- NULL
  if (nrow(part)) {
    PZ <- sapply(seq_len(nrow(part)), function(j)
      ZWc[, part$variable[j]] * sign(part$cor[j]))
    PZ <- matrix(PZ, nrow = n, dimnames = list(NULL, part$variable))
    agree <- !is.na(PZ) & !is.na(ev$zw) & abs(PZ) > 1 & sign(PZ) == sign(ev$zw)
    corrob <- rowMeans(agree)
  }

  ## shock index: number of anomalous indicators in this country-year
  ANOM <- !is.na(ZWc) & abs(ZWc) > p$h_within & MATc
  shock <- rowSums(ANOM)

  ## impossible values (range / domain)
  u <- P$unit[[variable]]
  rd <- rep(FALSE, n)
  if (!is.null(P$bounds)) {            # an uploaded panel states its own bounds
    rd <- !is.na(x) & (x < P$bounds[variable, "lo"] | x > P$bounds[variable, "hi"])
  } else {
    if (!is.na(u) && u %in% PCT_UNITS && !(variable %in% GROWTH_VARS))
      rd <- rd | (!is.na(x) & (x < -0.01 | x > 100.01))
    if (!(variable %in% GROWTH_VARS) && !grepl("lulucf", variable))
      rd <- rd | (!is.na(x) & x < 0)
    if (variable %in% names(DOMAIN)) rd <- rd | (!is.na(x) & x > DOMAIN[[variable]])
  }

  zw <- ev$zw; mat <- ev$material
  big_w <- !is.na(zw) & abs(zw) > p$h_within & mat
  big_c <- !is.na(zc) & abs(zc) > p$h_cross
  candidate <- big_w | big_c | ev$reverts | ev$levelshift | rd |
    (!is.na(ev$growthz) & abs(ev$growthz) > p$h_within & mat)

  ## ---- classification (02_classify.R) --------------------------------
  cr <- corrob
  impossible <- rd
  spike  <- !impossible & ev$reverts
  lshift <- !impossible & !spike & ev$levelshift
  realt  <- !impossible & !spike & !lshift & big_c &
            (is.na(zw) | abs(zw) <= p$h_within | !mat)
  both   <- !impossible & !spike & !lshift & !realt & big_w & big_c
  within <- !impossible & !spike & !lshift & !realt & !both & big_w

  base_score <- rep(0.30, n); type <- rep("minor", n); cr_mult <- rep(1, n)
  base_score[impossible] <- 1; type[impossible] <- "impossible"
  base_score[spike] <- pmin(0.80 + 0.20 * pmin(abs(zw[spike]) / 20, 1), 0.99)
  cr_mult[spike] <- 1 - 0.5 * cr[spike]; type[spike] <- "spike"
  base_score[lshift] <- 0.55; cr_mult[lshift] <- 1 - 0.6 * cr[lshift]
  type[lshift] <- "level_shift"
  base_score[realt] <- 0.10; type[realt] <- "extreme_real"
  base_score[both] <- 0.55; cr_mult[both] <- 1 - 0.4 * cr[both]; type[both] <- "anomaly"
  base_score[within] <- 0.45; cr_mult[within] <- 1 - 0.4 * cr[within]
  type[within] <- "within_series"

  in_shock <- shock >= p$shock_k
  growthv  <- variable %in% GROWTH_VARS || grepl("growth", variable)
  adj <- spike | both | within | lshift
  shock_mult  <- ifelse(adj & in_shock, 0.45, 1)
  growth_mult <- ifelse(adj & growthv, 0.40, 1)
  score <- base_score * cr_mult * shock_mult * growth_mult
  type[adj & in_shock] <- paste0(type[adj & in_shock], "_comoves")
  verdict <- ifelse(score >= p$err_cut, "error",
                    ifelse(score >= p$review_cut, "review", "keep"))
  score[!candidate] <- NA; type[!candidate] <- NA; verdict[!candidate] <- "clean"

  tab <- data.frame(
    year = yr, original = x0, value = x, trend = ev$trend, resid = ev$resid,
    zw = zw, zraw = zraw, zc = zc, material = mat, reverts = ev$reverts,
    levelshift = ev$levelshift, growthz = ev$growthz, corroboration = corrob,
    shock = shock, candidate = candidate, type = type,
    base_score = base_score, cr_mult = cr_mult, shock_mult = shock_mult,
    growth_mult = growth_mult, score = score, verdict = verdict,
    stringsAsFactors = FALSE)

  list(tab = tab, country = country, variable = variable, region = region,
       unit = u, label = P$label[[variable]], partners = part, PZ = PZ,
       ANOM = ANOM, ZWc = ZWc, peers = peers, Xc = Xc, idx = idx,
       shock_vars = m$shock_vars, p = p, mods = mods)
}

## verdict of every flagged cell of a panel (same engine as the walkthrough)
tarp_classify_panel <- function(P, p = TARP_DEFAULTS, progress = NULL) {
  out <- vector("list", length(P$countries) * length(P$ind)); k <- 0
  for (cc in P$countries) {
    for (v in P$ind) {
      t <- tarp_analyse(P, cc, v, list(), p, light = TRUE)$tab; t <- t[t$candidate, ]
      k <- k + 1
      if (nrow(t)) out[[k]] <- data.frame(country = cc, year = t$year, variable = v,
        value = t$value, zw = round(t$zw, 2), zc = round(t$zc, 2),
        corroboration = round(t$corroboration, 2), shock = t$shock, error_type = t$type,
        error_score = round(t$score, 3), verdict = t$verdict, stringsAsFactors = FALSE)
    }
    if (!is.null(progress)) progress(match(cc, P$countries) / length(P$countries))
  }
  do.call(rbind, out)
}
