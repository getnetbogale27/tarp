## Ported verbatim from Manuscripts/paper1_data_quality/shiny_app/tar_core.R
## (lines 124-213). Do not change the logic here without re-running the
## paper-match test of the research repository.

## ZW / material for every cell of the (unmodified) panel
tarp_baseline <- function(P, p = TARP_DEFAULTS) {
  N <- nrow(P$X); V <- length(P$ind)
  ZW <- matrix(NA_real_, N, V, dimnames = list(NULL, P$ind))
  MAT <- matrix(FALSE, N, V, dimnames = list(NULL, P$ind))
  MADR <- matrix(NA_real_, length(P$countries), V,
                 dimnames = list(P$countries, P$ind))
  for (cc in P$countries) {
    idx <- which(P$df$country == cc); yr <- P$df$year[idx]
    for (v in seq_len(V)) {
      ## only what the baseline needs (same formulas as series_evidence)
      r <- as.numeric(robust_detrend(yr, P$X[idx, v], f = p$span))
      z <- rz(r)
      ZW[idx, v] <- pmax(pmin(z, p$zcap), -p$zcap)
      MAT[idx, v] <- is.finite(r) & P$giqr[v] > 0 & abs(r) > p$mat_frac * P$giqr[v]
      MADR[cc, v] <- mad(r, na.rm = TRUE)
    }
  }
  list(ZW = ZW, MAT = MAT, MADR = MADR, p = p)
}

## correlated partners of an indicator (02_classify.R)
tarp_partners <- function(P, variable, p = TARP_DEFAULTS) {
  vi <- match(variable, P$ind)
  Cm <- if (identical(p$cor_method, "spearman") && !is.null(P$Cs)) P$Cs else P$C
  cc <- Cm[, vi]; cc[vi] <- NA
  ord <- order(abs(cc), decreasing = TRUE)
  top <- ord[abs(cc[ord]) > p$rho & !is.na(cc[ord])]
  top <- head(top, p$K)
  data.frame(variable = P$ind[top], cor = unname(cc[top]),
             stringsAsFactors = FALSE)
}

## the "one robust SD" unit used to size planted anomalies
tarp_unit <- function(P, country, variable) {
  u <- max(P$base$MADR[country, variable], 0.1 * P$giqr[[variable]], na.rm = TRUE)
  if (!is.finite(u)) 0 else u
}

## A real event cannot produce an impossible value (a negative count, a
## percentage above 100). When an inserted SHOCK would push a value past such
## a bound, it is moved half-way to the bound instead. Inserted ERRORS are
## left alone: an impossible value is exactly what an error can be.
tarp_keep_valid <- function(P, v, old, new) {
  u <- P$unit[[v]]; lo <- -Inf; hi <- Inf
  if (!is.null(P$bounds)) { lo <- P$bounds[v, "lo"]; hi <- P$bounds[v, "hi"] } else {
    if (!(v %in% GROWTH_VARS) && !grepl("lulucf", v)) lo <- 0
    if (!is.na(u) && u %in% PCT_UNITS && !(v %in% GROWTH_VARS)) hi <- 100
    if (v %in% names(DOMAIN)) hi <- min(hi, DOMAIN[[v]])
  }
  if (is.na(old) || old < lo || old > hi) return(new)      # already outside: leave
  if (new < lo) new <- old - 0.5 * (old - lo)
  if (new > hi) new <- old + 0.5 * (hi - old)
  new
}

## ---- plant anomalies into one country's block -------------------------
## mods: list(err_on, err_year, err_kind = "shift"|"x10"|"d10", err_size,
##            shock_on, shock_year, shock_size, shock_n)
tarp_apply_mods <- function(P, country, variable, mods, p = TARP_DEFAULTS) {
  idx <- which(P$df$country == country); yr <- P$df$year[idx]
  Xc <- P$X[idx, , drop = FALSE]
  touched <- character(0); shock_vars <- character(0)
  if (isTRUE(mods$shock_on) && mods$shock_n > 0 && mods$shock_size != 0) {
    t <- match(mods$shock_year, yr)
    cc <- P$C[, variable]; cc[variable] <- NA
    ord <- P$ind[order(abs(cc), decreasing = TRUE, na.last = NA)]
    ord <- ord[!is.na(Xc[t, ord])]
    hit <- c(variable, head(ord, max(mods$shock_n - 1, 0)))
    sgn <- c(1, sign(cc[hit[-1]])); sgn[sgn == 0 | is.na(sgn)] <- 1
    for (j in seq_along(hit)) {
      v <- hit[j]
      if (is.na(Xc[t, v])) next
      Xc[t, v] <- tarp_keep_valid(P, v, Xc[t, v],
                                 Xc[t, v] + sgn[j] * mods$shock_size * tarp_unit(P, country, v))
    }
    touched <- hit; shock_vars <- hit
  }
  if (isTRUE(mods$err_on)) {
    t <- match(mods$err_year, yr)
    if (!is.na(Xc[t, variable])) {
      Xc[t, variable] <- switch(mods$err_kind,
        x10 = Xc[t, variable] * 10,
        d10 = Xc[t, variable] / 10,
        Xc[t, variable] + mods$err_size * tarp_unit(P, country, variable))
      touched <- union(touched, variable)
    }
  }
  list(idx = idx, yr = yr, Xc = Xc, touched = touched, shock_vars = shock_vars)
}
