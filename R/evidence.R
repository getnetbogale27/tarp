## Ported verbatim from Manuscripts/paper1_data_quality/shiny_app/tar_core.R
## (lines 27-87). Do not change the logic here without re-running the
## paper-match test of the research repository.

## ---- verbatim helpers (00_setup.R) -----------------------------------
rz <- function(x) {
  m <- median(x, na.rm = TRUE)
  s <- mad(x, na.rm = TRUE)
  out <- rep(NA_real_, length(x))
  ok <- !is.na(x)
  if (is.na(s) || s == 0) { out[ok] <- 0; return(out) }
  out[ok] <- (x[ok] - m) / s
  out
}

## returns the residual; attribute "trend" carries the fitted trend
robust_detrend <- function(year, value, f = 0.6) {
  res <- rep(NA_real_, length(value)); tr <- rep(NA_real_, length(value))
  ok  <- !is.na(value)
  n   <- sum(ok)
  if (n < 3) return(structure(res, trend = tr))
  if (n < 7) {
    tr[ok] <- median(value[ok]); res[ok] <- value[ok] - tr[ok]
    return(structure(res, trend = tr))
  }
  lo <- lowess(year[ok], value[ok], f = f)
  tr[ok] <- approx(lo$x, lo$y, xout = year[ok], rule = 2)$y
  res[ok] <- value[ok] - tr[ok]
  structure(res, trend = tr)
}

level_shift <- function(year, value, min_seg = 4, thr = 4.0) {
  n <- length(value); out <- rep(FALSE, n)
  if (sum(!is.na(value)) < 2 * min_seg) return(out)
  best_k <- NA_integer_; best_mag <- 0
  for (k in min_seg:(n - min_seg)) {
    a <- value[1:k]; b <- value[(k + 1):n]
    a <- a[!is.na(a)]; b <- b[!is.na(b)]
    if (length(a) < min_seg || length(b) < min_seg) next
    pooled <- mad(c(a - median(a), b - median(b)), center = 0, na.rm = TRUE)
    if (is.na(pooled) || pooled == 0) next
    mag <- abs(median(b) - median(a)) / pooled
    if (mag > best_mag) { best_mag <- mag; best_k <- k }
  }
  if (!is.na(best_k) && best_mag > thr) out[best_k + 1] <- TRUE
  out
}

## ---- one series: de-trend + within-series evidence -------------------
series_evidence <- function(yr, x, giqr, p = TARP_DEFAULTS) {
  r  <- robust_detrend(yr, x, f = p$span)
  tr <- attr(r, "trend"); r <- as.numeric(r)
  z  <- rz(r); z <- pmax(pmin(z, p$zcap), -p$zcap)
  mat <- is.finite(r) & giqr > 0 & abs(r) > p$mat_frac * giqr
  m <- length(x); reverts <- rep(FALSE, m)
  if (m >= 3) for (k in 2:(m - 1)) {
    if (!is.na(z[k]) && abs(z[k]) > p$h_within && mat[k] &&
        !is.na(r[k - 1]) && !is.na(r[k + 1]) &&
        abs(r[k - 1]) < p$spike_revert * abs(r[k]) &&
        abs(r[k + 1]) < p$spike_revert * abs(r[k])) reverts[k] <- TRUE
  }
  list(trend = tr, resid = r, zw = z, material = mat, reverts = reverts,
       levelshift = level_shift(yr, x, thr = p$ls_thr),
       growthz = pmax(pmin(rz(c(NA, diff(x))), p$zcap), -p$zcap))
}
