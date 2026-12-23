## Ported verbatim from Manuscripts/paper1_data_quality/shiny_app/tar_core.R
## (lines 487-560). Do not change the logic here without re-running the
## paper-match test of the research repository.

## =====================================================================
## A panel supplied by the user
## =====================================================================
## d: a data frame with a column "country", a column "year", optionally a
## column "region", and one numeric column per indicator. The SDG-specific
## rules for impossible values do not apply to it; the caller names the
## columns that cannot be negative and those that are percentages (0 to 100).
tarp_from_table <- function(d, nonneg = character(0), pct = character(0),
                           p = TARP_DEFAULTS, max_cells = 300000) {
  stopf <- function(...) stop(sprintf(...), call. = FALSE)
  names(d) <- trimws(names(d)); low <- tolower(names(d))
  for (k in c("country", "year")) {
    if (sum(low == k) != 1) stopf("The file needs exactly one column named '%s'.", k)
    names(d)[low == k] <- k
  }
  if (any(low == "region")) names(d)[low == "region"] <- "region"
  has_region <- "region" %in% names(d)
  d$country <- trimws(as.character(d$country))
  d$year <- suppressWarnings(as.integer(as.character(d$year)))
  if (anyNA(d$year) || any(!nzchar(d$country)) || anyNA(d$country))
    stopf("Every row needs a country and a whole-number year.")
  if (anyDuplicated(d[, c("country", "year")]))
    stopf("Each country-year may appear once only; the file repeats some.")
  d$region <- if (has_region) trimws(as.character(d$region)) else "All countries"
  d$region[is.na(d$region) | !nzchar(d$region)] <- "Not stated"
  d <- d[order(d$country, d$year), ]; rownames(d) <- NULL
  notes <- character(0)
  cand <- setdiff(names(d), c("country", "region", "year"))
  blank <- function(raw) is.na(raw) | trimws(as.character(raw)) %in% c("", "NA", "NaN", ".", "-")
  num <- lapply(d[cand], function(z) suppressWarnings(as.numeric(as.character(z))))
  bad <- cand[vapply(cand, function(v) {
    filled <- !blank(d[[v]]); sum(is.na(num[[v]]) & filled) > 0.5 * max(sum(filled), 1)
  }, logical(1))]
  if (length(bad)) notes <- c(notes, sprintf("Left out (not numeric): %s.", paste(bad, collapse = ", ")))
  ind <- setdiff(cand, bad)
  thin <- ind[vapply(ind, function(v) sum(is.finite(num[[v]])) < 10 ||
                       !is.finite(IQR(num[[v]], na.rm = TRUE)), logical(1))]
  if (length(thin)) notes <- c(notes, sprintf("Left out (fewer than 10 values): %s.",
                                               paste(thin, collapse = ", ")))
  ind <- setdiff(ind, thin)
  if (!length(ind)) stopf("No usable numeric indicator column was found.")
  if (length(unique(d$year)) < 8) stopf("TARP needs at least 8 different years; the file has %d.",
                                        length(unique(d$year)))
  X <- do.call(cbind, num[ind]); X[!is.finite(X)] <- NA
  dimnames(X) <- list(NULL, ind)
  if (length(X) > max_cells) stopf("The file has %s cells; the app accepts up to %s.",
                                   format(length(X), big.mark = ","), format(max_cells, big.mark = ","))
  ## predictors of the repair need complete columns: interpolate within the
  ## country, then fall back on the column median (used only as predictors)
  Xfill <- X
  for (v in ind) {
    med <- median(X[, v], na.rm = TRUE)
    for (cc in unique(d$country)) {
      i <- which(d$country == cc); y <- X[i, v]; ok <- !is.na(y)
      if (all(ok)) next
      Xfill[i, v] <- if (sum(ok) >= 2) approx(d$year[i][ok], y[ok], d$year[i], rule = 2)$y else
        if (sum(ok) == 1) y[ok] else med
    }
  }
  bounds <- cbind(lo = ifelse(ind %in% c(nonneg, pct), 0, -Inf),
                  hi = ifelse(ind %in% pct, 100, Inf))
  rownames(bounds) <- ind
  cor_of <- function(m) { C <- suppressWarnings(cor(X, use = "pairwise.complete.obs", method = m))
                          dimnames(C) <- list(ind, ind); C }
  P <- list(df = d[, c("country", "region", "year")], X = X, Xclean = Xfill, ind = ind,
            countries = unique(d$country), years = sort(unique(d$year)),
            giqr = apply(X, 2, IQR, na.rm = TRUE), C = cor_of("pearson"), Cs = cor_of("spearman"),
            unit = setNames(ifelse(ind %in% pct, "%", ""), ind),
            label = setNames(tarp_indicator_label(ind), ind),     # readable names, for display
            group = setNames(rep("Indicators", length(ind)), ind),
            bounds = bounds, has_region = has_region, notes = notes, source = "own")
  P$base <- tarp_baseline(P, p)
  P
}
