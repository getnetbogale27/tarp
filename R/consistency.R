## Ported from Manuscripts/paper1_data_quality/R/01_detect.R (lines 84-101, the
## TWIN and SYSTEMATIC checks) and 02_classify.R (lines 103-114, their scores
## and verdicts). Do not change the logic here without re-running the paper-match
## test of the research repository.

#' Panel-wide consistency checks
#'
#' Two checks that look across indicators rather than along one series
#' (Section 3.6 of the paper):
#'
#' * **Twin values** - within one country-year, two or more indicators carry
#'   exactly the same non-integer value (a copy-paste or a shifted column).
#'   Each set of twins is referred for review (score 0.80).
#' * **Column duplication** - in one year, two indicators are identical for at
#'   least `min(40, 75%)` of the countries with both observed (a whole column
#'   filled with another indicator). Classed as a data error (score 0.95); the
#'   cells are not repaired but referred to the source.
#'
#' The flag of a twin or a duplication names its indicators joined by `" = "`,
#' and a duplication's country is `"ALL"`, as in the paper.
#'
#' @param P A panel from [tarp_prepare()] or [tarp_simulate()].
#' @return A data frame with the columns of the verdicts of [tarp_run()].
#' @examples
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' sim$X[3, 1:2] <- 12.3456             # the same value in two indicators
#' tarp_consistency(sim)[, c("country", "year", "variable", "error_type", "verdict")]
#' @export
tarp_consistency <- function(P) {
  ind <- P$ind; M <- P$X; ctry <- P$df$country; yrs <- P$df$year
  out <- list()
  add <- function(country, year, variable, value, type)
    out[[length(out) + 1]] <<- data.frame(country = country, year = year, variable = variable,
                                          value = value, type = type, stringsAsFactors = FALSE)
  ## twins: identical non-integer values within a country-year
  for (i in seq_len(nrow(M))) {
    row <- M[i, ]; keep <- which(!is.na(row) & abs(row) > 0.01)
    if (length(keep) < 2) next
    rv <- row[keep]; dup <- unique(rv[duplicated(rv) | duplicated(rv, fromLast = TRUE)])
    for (val in dup) if (abs(val - round(val)) > 1e-6)
      add(ctry[i], yrs[i], paste(names(rv)[rv == val], collapse = " = "), val, "twin")
  }
  ## column duplication: two indicators identical for (nearly) every country in a year
  n_min <- max(3, min(40, ceiling(0.75 * length(unique(ctry)))))
  for (yr in sort(unique(yrs))) {
    sub <- M[yrs == yr, , drop = FALSE]
    if (length(ind) < 2) break
    for (a in seq_len(length(ind) - 1)) for (b in (a + 1):length(ind)) {
      xa <- sub[, a]; xb <- sub[, b]; ok <- !is.na(xa) & !is.na(xb)
      if (sum(ok) >= n_min && sum(abs(xa[ok] - xb[ok]) < 1e-6) >= n_min)
        add("ALL", yr, paste(ind[a], ind[b], sep = " = "), NA_real_, "systematic")
    }
  }
  if (!length(out)) return(data.frame(country = character(0), year = integer(0),
    variable = character(0), value = numeric(0), zw = numeric(0), zc = numeric(0),
    corroboration = numeric(0), shock = numeric(0), error_type = character(0),
    error_score = numeric(0), verdict = character(0), stringsAsFactors = FALSE))
  d <- do.call(rbind, out)
  data.frame(country = d$country, year = as.integer(d$year), variable = d$variable,
             value = round(d$value, 4), zw = NA_real_, zc = NA_real_, corroboration = NA_real_,
             shock = NA_real_, error_type = d$type,
             error_score = ifelse(d$type == "systematic", 0.95, 0.80),
             verdict = ifelse(d$type == "systematic", "error", "review"),
             stringsAsFactors = FALSE)
}

## TRUE for the flags of the panel-wide checks (not one cell of one series)
.is_consistency <- function(V) V$error_type %in% c("twin", "systematic")

## explanation of a twin or a column duplication, for tarp_explain()
.explain_consistency <- function(P, country, variable, year) {
  vars <- strsplit(variable, " = ", fixed = TRUE)[[1]]
  if (!all(vars %in% P$ind)) stop("Unknown indicators in this flag.", call. = FALSE)
  lab <- function(v) tarp_indicator_label(v, P)
  if (identical(country, "ALL")) {
    r <- which(P$df$year == year)
    xa <- P$X[r, vars[1]]; xb <- P$X[r, vars[2]]; ok <- !is.na(xa) & !is.na(xb)
    same <- sum(abs(xa[ok] - xb[ok]) < 1e-6)
    prev <- vapply(setdiff(sort(unique(P$df$year)), year), function(y) {
      q <- which(P$df$year == y); a <- P$X[q, vars[1]]; b <- P$X[q, vars[2]]; o <- !is.na(a) & !is.na(b)
      sum(abs(a[o] - b[o]) < 1e-6) }, 0)
    sentence <- sprintf(paste("In %s the indicators %s and %s are identical for %d of %d countries,",
                              "whereas in the other years they are identical for at most %d.",
                              "One column has very likely been filled with the other.",
                              "Classed as a data error: no repair is proposed; please check the original source."),
                        year, lab(vars[1]), lab(vars[2]), same, sum(ok), if (length(prev)) max(prev) else 0L)
    series <- data.frame(country = P$df$country[r], a = xa, b = xb, stringsAsFactors = FALSE)
    names(series)[2:3] <- vars
    kind <- "systematic"; verdict <- "error"
  } else {
    r <- which(P$df$country == country)
    series <- data.frame(year = P$df$year[r], P$X[r, vars, drop = FALSE], check.names = FALSE)
    val <- P$X[r[match(year, P$df$year[r])], vars[1]]
    sentence <- sprintf(paste("In %s, %s has exactly the same value (%s) in %d indicators: %s.",
                              "Identical non-integer values in different indicators are rarely a coincidence:",
                              "a value may have been copied into the wrong column.",
                              "Not clear-cut: please check the original source."),
                        year, country, format(signif(val, 6)), length(vars), paste(vapply(vars, lab, ""), collapse = ", "))
    kind <- "twin"; verdict <- "review"
  }
  list(country = country, variable = variable, year = year, label = paste(vapply(vars, lab, ""), collapse = " = "),
       unit = NULL, region = NULL, verdict = verdict, type = kind, score = if (kind == "twin") 0.80 else 0.95,
       sentence = sentence, evidence = list(), series = series, kind = kind, indicators = vars)
}
