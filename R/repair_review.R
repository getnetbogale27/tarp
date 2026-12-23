## ---- repair values referred for checking, as if they were data errors ----
## A value TARP refers for checking at the source has mixed evidence: it may be
## an error or a real event. When the source cannot be reached, the user may
## still choose to treat it as an error. This repairs such values with the
## repair rule of data errors (tarp_repair_panel): an isolated spike is
## interpolated between its neighbouring years, any other cell is imputed by
## tarp_repair. Nothing here changes a verdict or the repairs of data errors.
##
## Each cell gets the same value whether it is repaired alone or with others:
## no flagged cell (data error or value referred for checking) serves as a
## neighbour or a donor, and each cell is imputed on its own, with the seed of
## tarp_repair.

#' Repair values referred for checking, as if they were data errors
#'
#' For values that TARP referred for checking at the source and that could not
#' be checked. Each value is repaired with the rule used for data errors: an
#' isolated spike is interpolated between the years before and after, any other
#' value is imputed from its own series and its most correlated indicators.
#' No flagged value is used to repair another one, so a value gets the same
#' repair whether it is repaired alone or together with others.
#'
#' @param P The panel.
#' @param result A `tarp_result` from [tarp_run()].
#' @param cells Optional data frame with `country`, `year` and `variable`: the
#'   values to repair. `NULL` (the default) repairs every value referred for
#'   checking. Values that were not referred for checking are ignored, as are
#'   twin values and column duplications, which have no single-cell repair.
#' @param p The settings, as from [tarp_config()].
#' @param progress Optional function called with the share done (0-1).
#' @return A data frame with one row per repaired value: `country`, `year`,
#'   `variable`, `original`, `repaired`, `method` ("interpolation" or
#'   "imputation"), `imputed`, `sd` and `error_score`.
#' @examples
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' result <- tarp_run(sim)
#' to_check <- result$verdicts[result$verdicts$verdict == "review", ]
#' tarp_repair_review(sim, result, to_check[1:3, ])
#' @export
tarp_repair_review <- function(P, result, cells = NULL, p = tarp_config(), progress = NULL) {
  V <- result$verdicts
  key <- function(d) paste(d$country, d$year, d$variable, sep = "\r")
  E <- V[V$verdict == "review" & !.is_consistency(V), , drop = FALSE]
  if (!is.null(cells)) E <- E[key(E) %in% key(cells), , drop = FALSE]
  if (!nrow(E)) return(data.frame(country = character(0), year = integer(0),
    variable = character(0), original = numeric(0), repaired = numeric(0), method = character(0),
    imputed = numeric(0), sd = numeric(0), error_score = numeric(0), stringsAsFactors = FALSE))
  rowkey <- paste(P$df$country, P$df$year)
  ## no flagged cell may serve as a neighbour or a donor
  Fl <- V[V$verdict %in% c("error", "review") & !.is_consistency(V), , drop = FALSE]
  Pd <- P
  Pd$X[cbind(match(paste(Fl$country, Fl$year), rowkey), match(Fl$variable, P$ind))] <- NA
  ci <- match(E$variable, P$ind)
  xp <- Pd$X[cbind(match(paste(E$country, E$year - 1), rowkey), ci)]
  xn <- Pd$X[cbind(match(paste(E$country, E$year + 1), rowkey), ci)]
  E$interp <- round((xp + xn) / 2, 4)
  grp <- split(seq_len(nrow(E)), paste(E$country, E$variable, sep = "\r"))
  out <- vector("list", length(grp))
  for (g in seq_along(grp)) {
    e <- E[grp[[g]], , drop = FALSE]
    A <- tarp_analyse(P, e$country[1], e$variable[1], list(), p, light = TRUE)
    ## imputed one cell at a time, so that the value does not depend on which
    ## other cells are repaired with it; interpolated cells need no imputation
    r <- do.call(rbind, lapply(e$year, function(y)
      if (is.na(e$interp[e$year == y][1])) tarp_repair(Pd, A, y) else
        data.frame(year = y, imputed = NA_real_, sd = NA_real_, lo = NA_real_, hi = NA_real_)))
    lo <- -Inf; hi <- Inf
    if (!is.null(P$bounds)) { lo <- P$bounds[e$variable[1], "lo"]; hi <- P$bounds[e$variable[1], "hi"] }
    imp <- pmin(pmax(r$imputed[match(e$year, r$year)], lo), hi)
    out[[g]] <- data.frame(country = e$country, year = e$year, variable = e$variable,
      original = A$tab$original[match(e$year, A$tab$year)],
      repaired = ifelse(is.na(e$interp), imp, e$interp),
      method = ifelse(is.na(e$interp), "imputation", "interpolation"),
      imputed = imp, sd = r$sd[match(e$year, r$year)],
      error_score = e$error_score, stringsAsFactors = FALSE)
    if (!is.null(progress)) progress(g / length(grp))
  }
  do.call(rbind, out)
}
