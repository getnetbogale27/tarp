## The simulated benchmark panel: a synthetic SDG-like panel with known data
## errors and known real events (inst/benchmark/tarp_benchmark_generator.R).
## The engine runs the published generator itself, so the panel the app uses is
## the panel anyone gets by running that script.

.bm_cache <- new.env(parent = emptyenv())

## readable names of the benchmark's indicators, once the benchmark has been built
.bm_labels <- function() {
  dd <- .bm_cache$bm$dictionary
  if (is.null(dd)) character(0) else stats::setNames(dd$label, dd$indicator)
}

#' Path of the benchmark generator script
#'
#' The published R script that makes the panel of [tarp_benchmark()]. It needs base R only.
#'
#' @return The path of `tarp_benchmark_generator.R`.
#' @examples
#' head(readLines(tarp_benchmark_script()), 3)
#' @export
tarp_benchmark_script <- function() {
  f <- system.file("benchmark", "tarp_benchmark_generator.R", package = utils::packageName())
  if (!nzchar(f)) {                                  # loaded from source (pkgload)
    f <- file.path(getNamespaceInfo(asNamespace(utils::packageName()), "path"),
                   "inst", "benchmark", "tarp_benchmark_generator.R")
  }
  if (!file.exists(f)) stop("The benchmark generator was not found.", call. = FALSE)
  f
}

#' The simulated benchmark panel
#'
#' Runs the benchmark generator (the script given by [tarp_benchmark_script()])
#' with its published seed and returns its tables: 195 synthetic countries, 35 years and 85
#' indicators. It takes a few seconds; the result is kept for the rest of the session.
#'
#' @return A list of data frames: `panel` (as a user would upload it, with the
#'   injected errors), `clean` (before the errors), `dictionary`, `countries`,
#'   `errors`, `events`, `truth`, and `info`.
#' @examples
#' \donttest{
#' bm <- tarp_benchmark()
#' dim(bm$panel)
#' head(bm$errors[, c("country", "year", "indicator", "error_type")])
#' }
#' @export
tarp_benchmark <- function() {
  if (is.null(.bm_cache$bm)) {
    rng <- .rng_state(); on.exit(.rng_restore(rng))     # leave the user's random numbers as they were
    ## the script sees base, stats and utils, not the objects of the user's workspace
    env <- new.env(parent = parent.env(topenv()))
    sys.source(tarp_benchmark_script(), envir = env)
    .bm_cache$bm <- env$tarp_benchmark_generate()
    .bm_cache$write <- env$tarp_benchmark_write
  }
  .bm_cache$bm
}

#' Write the benchmark's CSV files
#'
#' Writes the tables of [tarp_benchmark()] as the generator script does.
#'
#' @param dir The folder to write to; it has no default.
#' @return The MD5 fingerprint of the panel file, invisibly.
#' @examples
#' \donttest{
#' folder <- file.path(tempdir(), "benchmark")
#' dir.create(folder)
#' print(tarp_benchmark_write(folder))
#' list.files(folder)
#' unlink(folder, recursive = TRUE)
#' }
#' @export
tarp_benchmark_write <- function(dir) {
  bm <- tarp_benchmark()
  invisible(utils::capture.output(md5 <- .bm_cache$write(bm, dir)))
  md5
}

#' The benchmark panel as a TARP panel
#'
#' The panel of [tarp_benchmark()] with the bounds, units, names and goals of
#' its data dictionary.
#' @param p Settings, from [tarp_config()].
#' @param bm The benchmark, as from [tarp_benchmark()]; only its `panel`,
#'   `dictionary` and `countries` are used.
#' @param peers What the cross-sectional score compares a country with:
#'   `"neighbours"`, its neighbours on the synthetic map, or `"region"`.
#' @return A panel object, as from [tarp_prepare()].
#' @examples
#' \donttest{
#' # twenty of the countries; the whole panel takes about 15 seconds, and its run a few minutes
#' bm <- tarp_benchmark()
#' bm$countries <- bm$countries[1:20, ]
#' bm$panel <- bm$panel[bm$panel$country %in% bm$countries$country, ]
#' P <- tarp_panel_benchmark(bm = bm)
#' dim(P$X)
#' }
#' @export
tarp_panel_benchmark <- function(p = tarp_config(), bm = tarp_benchmark(),
                                 peers = c("neighbours", "region")) {
  peers <- match.arg(peers)
  dd <- bm$dictionary
  lo0 <- is.finite(dd$lower_bound) & dd$lower_bound == 0
  P <- tarp_from_table(bm$panel, nonneg = dd$indicator[lo0],
                       pct = dd$indicator[lo0 & is.finite(dd$upper_bound) & dd$upper_bound == 100],
                       p = p, max_cells = Inf)
  m <- match(P$ind, dd$indicator)
  P$label <- stats::setNames(dd$label[m], P$ind)
  P$unit <- stats::setNames(dd$unit[m], P$ind)
  P$group <- stats::setNames(sprintf("Goal %d: %s", dd$goal[m], dd$goal_name[m]), P$ind)
  P$source <- "benchmark"
  .set_peers(P, if (peers == "neighbours") .map_neighbours(bm$countries))
}

#' Score a TARP run on the benchmark against the known truth
#'
#' Compares the verdicts of [tarp_run()] on [tarp_panel_benchmark()] with the
#' injected errors and the real events. A flag of twin values or of a
#' duplicated column covers every cell it names; the cells it names that were
#' the source of an injected copy are not counted as false alarms.
#'
#' @param result A `tarp_result` from [tarp_run()] on the benchmark panel.
#' @return A list: `errors` (one row per kind of injected error: how many, and
#'   how many TARP classed as an error, referred for review, or did not catch),
#'   `events` (real-event cells: kept, referred, wrongly classed as errors),
#'   `clean` (cells with neither: false alarms), `cells` (every true cell with
#'   TARP's verdict) and `summary` (headline rates).
#' @examples
#' \donttest{
#' # TARP itself, a few minutes: tarp_benchmark_score(tarp_run(tarp_panel_benchmark()))
#' # here a made-up method that finds the first 500 of the errors and nothing else
#' found <- tarp_benchmark()$errors[1:500, ]
#' result <- list(verdicts = data.frame(country = found$country, year = found$year,
#'                                      variable = found$indicator, verdict = "error",
#'                                      error_type = "spike"))
#' tarp_benchmark_score(result)$summary
#' }
#' @export
tarp_benchmark_score <- function(result) {
  bm <- tarp_benchmark(); tr <- bm$truth; er <- bm$errors
  V <- result$verdicts
  k3 <- function(c, y, v) paste(c, y, v, sep = "\r")
  rank <- c(error = 3, review = 2, keep = 1)
  ## every cell a flag covers, with its verdict
  cons <- .is_consistency(V)
  cov <- data.frame(key = k3(V$country[!cons], V$year[!cons], V$variable[!cons]),
                    verdict = V$verdict[!cons], stringsAsFactors = FALSE)
  src <- character(0)                       # source cells of detected copies
  ctry <- unique(bm$panel$country)
  for (i in which(cons)) {
    vs <- strsplit(V$variable[i], " = ", fixed = TRUE)[[1]]
    cs <- if (V$country[i] == "ALL") ctry else V$country[i]
    g <- expand.grid(c = cs, v = vs, stringsAsFactors = FALSE)
    cov <- rbind(cov, data.frame(key = k3(g$c, V$year[i], g$v), verdict = V$verdict[i], stringsAsFactors = FALSE))
  }
  cov <- cov[order(-rank[cov$verdict]), ]; cov <- cov[!duplicated(cov$key), ]
  cp <- er[nzchar(er$copied_from), ]
  src <- k3(cp$country, cp$year, cp$copied_from)
  if (any(er$error_type == "duplicated column")) {
    dc <- unique(er[er$error_type == "duplicated column", c("year", "copied_from")])
    for (r in seq_len(nrow(dc))) src <- c(src, k3(ctry, dc$year[r], dc$copied_from[r]))
  }
  tk <- k3(tr$country, tr$year, tr$indicator)
  tr$tarp <- cov$verdict[match(tk, cov$key)]
  tr$tarp[is.na(tr$tarp)] <- "not flagged"
  tr$tarp[tr$tarp == "keep"] <- "kept as real"

  ## injected errors, by kind
  e <- tr[tr$truth == "data error", ]
  m <- match(e$id, er$error_id)
  e$kind <- ifelse(nzchar(er$hard_case[m]), sprintf("%s (%s)", er$error_type[m], er$hard_case[m]), er$error_type[m])
  e$in_scope <- er$in_tarp_scope[m]
  kinds <- unique(e$kind[order(!e$in_scope, e$kind)])
  errs <- do.call(rbind, lapply(kinds, function(kd) {
    x <- e[e$kind == kd, ]
    data.frame(kind = kd, in_tarp_scope = x$in_scope[1], cells = nrow(x),
               error = sum(x$tarp == "error"), review = sum(x$tarp == "review"),
               missed = sum(x$tarp %in% c("kept as real", "not flagged")), stringsAsFactors = FALSE)
  }))
  errs$caught_pct <- round(100 * (errs$error + errs$review) / errs$cells, 1)

  ev <- tr[tr$truth == "real event", ]
  events <- data.frame(cells = nrow(ev), not_flagged = sum(ev$tarp == "not flagged"),
                       kept_as_real = sum(ev$tarp == "kept as real"), review = sum(ev$tarp == "review"),
                       error = sum(ev$tarp == "error"))

  n_obs <- sum(!is.na(as.matrix(bm$panel[, bm$dictionary$indicator])))
  cl <- cov[!cov$key %in% c(tk, src), ]
  clean <- data.frame(cells = n_obs - nrow(tr), error = sum(cl$verdict == "error"),
                      review = sum(cl$verdict == "review"), kept_as_real = sum(cl$verdict == "keep"))

  ins <- e[e$in_scope, ]
  ## cells classed as errors, leaving out the sources of copies unless they are errors themselves
  ek <- tk[tr$truth == "data error"]
  flagged_err <- sum(cov$verdict == "error" & (!cov$key %in% src | cov$key %in% ek))
  summary <- c(
    errors_caught_pct = round(100 * mean(ins$tarp %in% c("error", "review")), 1),
    errors_classed_error_pct = round(100 * mean(ins$tarp == "error"), 1),
    events_not_called_error_pct = round(100 * mean(ev$tarp != "error"), 1),
    error_verdicts_correct_pct = round(100 * sum(e$tarp == "error") / max(1, flagged_err), 1),
    clean_false_alarm_error_pct = round(100 * clean$error / clean$cells, 2),
    clean_false_alarm_review_pct = round(100 * clean$review / clean$cells, 2))
  list(errors = errs, events = events, clean = clean, cells = tr, summary = summary)
}
