## =====================================================================
## The user-facing API of tarp (new code; the engine itself is ported
## verbatim in constants.R, evidence.R, panel.R, analyse.R, repair.R,
## simulate.R and from_table.R).
## =====================================================================

# ---- settings ---------------------------------------------------------

#' TARP settings
#'
#' The tuning constants of TARP as published (Begashaw, Zewotir and Harrar).
#' Most users need not change them; a run with other values is no longer the
#' published method, and a report should say so.
#'
#' @details
#' Scores are robust z-scores: the distance from the median, divided by the median
#' absolute deviation.
#'
#' * `h_within` (3.5), `h_cross` (3.5): a score beyond this against the series' own trend, or
#'   against the peers, makes a value a candidate.
#' * `span` (0.6): the smoothing span of the trend, as `f` in [stats::lowess()].
#' * `mat_frac` (0.25): the distance from the trend must also exceed this share of the
#'   interquartile range of the indicator over all countries and years.
#' * `spike_revert` (0.40): a value is a spike when the years before and after lie closer to
#'   the trend than this share of its own distance.
#' * `ls_thr` (4): the size, in robust standard deviations, from which a lasting move is
#'   a level shift.
#' * `zcap` (1000): scores are cut at this size.
#' * `K` (6), `rho` (0.3): at most `K` related indicators are looked at, those with an
#'   absolute correlation above `rho`.
#' * `shock_k` (5): from this number of indicators that move in the same country and year,
#'   the year counts as an event, which speaks against an error.
#' * `err_cut` (0.70), `review_cut` (0.35): a score from `err_cut` is a data error, one from
#'   `review_cut` is to be checked at the source, a lower one is kept as real.
#' * `cor_method` (`"pearson"`): or `"spearman"`, for relations that are not linear.
#'
#' @param ... Individual constants to override, e.g. `err_cut = 0.75`.
#' @return A named list of tuning constants.
#' @examples
#' tarp_config()$err_cut
#'
#' # fewer, clearer data errors
#' strict <- tarp_config(err_cut = 0.85)
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' tarp(cbind(sim$df, sim$X), p = strict)
#' @export
tarp_config <- function(...) {
  p <- TARP_DEFAULTS
  extra <- list(...)
  unknown <- setdiff(names(extra), names(p))
  if (length(unknown)) stop("Unknown setting(s): ", paste(unknown, collapse = ", "), call. = FALSE)
  p[names(extra)] <- extra
  p
}

# ---- data check ---------------------------------------------------------

.find_col <- function(nms, options) {
  low <- tolower(trimws(nms))
  hit <- which(low %in% options)
  if (length(hit) == 1) nms[hit] else NA_character_
}

.is_blank <- function(raw) {
  is.na(raw) | trimws(as.character(raw)) %in% c("", "NA", "NaN", ".", "-", "..")
}

## The largest panel the app accepts: a little above the simulated benchmark
## (580,125 cells), which takes about three minutes.
TARP_MAX_CELLS <- 600000

#' Check a raw table before running TARP
#'
#' Looks for the problems the Check screen reports: missing key columns,
#' invalid years, duplicate country-years, text in numeric columns, columns
#' that are not numeric at all, too few years and short series.
#'
#' @param d A data frame as read from the user's file (any column types).
#' @param country,year,region Column names to use. `NULL` means detect
#'   automatically (case-insensitive `country`, `year`, `region`).
#' @param min_years Series with fewer observed values than this are reported.
#' @param max_cells The largest panel accepted (rows x indicators). Use `Inf` for
#'   no limit when running in R.
#' @return An object of class `tarp_check`: `ok` (no blocking issue),
#'   `issues` (one row per issue: `severity` = `"error"`, `"warning"` or
#'   `"ok"`), `text_cells`, `duplicates`, `short_series`, `mapping`, `indicators`
#'   and `size`.
#' @examples
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' mydata <- cbind(sim$df, sim$X)
#' tarp_validate(mydata)
#'
#' # a cell with text and a row given twice
#' mydata$literacy_rate <- as.character(mydata$literacy_rate)
#' mydata$literacy_rate[4] <- "n/a!"
#' check <- tarp_validate(rbind(mydata, mydata[1, ]))
#' check
#' check$text_cells
#' @export
tarp_validate <- function(d, country = NULL, year = NULL, region = NULL, min_years = 8,
                          max_cells = TARP_MAX_CELLS) {
  d <- as.data.frame(d, stringsAsFactors = FALSE, check.names = FALSE)
  nm <- names(d)
  map <- list(
    country = if (is.null(country)) .find_col(nm, c("country", "country_name", "nation")) else country,
    year    = if (is.null(year)) .find_col(nm, c("year", "yr", "time")) else year,
    region  = if (is.null(region)) .find_col(nm, c("region", "subregion", "sub_region")) else region)
  if (identical(map$region, "")) map$region <- NA_character_
  issues <- data.frame(severity = character(0), code = character(0), message = character(0),
                       n = integer(0), stringsAsFactors = FALSE)
  add <- function(sev, code, msg, n = NA_integer_)
    issues[nrow(issues) + 1, ] <<- list(sev, code, msg, as.integer(n))
  empty <- data.frame()
  out <- list(ok = FALSE, issues = issues, text_cells = empty, duplicates = empty,
              short_series = empty, mapping = map, indicators = character(0),
              excluded = character(0), size = c(rows = nrow(d), cols = ncol(d)))

  for (k in c("country", "year")) if (is.na(map[[k]]) || !map[[k]] %in% nm)
    add("error", paste0("no_", k), sprintf("No '%s' column was found. Choose it from the list.", k))
  if (nrow(issues)) { out$issues <- issues; return(structure(out, class = "tarp_check")) }

  yr_raw <- d[[map$year]]
  yr <- suppressWarnings(as.numeric(as.character(yr_raw)))
  bad_year <- which(is.na(yr) | yr != round(yr))
  if (length(bad_year))
    add("error", "bad_year", sprintf("%d row(s) have a missing or invalid year.", length(bad_year)),
        length(bad_year))
  ctry <- trimws(as.character(d[[map$country]]))
  bad_ctry <- which(is.na(ctry) | !nzchar(ctry))
  if (length(bad_ctry))
    add("error", "no_country_value", sprintf("%d row(s) have no country.", length(bad_ctry)),
        length(bad_ctry))

  key <- paste(ctry, yr)
  dup <- which(duplicated(key) | duplicated(key, fromLast = TRUE))
  if (length(dup)) {
    out$duplicates <- data.frame(row = dup, country = ctry[dup], year = yr[dup])
    add("warning", "duplicates",
        sprintf("%d duplicate country-year rows. The first of each will be kept.",
                sum(duplicated(key))), sum(duplicated(key)))
  }

  keys <- unlist(map[c("country", "year", "region")])
  cand <- setdiff(nm, keys[!is.na(keys)])
  num <- lapply(d[cand], function(z) suppressWarnings(as.numeric(as.character(z))))
  filled <- lapply(d[cand], function(z) !.is_blank(z))
  textish <- cand[vapply(cand, function(v)
    sum(is.na(num[[v]]) & filled[[v]]) > 0.5 * max(sum(filled[[v]]), 1), logical(1))]
  if (length(textish))
    add("warning", "non_numeric_column",
        sprintf("%d column(s) are not numeric and will be left out: %s.", length(textish),
                paste(tarp_indicator_label(head(textish, 5)), collapse = ", ")), length(textish))
  ind <- setdiff(cand, textish)
  tc <- do.call(rbind, lapply(ind, function(v) {
    i <- which(is.na(num[[v]]) & filled[[v]])
    if (length(i)) data.frame(row = i, country = ctry[i], year = yr[i], column = v,
                              value = as.character(d[[v]][i]), stringsAsFactors = FALSE)
  }))
  if (!is.null(tc) && nrow(tc)) {
    out$text_cells <- tc
    add("error", "text_in_numeric",
        sprintf("%d cell(s) contain text in numeric columns. Set them as missing or type a value.",
                nrow(tc)), nrow(tc))
  }
  thin <- ind[vapply(ind, function(v) sum(is.finite(num[[v]])) < 10, logical(1))]
  if (length(thin))
    add("warning", "thin_column",
        sprintf("%d indicator(s) have fewer than 10 values and will be left out: %s.",
                length(thin), paste(tarp_indicator_label(head(thin, 5)), collapse = ", ")), length(thin))
  ind <- setdiff(ind, thin)
  out$excluded <- c(textish, thin)
  out$indicators <- ind
  if (!length(ind)) add("error", "no_indicators", "No usable numeric indicator column was found.")

  n_cells <- sum(!duplicated(key)) * length(ind)
  if (n_cells > max_cells) {
    big <- function(x) format(x, big.mark = ",", scientific = FALSE)
    add("error", "too_large",
        sprintf("The file has %s cells (rows x indicators); the limit is %s. Upload it with fewer indicators, countries or years.",
                big(n_cells), big(max_cells)), n_cells)
  }

  n_years <- length(unique(yr[!is.na(yr)]))
  if (n_years < 8)
    add("error", "too_few_years", sprintf("TARP needs at least 8 different years; the file has %d.",
                                          n_years), n_years)
  if (length(ind)) {
    cnt <- do.call(rbind, lapply(ind, function(v) {
      a <- tapply(is.finite(num[[v]]), ctry, sum)
      data.frame(country = names(a), indicator = v, n_values = as.integer(a),
                 stringsAsFactors = FALSE)
    }))
    short <- cnt[cnt$n_values > 0 & cnt$n_values < min_years, ]
    if (nrow(short)) {
      out$short_series <- short
      add("warning", "short_series",
          sprintf("%d series have fewer than %d values; TARP checks them with less evidence.",
                  nrow(short), min_years), nrow(short))
    }
    cells <- length(ind) * nrow(d)
    miss <- 1 - sum(vapply(ind, function(v) sum(is.finite(num[[v]])), numeric(1))) / cells
    add("ok", "missing_share", sprintf("%.1f%% of indicator values are missing (allowed).",
                                       100 * miss))
  }
  if (!any(issues$severity == "error"))
    add("ok", "size", sprintf("%d countries x %d years x %d indicators.",
                              length(unique(ctry)), n_years, length(ind)))
  ord <- order(match(issues$severity, c("error", "warning", "ok")))
  out$issues <- issues[ord, , drop = FALSE]; rownames(out$issues) <- NULL
  out$ok <- !any(issues$severity == "error")
  structure(out, class = "tarp_check")
}

#' @export
print.tarp_check <- function(x, ...) {
  sym <- c(error = "x", warning = "!", ok = "v")
  cat(if (x$ok) "Data check passed.\n" else "Data check found blocking issues.\n")
  for (i in seq_len(nrow(x$issues)))
    cat(sprintf(" [%s] %s\n", sym[[x$issues$severity[i]]], x$issues$message[i]))
  invisible(x)
}

#' Turn a checked table into a TARP panel
#'
#' Applies the fixes chosen on the Check screen and builds the panel.
#'
#' @param d The raw data frame given to [tarp_validate()].
#' @param check The result of [tarp_validate()] on `d`.
#' @param text_fixes Optional data frame with columns `row`, `column`, `value`:
#'   values typed by the user for text cells. Text cells without a typed value
#'   are set as missing.
#' @param nonneg,pct Indicators that cannot be negative / are percentages.
#' @param p Settings, from [tarp_config()].
#' @param peers What the cross-sectional score compares a country with:
#'   `"neighbours"` (its geographic neighbours, as in the paper; an error when
#'   [tarp_neighbours()] does not know them), `"region"` (the countries of its
#'   region, or all countries when there is no region column), or `"auto"`:
#'   neighbours when they are known, else the region.
#' @return A panel object, as used by [tarp_run()] and [tarp_explain()].
#' @examples
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' mydata <- cbind(sim$df, sim$X)
#' check <- tarp_validate(mydata)
#' P <- tarp_prepare(mydata, check, nonneg = "co2_per_capita", pct = "literacy_rate")
#' P$bounds[c("co2_per_capita", "literacy_rate", "life_expectancy"), ]
#' @export
tarp_prepare <- function(d, check, text_fixes = NULL, nonneg = character(0),
                        pct = character(0), p = tarp_config(),
                        peers = c("auto", "neighbours", "region")) {
  peers <- match.arg(peers)
  stopifnot(inherits(check, "tarp_check"))
  d <- as.data.frame(d, stringsAsFactors = FALSE, check.names = FALSE)
  m <- check$mapping
  if (nrow(check$text_cells)) {
    for (i in seq_len(nrow(check$text_cells))) {
      r <- check$text_cells$row[i]; v <- check$text_cells$column[i]
      typed <- NULL
      if (!is.null(text_fixes) && nrow(text_fixes)) {
        j <- which(text_fixes$row == r & text_fixes$column == v)
        if (length(j)) typed <- suppressWarnings(as.numeric(text_fixes$value[j[1]]))
      }
      d[[v]] <- as.character(d[[v]])
      d[[v]][r] <- if (length(typed) && is.finite(typed)) as.character(typed) else NA
    }
  }
  if (any(vapply(check$issues$severity, identical, logical(1), "error") &
          check$issues$code != "text_in_numeric"))
    stop("The data still has blocking issues; see tarp_validate().", call. = FALSE)
  keep <- c(m$country, m$year, if (!is.na(m$region)) m$region, check$indicators)
  t <- d[, keep, drop = FALSE]
  names(t)[1:2] <- c("country", "year")
  if (!is.na(m$region)) names(t)[3] <- "region"
  key <- paste(trimws(as.character(t$country)), t$year)
  t <- t[!duplicated(key), , drop = FALSE]
  P <- tarp_from_table(t, nonneg = nonneg, pct = pct, p = p, max_cells = Inf)   # size: see tarp_validate()
  nb <- if (peers == "region") NULL else tarp_neighbours(P$countries)
  if (peers == "neighbours" && is.null(nb))
    stop("The geographic neighbours are known only when every country is one of the 54 African countries of the paper. Use the regions instead.",
         call. = FALSE)
  .set_peers(P, nb)
}

# ---- running TARP ----------------------------------------------------------

#' Run TARP on a whole panel
#'
#' Classifies every candidate cell, runs the panel-wide consistency checks
#' ([tarp_consistency()]: twin values and column duplication) and proposes a
#' repair for every cell classed as a data error.
#'
#' @param P A panel from [tarp_prepare()] or [tarp_simulate()].
#' @param p Settings, from [tarp_config()].
#' @param repair Also propose repairs for data errors.
#' @param consistency Also run the panel-wide consistency checks.
#' @param progress Optional function called with a number between 0 and 1.
#' @return An object of class `tarp_result`: `verdicts` (one row per flagged
#'   cell), `repairs`, `counts`, `settings`, `peers` (what each country was
#'   compared with: `"neighbours"`, `"region"` or `"all"`), `version` and `time`.
#' @examples
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' result <- tarp_run(sim)
#' result
#' head(result$repairs)
#' @export
tarp_run <- function(P, p = tarp_config(), repair = TRUE, consistency = TRUE, progress = NULL) {
  t0 <- Sys.time()
  prog <- function(a, b) if (is.null(progress)) NULL else function(f) progress(a + (b - a) * f)
  if (!identical(P$base$p, p)) P$base <- tarp_baseline(P, p)
  V <- tarp_classify_panel(P, p, progress = prog(0, if (repair) 0.85 else 1))
  if (is.null(V)) V <- data.frame(country = character(0), year = integer(0),
                                  variable = character(0), verdict = character(0))
  if (consistency) {
    Q <- tarp_consistency(P)
    if (nrow(Q)) V <- rbind(V[, names(Q)], Q)
  }
  R <- if (repair) tarp_repair_panel(P, V, p, progress = prog(0.85, 1)) else NULL
  if (!is.null(progress)) progress(1)
  counts <- c(cells = length(P$X),
              error = sum(V$verdict == "error"),
              review = sum(V$verdict == "review"),
              keep = sum(V$verdict == "keep"))
  structure(list(verdicts = V, repairs = R, counts = counts, settings = p, peers = .peer_rule(P),
                 version = as.character(utils::packageVersion(utils::packageName())),
                 time = as.numeric(difftime(Sys.time(), t0, units = "secs"))),
            class = "tarp_result")
}

#' @export
print.tarp_result <- function(x, ...) {
  cat(sprintf("TARP result: %s cells checked | %d data errors | %d to review | %d kept as real\n",
              format(x$counts[["cells"]], big.mark = ","), x$counts[["error"]],
              x$counts[["review"]], x$counts[["keep"]]))
  invisible(x)
}

# ---- explanation of one cell -------------------------------------------

.type_sentence <- function(type, year, country, peers = "countries in the same region") {
  base <- sub("_comoves$", "", type)
  s <- switch(base,
    impossible    = "The value is outside what is possible for this indicator (for example negative, above 100%, or above the plausible maximum).",
    spike         = "The value jumps away from the series' own trend and comes straight back the next year - the pattern of a typing or unit error.",
    level_shift   = sprintf("The series moves to a new level in %s and stays there.", year),
    extreme_real  = sprintf("The value is unusual compared with %s, but it follows the country's own trend.", peers),
    anomaly       = sprintf("The value is unusual both against the series' own trend and against %s.", peers),
    within_series = "The value departs from the series' own trend.",
    "The evidence is weak: one of the checks moved, but not strongly.")
  if (grepl("_comoves$", type))
    s <- paste(s, sprintf("Many other indicators of %s also moved in %s, which points to a real event.",
                          country, year))
  s
}

.verdict_sentence <- c(
  error  = "Classed as a data error: a repair is proposed.",
  review = "Not clear-cut: please check the original source.",
  keep   = "Kept as a real value: no change is needed.",
  clean  = "Not flagged.")

#' Why was a cell flagged?
#'
#' The reason in plain language, with the evidence and the whole series.
#'
#' @details
#' For a twin or a column duplication of [tarp_consistency()] (`variable`
#' names the indicators joined by `" = "`), `kind` is `"twin"` or
#' `"systematic"`, `series` holds the indicators side by side and `evidence`
#' is empty.
#'
#' @param P An object from [tarp()], or the panel the result was computed on.
#' @param country,variable,year The cell.
#' @param p Settings; those of the run, or [tarp_config()] for a panel.
#' @return A list with `sentence` (plain language), `verdict`, `type`, `score`,
#'   `peers` (as in [tarp_run()]), `evidence` (own-trend z, z against the peers, related indicators that moved,
#'   indicators of the country that moved that year) and `series` (the
#'   year-by-year values, trend and verdicts of the whole series).
#' @examples
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' x <- tarp(cbind(sim$df, sim$X))
#' f <- x$flags[1, ]
#' why <- tarp_explain(x, f$country, f$variable, f$year)
#' why$sentence
#' unlist(why$evidence)
#' @export
tarp_explain <- function(P, country, variable, year, p = .settings_of(P)) {
  force(p); P <- .panel_of(P)
  if (grepl(" = ", variable, fixed = TRUE)) return(.explain_consistency(P, country, variable, year))
  A <- tarp_analyse(P, country, variable, list(), p, light = TRUE)
  t <- A$tab; i <- match(year, t$year)
  if (is.na(i)) stop("No such year in this series.", call. = FALSE)
  row <- t[i, ]
  n_part <- nrow(A$partners)
  moved <- if (n_part) round(row$corroboration * n_part) else 0L
  ev <- list(own_trend_z = row$zw, peers_z = row$zc,
             related_moved = moved, related_total = n_part,
             country_year_moved = row$shock, indicators_total = length(P$ind))
  if (!isTRUE(row$candidate)) {
    sentence <- .verdict_sentence[["clean"]]
  } else {
    sentence <- paste(.type_sentence(row$type, row$year, country, .peer_words(.peer_rule(P))),
                      if (n_part) sprintf("%d of %d related indicators moved the same way.",
                                          moved, n_part),
                      .verdict_sentence[[row$verdict]])
  }
  list(country = country, variable = variable, year = year, label = A$label,
       unit = A$unit, region = A$region, peers = .peer_rule(P), verdict = row$verdict, type = row$type,
       score = row$score, sentence = sentence, evidence = ev,
       series = t[, c("year", "value", "trend", "verdict", "score", "type")])
}

#' What would TARP say if a value were another one?
#'
#' Puts other values in the place of one value and classifies each. The panel does not
#' change: the other values keep their evidence, and only the series with the
#' other value is scored again.
#'
#' @param P An object from [tarp()], or a panel.
#' @param country,variable,year The cell.
#' @param values The numbers to try.
#' @param p Settings; those of the run, or [tarp_config()] for a panel.
#' @return A data frame with one row per number tried: `value`, `verdict`
#'   (`"clean"` when it would not be flagged), `type`, `score`, `own_trend_z`
#'   and `peers_z` (as in the evidence of [tarp_explain()]).
#' @examples
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' x <- tarp(cbind(sim$df, sim$X))
#' f <- x$flags[1, ]
#' # the value as recorded, one half-way to the repair, and the repair
#' tarp_what_if(x, f$country, f$variable, f$year,
#'              c(f$value, (f$value + f$proposed) / 2, f$proposed))
#' @export
tarp_what_if <- function(P, country, variable, year, values, p = .settings_of(P)) {
  force(p); P <- .panel_of(P)
  if (!variable %in% P$ind) stop("No such indicator in this panel.", call. = FALSE)
  if (!is.numeric(values) || !length(values) || !all(is.finite(values)))
    stop("'values' must be one or more numbers.", call. = FALSE)
  ix <- which(P$df$country == country); i <- ix[match(year, P$df$year[ix])]
  if (length(i) != 1 || is.na(i)) stop("No such country and year in this panel.", call. = FALSE)
  if (!identical(P$base$p, p)) P$base <- tarp_baseline(P, p)
  rows <- lapply(values, function(x) {
    P$X[i, variable] <- x
    e <- series_evidence(P$df$year[ix], P$X[ix, variable], P$giqr[[variable]], p)
    P$base$ZW[ix, variable] <- e$zw; P$base$MAT[ix, variable] <- e$material
    tarp_analyse(P, country, variable, list(), p, light = TRUE)$tab[match(year, P$df$year[ix]), ]
  })
  w <- do.call(rbind, rows)
  data.frame(value = values, verdict = w$verdict, type = w$type, score = w$score,
             own_trend_z = w$zw, peers_z = w$zc, stringsAsFactors = FALSE)
}

# ---- decisions, cleaned data, change log -----------------------------------

#' Apply the user's decisions
#'
#' The step behind [tarp_clean()], for a panel and a result made with the single steps.
#'
#' @param P The panel.
#' @param result A `tarp_result` from [tarp_run()].
#' @param decisions A data frame with `country`, `year`, `variable`, `action`
#'   (`"accept"` = use the proposed repair, `"keep"` = keep the original,
#'   `"custom"` = use `value`, `"checked"` = checked at source, no change,
#'   `"repair_unchecked"` = a value referred for checking that could not be
#'   checked, repaired as a data error: `value` if given, else the repair of
#'   [tarp_repair_review()]), optional `value` and `note`.
#' @return A list: `cleaned` (the panel as a table with accepted changes in
#'   place and a `repaired_cells` column; the other numbers are not changed)
#'   and `log` (one row per decision).
#' @examples
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' result <- tarp_run(sim)
#' d <- result$repairs[1:2, c("country", "year", "variable")]
#' d$action <- c("accept", "keep")
#' d$note <- c("", "confirmed by the statistics office")
#' tarp_apply_decisions(sim, result, d)$log
#' @export
tarp_apply_decisions <- function(P, result, decisions) {
  R <- result$repairs
  if (is.null(R)) R <- data.frame(country = character(0), year = integer(0),
                                  variable = character(0), repaired = numeric(0))
  if (is.null(decisions) || !nrow(decisions))
    decisions <- data.frame(country = character(0), year = integer(0), variable = character(0),
                            action = character(0), value = numeric(0), note = character(0))
  if (is.null(decisions$value)) decisions$value <- NA_real_
  if (is.null(decisions$note)) decisions$note <- ""
  key <- function(d) paste(d$country, d$year, d$variable, sep = "\r")
  orig_row <- match(paste(decisions$country, decisions$year), paste(P$df$country, P$df$year))
  orig_col <- match(decisions$variable, P$ind)
  original <- P$X[cbind(orig_row, orig_col)]
  ## twins and column duplications are not one cell: their value is the shared one
  V <- result$verdicts
  if (!is.null(V) && any(is.na(orig_col))) {
    vv <- V$value[match(key(decisions), key(V))]
    original[is.na(orig_col)] <- vv[is.na(orig_col)]
    decisions$action[is.na(orig_col) & decisions$action %in% c("accept", "custom", "repair_unchecked")] <- "keep"
  }
  proposed <- R$repaired[match(key(decisions), key(R))]
  ## values referred for checking and repaired as errors: the value stored with
  ## the decision, else the repair of tarp_repair_review()
  ru <- decisions$action == "repair_unchecked"
  if (any(ru)) {
    pv <- suppressWarnings(as.numeric(decisions$value[ru]))
    if (any(!is.finite(pv))) {
      RR <- tarp_repair_review(P, result, decisions[ru, , drop = FALSE][!is.finite(pv), , drop = FALSE])
      pv[!is.finite(pv)] <- RR$repaired[match(key(decisions[ru, , drop = FALSE][!is.finite(pv), , drop = FALSE]), key(RR))]
    }
    proposed[ru] <- pv
  }
  new <- ifelse(decisions$action %in% c("accept", "repair_unchecked"), proposed,
                ifelse(decisions$action == "custom", as.numeric(decisions$value), original))
  changed <- decisions$action %in% c("accept", "custom", "repair_unchecked") & is.finite(new)
  X <- P$X
  X[cbind(orig_row, orig_col)[changed, , drop = FALSE]] <- new[changed]
  keepc <- c("country", if (!identical(P$has_region, FALSE)) "region", "year")
  cleaned <- cbind(P$df[, keepc, drop = FALSE], as.data.frame(X, check.names = FALSE))
  rep_cells <- tapply(decisions$variable[changed], orig_row[changed],
                      function(v) paste(v, collapse = "; "))
  cleaned$repaired_cells <- ""
  if (length(rep_cells)) cleaned$repaired_cells[as.integer(names(rep_cells))] <- rep_cells
  log <- data.frame(country = decisions$country, year = decisions$year,
                    variable = decisions$variable, original = original,
                    proposed = proposed, final = ifelse(changed, new, original),
                    decision = decisions$action, note = decisions$note,
                    stringsAsFactors = FALSE)
  list(cleaned = tarp_safe_export(cleaned), log = tarp_safe_export(log))
}

`%||%` <- function(a, b) if (is.null(a)) b else a

#' Make a table safe to open in a spreadsheet
#'
#' A text cell that starts with `=`, `+`, `-`, `@`, a tab or a line return may be run as a
#' formula by a spreadsheet. Such cells get an apostrophe in front; numbers are left
#' alone. Use it before writing a table that holds text typed by other people.
#' The tables of [tarp_apply_decisions()] are already safe.
#'
#' @param d A data frame.
#' @return The data frame, with those text cells changed.
#' @examples
#' tarp_safe_export(data.frame(note = c("=1+1", "checked", "-3"), n = 1:3))
#' @export
tarp_safe_export <- function(d) {
  for (v in names(d)) if (is.character(d[[v]])) {
    bad <- !is.na(d[[v]]) & grepl("^[=+@\t\r-]", d[[v]]) & is.na(suppressWarnings(as.numeric(d[[v]])))
    d[[v]][bad] <- paste0("'", d[[v]][bad])
  }
  d
}

#' A methods paragraph describing a TARP run
#'
#' The first sentences give the counts of the run. The last describes what was done with the
#' flagged values, from the user's decisions: how many were replaced by the proposed repair, by
#' a value the user entered or by the repair of a value that could not be checked, how many were kept as recorded and how many are not decided yet.
#' Without decisions, no value is changed and the paragraph says so.
#'
#' @param result An object from [tarp()], or a `tarp_result` from [tarp_run()].
#' @param decisions The decisions, as for [tarp_apply_decisions()], or `NULL` for none.
#' @param citation The citation to show.
#' @return One paragraph of text.
#' @examples
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' x <- tarp(cbind(sim$df, sim$X))
#' cat(strwrap(tarp_methods_text(x)), sep = "\n")
#'
#' # after decisions
#' d <- x$flags[1:2, c("country", "year", "variable")]
#' d$action <- c("accept", "checked")
#' cat(strwrap(tarp_methods_text(x, d)), sep = "\n")
#' @export
tarp_methods_text <- function(result, decisions = NULL, citation = "Begashaw, Zewotir and Harrar, 2026") {
  result <- .result_of(result)
  k <- result$counts; f <- function(x) format(x, big.mark = ",")
  were <- function(n) if (n == 1) "was" else "were"
  first <- sprintf(paste("Data quality was screened with TARP v%s (%s), using the tuning constants of the published method%s.",
                         "Of %s cells, %s %s classed as data errors, %s %s referred for checking at the source",
                         "and %s extreme %s retained as real events."),
                   result$version, citation,
                   switch(result$peers %||% "",
                          neighbours = "; each country was compared with its geographic neighbours",
                          region = "; each country was compared with the countries of its region",
                          all = "; each country was compared with all the others", ""),
                   f(k[["cells"]]), f(k[["error"]]), were(k[["error"]]),
                   f(k[["review"]]), were(k[["review"]]), f(k[["keep"]]),
                   if (k[["keep"]] == 1) "value was" else "values were")
  V <- result$verdicts; fl <- V[V$verdict %in% c("error", "review"), , drop = FALSE]
  if (!nrow(fl)) return(first)
  key <- function(d) paste(d$country, d$year, d$variable, sep = "\r")
  if (is.null(decisions) || !nrow(decisions)) decisions <- data.frame(country = character(0), year = integer(0),
                                                                      variable = character(0), action = character(0))
  if (is.null(decisions$value)) decisions$value <- rep(NA_real_, nrow(decisions))
  d <- decisions[key(decisions) %in% key(fl), , drop = FALSE]
  d <- d[!duplicated(key(d), fromLast = TRUE), , drop = FALSE]
  cons <- .is_consistency(fl)[match(key(d), key(fl))]
  R <- result$repairs
  rep_ok <- if (is.null(R) || !nrow(R)) rep(FALSE, nrow(d)) else is.finite(R$repaired[match(key(d), key(R))])
  n_rep <- sum(d$action == "accept" & !cons & rep_ok)
  n_own <- sum(d$action == "custom" & !cons & is.finite(suppressWarnings(as.numeric(d$value))))
  n_chk <- sum(d$action == "checked")
  n_ru <- sum(d$action == "repair_unchecked" & !cons)
  n_kept <- nrow(d) - n_rep - n_own - n_ru
  n_left <- nrow(fl) - nrow(d)
  parts <- c(if (n_rep) sprintf("%s %s replaced by the proposed repair", f(n_rep), were(n_rep)),
             if (n_own) sprintf("%s %s replaced by a corrected value entered by the analyst", f(n_own), were(n_own)),
             if (n_ru) sprintf("%s referred for checking could not be checked at the source and %s repaired as data errors",
                               f(n_ru), were(n_ru)),
             if (n_kept) sprintf("%s %s kept as recorded%s", f(n_kept), were(n_kept),
                                 if (n_chk) sprintf(" (%s of them after checking at the source)", f(n_chk)) else ""),
             if (n_left) sprintf("%s %s not reviewed and left unchanged", f(n_left), were(n_left)))
  join <- if (length(parts) == 1) parts else paste(paste(parts[-length(parts)], collapse = ", "), "and", parts[length(parts)])
  second <- sprintf("Of the %s flagged %s, %s.", f(nrow(fl)), if (nrow(fl) == 1) "value" else "values", join)
  if (n_rep + n_own + n_ru == 0) second <- paste(second, "No value was changed.")
  if (n_left == nrow(fl))
    second <- sprintf("None of the %s flagged %s has been reviewed, so no value was changed.",
                      f(nrow(fl)), if (nrow(fl) == 1) "value" else "values")
  paste(first, second)
}

#' The settings of a run as JSON
#'
#' For the record: the version, the settings, the peers and the counts of a run.
#'
#' @param result An object from [tarp()], or a `tarp_result` from [tarp_run()].
#' @return A JSON string.
#' @examples
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' tarp_settings_json(tarp_run(sim, repair = FALSE))
#' @export
tarp_settings_json <- function(result) {
  result <- .result_of(result)
  jsonlite::toJSON(list(tarp_version = result$version, method = "TARP (published constants)",
                        peers = result$peers, settings = result$settings, counts = as.list(result$counts),
                        created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")),
                   auto_unbox = TRUE, pretty = TRUE, digits = NA)
}
