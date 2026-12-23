## =====================================================================
## tarp(): the whole procedure in one call, for use in R, with its print,
## summary and plot methods. It only puts together the functions of api.R;
## nothing about the method is here.
## =====================================================================

#' Flag data errors in a country-year table
#'
#' The one function most users need. It checks the table ([tarp_validate()]),
#' prepares it ([tarp_prepare()]) and runs TARP on it ([tarp_run()]). No value of
#' your data is changed: the repairs are proposals, put in place by
#' [tarp_clean()] when you ask for it.
#'
#' The table has one row for each country and year, and one numeric column for each
#' indicator. The countries can be any units followed over at least 8 years.
#'
#' @param data A data frame with a country column, a year column and the
#'   indicators; a region column is optional.
#' @param country,year,region The names of these columns. `NULL` looks for the
#'   usual names (`country`, `year`, `region`, in any case). Use `region = ""`
#'   when a column called region is not to be used.
#' @param nonneg Names of the indicators that cannot be negative.
#' @param pct Names of the indicators that are percentages, from 0 to 100. A
#'   value outside these limits is flagged as impossible. TARP does not guess them.
#' @param peers What a country is compared with: `"auto"`, `"neighbours"` or
#'   `"region"`; see [tarp_prepare()].
#' @param text What to do when an indicator has cells with text, such as
#'   `"n/a!"`: `"stop"` with a message that names them, or `"missing"` to treat
#'   them as missing values.
#' @param repair Also propose a repair for each data error.
#' @param p Settings, from [tarp_config()]. The defaults are those of the paper.
#' @param progress Show a progress bar.
#' @return An object of class `tarp`, a list with
#'   * `flags`: one row for each flagged value, data errors first: its
#'     `verdict` (`"error"`, `"review"` = check it at the source, `"keep"` =
#'     unusual but real), `error_type`, `error_score`, the evidence, and for data
#'     errors the `proposed` repair and its `method`;
#'   * `panel`, `result` and `check`: the results of [tarp_prepare()],
#'     [tarp_run()] and [tarp_validate()], for the other functions.
#' @seealso [tarp_clean()] for the repaired table, [tarp_explain()] for why a
#'   value was flagged, [plot.tarp()] and [summary.tarp()].
#' @examples
#' # a small simulated table with known errors
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' mydata <- cbind(sim$df, sim$X)
#'
#' x <- tarp(mydata)
#' x
#' summary(x)
#' head(x$flags)
#'
#' # why was the first value flagged?
#' f <- x$flags[1, ]
#' tarp_explain(x, f$country, f$variable, f$year)$sentence
#' plot(x, f$country, f$variable)
#'
#' # the table with the proposed repairs in place, and what was changed
#' out <- tarp_clean(x)
#' head(out$log)
#' @export
tarp <- function(data, country = NULL, year = NULL, region = NULL,
                 nonneg = character(0), pct = character(0),
                 peers = c("auto", "neighbours", "region"), text = c("stop", "missing"),
                 repair = TRUE, p = tarp_config(), progress = interactive()) {
  peers <- match.arg(peers); text <- match.arg(text)
  if (!is.data.frame(data)) stop("'data' must be a data frame.", call. = FALSE)
  names(data) <- trimws(names(data))
  if (anyDuplicated(names(data)))
    stop("Two columns have the same name: ", names(data)[anyDuplicated(names(data))], ".", call. = FALSE)
  unknown <- setdiff(c(nonneg, pct), names(data))
  if (length(unknown)) stop("Not a column of the data: ", paste(unknown, collapse = ", "), ".", call. = FALSE)
  chk <- tarp_validate(data, country = country, year = year, region = region, max_cells = Inf)
  bad <- chk$issues[chk$issues$severity == "error", , drop = FALSE]
  if (text == "missing") bad <- bad[bad$code != "text_in_numeric", , drop = FALSE]
  if (nrow(bad)) {
    msg <- bad$message
    named <- c(no_country = "country", no_year = "year")
    i <- bad$code %in% names(named)
    msg[i] <- sprintf("No %1$s column was found. Name it with %1$s = \"...\".", named[bad$code[i]])
    t <- bad$code == "text_in_numeric"
    if (any(t)) {
      tc <- utils::head(chk$text_cells, 5)
      msg[t] <- sprintf("%d cell(s) of the indicators contain text, for example %s. Correct them, or use text = \"missing\".",
                        nrow(chk$text_cells),
                        paste(sprintf("\"%s\" (%s, row %d)", tc$value, tc$column, tc$row), collapse = ", "))
    }
    stop("TARP cannot run on this table:\n", paste("-", msg, collapse = "\n"), call. = FALSE)
  }
  P <- tarp_prepare(data, chk, nonneg = nonneg, pct = pct, p = p, peers = peers)
  bar <- NULL
  if (isTRUE(progress)) {
    pb <- utils::txtProgressBar(style = 3); on.exit(close(pb))
    bar <- function(f) utils::setTxtProgressBar(pb, f)
  }
  r <- tarp_run(P, p, repair = repair, progress = bar)
  structure(list(flags = .flag_table(r), panel = P, result = r, check = chk), class = "tarp")
}

## the flagged values with their proposed repair: errors first, then by score
.flag_table <- function(r) {
  V <- r$verdicts; R <- r$repairs
  key <- function(d) paste(d$country, d$year, d$variable, sep = "\r")
  m <- if (is.null(R) || !nrow(R)) rep(NA_integer_, nrow(V)) else match(key(V), key(R))
  num <- function(k) if (is.null(V[[k]])) numeric(0) else V[[k]]     # a run that flags nothing
  out <- data.frame(country = V$country, year = V$year, variable = V$variable, value = num("value"),
                    verdict = V$verdict, error_type = if (nrow(V)) V$error_type else character(0),
                    error_score = num("error_score"),
                    proposed = if (is.null(R)) rep(NA_real_, nrow(V)) else R$repaired[m],
                    method = if (is.null(R)) rep(NA_character_, nrow(V)) else R$method[m],
                    own_trend_z = num("zw"), peers_z = num("zc"), corroboration = num("corroboration"),
                    shock = num("shock"), stringsAsFactors = FALSE)
  out <- out[order(match(out$verdict, c("error", "review", "keep")), -out$error_score), , drop = FALSE]
  rownames(out) <- NULL
  out
}

## the functions of api.R take a panel or a result; these let them take a `tarp` object
.panel_of <- function(x) if (inherits(x, "tarp")) x$panel else x
.result_of <- function(x) if (inherits(x, "tarp")) x$result else x
.settings_of <- function(x) if (inherits(x, "tarp")) x$result$settings else tarp_config()

#' The table with the repairs in place
#'
#' Calling this function is how you accept repairs. Without `decisions`, every data
#' error that has a proposed repair is repaired; values to check at the source and
#' real events stay as they are. To choose value by value, give `decisions`; then
#' only what they say is changed.
#'
#' @param x An object from [tarp()].
#' @param decisions `NULL` to accept every proposed repair, or a data frame of
#'   decisions as for [tarp_apply_decisions()]. The rows of `x$flags` that you
#'   choose, with a column `action` added, will do.
#' @return A list: `cleaned`, the table with a column `repaired_cells` that names the
#'   indicators changed in each row, and `log`, one row for each decision with the
#'   original and the final value.
#' @examples
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' x <- tarp(cbind(sim$df, sim$X))
#'
#' # accept every proposed repair
#' all_repaired <- tarp_clean(x)
#'
#' # accept only the first; keep the second as recorded; correct the third by hand
#' d <- x$flags[1:3, c("country", "year", "variable")]
#' d$action <- c("accept", "keep", "custom")
#' d$value <- c(NA, NA, 55.2)
#' tarp_clean(x, d)$log
#' @export
tarp_clean <- function(x, decisions = NULL) {
  if (!inherits(x, "tarp")) stop("'x' must be a result of tarp().", call. = FALSE)
  if (is.null(decisions)) {
    decisions <- x$flags[x$flags$verdict == "error" & is.finite(x$flags$proposed),
                         c("country", "year", "variable"), drop = FALSE]
    decisions$action <- rep("accept", nrow(decisions))
  } else {
    need <- setdiff(c("country", "year", "variable", "action"), names(decisions))
    if (length(need)) stop("'decisions' has no column ", paste(need, collapse = ", "), ".", call. = FALSE)
    known <- c("accept", "keep", "custom", "checked", "repair_unchecked")
    odd <- setdiff(decisions$action, known)
    if (length(odd)) stop("Unknown action: ", paste(odd, collapse = ", "), ". Use one of ",
                          paste(known, collapse = ", "), ".", call. = FALSE)
    key <- function(d) paste(d$country, d$year, d$variable, sep = "\r")
    lost <- !key(decisions) %in% key(x$flags)
    if (any(lost)) stop(sprintf("%d decision(s) are about values that were not flagged, for example %s, %s, %s.",
                                sum(lost), decisions$country[lost][1], decisions$year[lost][1],
                                decisions$variable[lost][1]), call. = FALSE)
    rownames(decisions) <- NULL
  }
  tarp_apply_decisions(x$panel, x$result, decisions)
}

.peers_line <- function(rule) {
  switch(rule, neighbours = "its geographic neighbours", region = "the countries of its region",
         "all the other countries")
}

## what the check left out or changed; the user should see it
.check_notes <- function(chk) {
  m <- chk$issues$message[chk$issues$severity == "warning"]
  if (nrow(chk$text_cells)) m <- c(m, sprintf("%d cell(s) with text were treated as missing.", nrow(chk$text_cells)))
  m
}

.size_line <- function(P) {
  sprintf("%d countries, %d years (%d-%d), %d indicators", length(P$countries), length(P$years),
          min(P$years), max(P$years), length(P$ind))
}

#' @export
print.tarp <- function(x, ...) {
  k <- x$result$counts; f <- function(n) format(n, big.mark = ",", width = 7)
  cat("TARP: ", .size_line(x$panel), "\n", sep = "")
  cat("Each country was compared with ", .peers_line(x$result$peers), ".\n\n", sep = "")
  n_rep <- sum(is.finite(x$flags$proposed))
  cat(f(k[["error"]]), " data errors, ", format(n_rep, big.mark = ","), " with a proposed repair\n", sep = "")
  cat(f(k[["review"]]), " values to check at the source\n", sep = "")
  cat(f(k[["keep"]]), " unusual values kept as real\n", sep = "")
  notes <- .check_notes(x$check)
  if (length(notes)) cat("\nAbout the table:\n", paste0("- ", notes, "\n"), sep = "")
  cat("\nNothing was changed. See x$flags, summary(x) and plot(x).\ntarp_clean(x) puts the repairs in place.\n")
  invisible(x)
}

#' Summary of a TARP run
#'
#' How many values were flagged, for each indicator and each country, and the
#' clearest data errors.
#'
#' @param object An object from [tarp()].
#' @param x A summary, from `summary()`.
#' @param n How many indicators, countries and errors to print.
#' @param ... Not used.
#' @return An object of class `summary.tarp`: a list with `counts`, the tables
#'   `indicators` and `countries` (columns `error`, `review` and `keep`; all of
#'   them, most errors first), `errors` (the rows of `flags` classed as data errors),
#'   `size` and `peers`. A flag for a whole duplicated column belongs to no single country and
#'   is left out of `countries`; a flag that names several indicators counts for each of them.
#' @examples
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' x <- tarp(cbind(sim$df, sim$X))
#' s <- summary(x)
#' print(s, n = 3)
#' s$countries
#' @export
summary.tarp <- function(object, ...) {
  V <- object$flags; P <- object$panel
  tab <- function(who, verdict, all) {
    t <- table(factor(who, levels = all), factor(verdict, levels = c("error", "review", "keep")))
    d <- data.frame(name = all, error = as.integer(t[, "error"]), review = as.integer(t[, "review"]),
                    keep = as.integer(t[, "keep"]), stringsAsFactors = FALSE)
    d <- d[order(-d$error, -d$review, -d$keep, d$name), , drop = FALSE]
    rownames(d) <- NULL
    d
  }
  vars <- strsplit(V$variable, " = ", fixed = TRUE)
  ind <- tab(as.character(unlist(vars)), rep(V$verdict, lengths(vars)), P$ind); names(ind)[1] <- "variable"
  one <- V$country %in% P$countries
  ctry <- tab(V$country[one], V$verdict[one], P$countries); names(ctry)[1] <- "country"
  structure(list(counts = object$result$counts, indicators = ind, countries = ctry,
                 errors = V[V$verdict == "error", , drop = FALSE],
                 size = .size_line(P), peers = object$result$peers), class = "summary.tarp")
}

#' @rdname summary.tarp
#' @export
print.summary.tarp <- function(x, n = 5, ...) {
  k <- x$counts; f <- function(v) format(v, big.mark = ",")
  cat("TARP: ", x$size, "\n", sep = "")
  cat(sprintf("%s cells checked: %s data errors, %s to check at the source, %s kept as real\n",
              f(k[["cells"]]), f(k[["error"]]), f(k[["review"]]), f(k[["keep"]])))
  show <- function(title, d) if (nrow(d)) {
    cat("\n", title, "\n", sep = ""); print(utils::head(d, n), row.names = FALSE)
    if (nrow(d) > n) cat("... and ", f(nrow(d) - n), " more\n", sep = "")
  }
  some <- function(d) d[d$error + d$review > 0, , drop = FALSE]
  show("Indicators with the most data errors", some(x$indicators))
  show("Countries with the most data errors", some(x$countries))
  show("Clearest data errors", x$errors[, c("country", "year", "variable", "value", "proposed", "error_score")])
  invisible(x)
}

## colours of the verdicts, close to those of the apps but told apart by colour-blind
## readers too; each also has a symbol of its own
.TARP_COL <- c(error = "#B42318", review = "#C98500", keep = "#1D5FA8")
.TARP_PCH <- c(error = 4, review = 17, keep = 15)
.TARP_WORD <- c(error = "Data error", review = "Check at the source", keep = "Kept as real")

#' Plots of a TARP run
#'
#' Without `country` and `variable`: the indicators with the most data errors and values to
#' check at the source. With both: one series, its robust trend, its flagged
#' values and the proposed repairs.
#'
#' @param x An object from [tarp()].
#' @param country,variable The series to show, both or neither.
#' @param n The largest number of indicators to show.
#' @param ... Passed to [graphics::plot()] for a series, or to
#'   [graphics::barplot()] for the indicators, for example `main`.
#' @return The numbers shown, invisibly: a data frame.
#' @examples
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' x <- tarp(cbind(sim$df, sim$X))
#' plot(x)
#' plot(x, x$flags$country[1], x$flags$variable[1])
#' @export
plot.tarp <- function(x, country = NULL, variable = NULL, n = 15, ...) {
  if (is.null(country) != is.null(variable))
    stop("Give both 'country' and 'variable' for one series, or neither.", call. = FALSE)
  if (is.null(country)) .plot_indicators(x, n, ...) else .plot_series(x, country, variable, ...)
}

.plot_indicators <- function(x, n, ...) {
  d <- summary.tarp(x)$indicators
  d <- d[d$error + d$review > 0, c("variable", "error", "review"), drop = FALSE]
  if (!nrow(d)) { message("No data errors and nothing to check: there is nothing to plot."); return(invisible(d)) }
  s <- utils::head(d, n); s <- s[rev(seq_len(nrow(s))), , drop = FALSE]
  lab <- .plot_text(tarp_indicator_label(s$variable, x$panel))
  long <- nchar(lab) > 38; lab[long] <- paste0(substr(lab[long], 1, 36), "...")
  old <- graphics::par(no.readonly = TRUE); on.exit(graphics::par(old))
  graphics::par(mar = c(4, 1, 5, 1.5), las = 1)
  wide <- max(graphics::strwidth(lab, units = "inches", cex = 0.85)) + 0.25
  graphics::par(mai = c(0.8, min(wide, 0.5 * graphics::par("din")[1]), 1, 0.35))
  a <- list(...)
  a$height <- t(as.matrix(s[, c("error", "review")]))
  set <- list(horiz = TRUE, names.arg = lab, col = .TARP_COL[c("error", "review")], border = "white",
              cex.names = 0.85, xlab = "Flagged values", main = "", space = 0.45)
  a <- c(a, set[setdiff(names(set), names(a))])
  title <- a$main; a$main <- ""
  do.call(graphics::barplot, a)
  graphics::title(main = if (nzchar(title)) title else
    if (nrow(d) > n) sprintf("The %d indicators with the most data errors", nrow(s)) else "Flagged values by indicator", line = 2.6)
  .key(.TARP_WORD[c("error", "review")], fill = .TARP_COL[c("error", "review")], border = NA)
  invisible(d)
}

.plot_series <- function(x, country, variable, ...) {
  P <- x$panel
  if (!country %in% P$countries) stop("No such country in this panel: ", country, ".", call. = FALSE)
  if (!variable %in% P$ind) stop("No such indicator in this panel: ", variable, ".", call. = FALSE)
  s <- tarp_analyse(P, country, variable, list(), x$result$settings, light = TRUE)$tab[, c("year", "value", "trend")]
  V <- x$flags[x$flags$country == country & x$flags$variable == variable, , drop = FALSE]
  m <- match(s$year, V$year)
  s$verdict <- ifelse(is.na(m), "clean", V$verdict[m]); s$proposed <- V$proposed[m]
  if (!any(is.finite(s$value))) stop("This series has no values.", call. = FALSE)
  old <- graphics::par(no.readonly = TRUE); on.exit(graphics::par(old))
  graphics::par(mar = c(4, 4.5, 5, 1.5), las = 1)
  a <- list(...)
  unit <- P$unit[[variable]]
  set <- list(main = "", xlab = "Year", ylab = if (is.na(unit) || !nzchar(unit)) "Value" else .plot_text(unit),
              ylim = range(s$value, s$trend, s$proposed, finite = TRUE), bty = "l")
  a <- c(a, set[setdiff(names(set), names(a))])
  title <- a$main; a$main <- ""
  do.call(graphics::plot, c(list(s$year, s$value, type = "n"), a))
  graphics::title(main = if (nzchar(title)) title else
    sprintf("%s: %s", country, .plot_text(tarp_indicator_label(variable, P))), line = 2.6)
  graphics::lines(s$year, s$trend, col = "#5B6675", lty = 2, lwd = 2)
  graphics::lines(s$year, s$value, col = "#1B2430", lwd = 2)
  graphics::points(s$year, s$value, col = "#1B2430", pch = 16, cex = 0.5)
  key <- list(text = c("Reported", "Trend"), col = c("#1B2430", "#5B6675"), lty = c(1, 2), pch = c(NA, NA))
  for (v in names(.TARP_COL)) if (any(i <- s$verdict == v)) {
    graphics::points(s$year[i], s$value[i], col = .TARP_COL[[v]], pch = .TARP_PCH[[v]], cex = 1.5, lwd = 3)
    key <- list(text = c(key$text, .TARP_WORD[[v]]), col = c(key$col, .TARP_COL[[v]]),
                lty = c(key$lty, NA), pch = c(key$pch, .TARP_PCH[[v]]))
  }
  if (any(i <- is.finite(s$proposed))) {
    graphics::points(s$year[i], s$proposed[i], col = "#00A08A", pch = 1, cex = 1.6, lwd = 2.5)
    key <- list(text = c(key$text, "Proposed repair"), col = c(key$col, "#00A08A"),
                lty = c(key$lty, NA), pch = c(key$pch, 1))
  }
  .key(key$text, col = key$col, lty = key$lty, pch = key$pch, lwd = 2)
  invisible(s)
}

## small figures, as in CO2, that a PDF cannot draw with its usual fonts
.plot_text <- function(x) chartr("\u2082\u2084", "24", x)

## a legend in one or two rows between the title and the plot
.key <- function(text, ...) {
  u <- graphics::par("usr"); w <- function(nc) graphics::legend(u[1], u[4], unname(text), ncol = nc, bty = "n", cex = 0.85, plot = FALSE, ...)$rect$w
  nc <- length(text)
  while (nc > 1 && w(nc) > u[2] - u[1]) nc <- nc - 1
  graphics::legend(u[1], u[4], unname(text), ncol = nc, bty = "n", cex = 0.85, xpd = NA, yjust = 0, ...)
}
