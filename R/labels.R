## Names of indicators as people read them, not as columns of a data file.
## The data keep their column names (they are the keys of the panel and of every export);
## everything a user reads goes through tarp_indicator_label().

## column name -> readable name, for a user's own file
## ("school_enrolment_pct" -> "School enrolment (%)", "under5_deaths" -> "Under-five deaths")
.tarp_pretty_name <- function(v) {
  vapply(v, function(x) {
    if (!grepl("[_.]", x) && grepl(" ", x)) return(x)        # already written as a name
    tok <- strsplit(tolower(x), "[_. ]+")[[1]]
    tok <- tok[nzchar(tok)]
    if (!length(tok)) return(x)
    unit <- character(0)
    if (tail(tok, 1) %in% c("pct", "percent", "perc")) { unit <- "(%)"; tok <- head(tok, -1) }
    else if (tail(tok, 1) %in% c("usd", "eur", "gbp")) { unit <- sprintf("(%s)", toupper(tail(tok, 1))); tok <- head(tok, -1) }
    word <- c(under5 = "under-five", u5 = "under-five", co2 = "CO\u2082", ch4 = "CH\u2084", n2o = "N\u2082O",
              gdp = "GDP", gni = "GNI", hiv = "HIV", bcg = "BCG", dtp3 = "DTP3", lulucf = "LULUCF",
              pm25 = "PM2.5", ppp = "PPP", sdg = "SDG", excl = "excl.", incl = "incl.", pop = "population")
    hit <- tok %in% names(word)
    tok[hit] <- word[tok[hit]]
    if (!length(tok)) return(paste(unit, collapse = " "))
    s <- paste(c(tok, unit), collapse = " ")
    if (!grepl("^[A-Z]{2}", s)) s <- paste0(toupper(substr(s, 1, 1)), substr(s, 2, nchar(s)))
    s
  }, "", USE.NAMES = FALSE)
}

## readable names of common SDG indicators (the paper's names for them)
.tarp_dictionary_labels <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      f <- system.file("labels", "indicator_names.csv", package = utils::packageName())
      dd <- if (nzchar(f) && file.exists(f))
        tryCatch(utils::read.csv(f, stringsAsFactors = FALSE, encoding = "UTF-8"), error = function(e) NULL)
      cache <<- if (is.null(dd)) character(0) else stats::setNames(dd$label, dd$variable)
    }
    cache
  }
})

#' Readable names of indicators
#'
#' The name under which an indicator is shown: the label of the panel when there is one, the
#' usual name for a common SDG indicator (such as `under5_mortality_rate`) or one of the simulated
#' benchmark, and otherwise the column name written out in words ("school_enrolment_pct" becomes "School enrolment (%)").
#' A flag of a panel-wide check names two or more indicators joined by `" = "`; each is named.
#'
#' @param x Column names of indicators.
#' @param P Optional panel object, from [tarp_prepare()] or [tarp_from_table()].
#' @return A character vector of names, one per element of `x`.
#' @examples
#' tarp_indicator_label(c("school_enrolment_pct", "under5_deaths", "gdp_per_capita_usd"))
#' @export
tarp_indicator_label <- function(x, P = NULL) {
  dict <- c(.tarp_dictionary_labels(), .bm_labels())
  one <- function(v) {
    if (!is.null(P) && !is.null(P$label) && v %in% names(P$label) && !is.na(P$label[[v]])) return(P$label[[v]])
    if (v %in% names(dict)) return(dict[[v]])
    .tarp_pretty_name(v)
  }
  vapply(as.character(x), function(v) {
    parts <- strsplit(v, " = ", fixed = TRUE)[[1]]
    paste(vapply(parts, one, ""), collapse = " = ")
  }, "", USE.NAMES = FALSE)
}
