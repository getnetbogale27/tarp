#' A simulated panel with known errors and real events
#'
#' A small made-up panel that behaves like indicator data: each country has its own level
#' and trend, the indicators are related, and two kinds of unusual values are put in and
#' remembered. A **data error** is one wrong cell; a **shock** is one country and year in
#' which many indicators move together, as in a real event. Used in the examples and to see
#' how TARP works when the truth is known.
#'
#' @param seed A whole number: the same seed gives the same panel. `NULL` draws one.
#' @param n_region,n_per_region The number of regions (at most 5) and of countries in each.
#' @param years The years.
#' @param n_errors,n_shocks The number of data errors and of shocks.
#' @param p Settings, from [tarp_config()].
#' @param shape `"straight"`: nearly linear trends and relations; `"curved"`: S-curves,
#'   plateaus and bends.
#' @return A panel, as from [tarp_prepare()]: a list with, among others, `df` (the country,
#'   region and year of each row), `X` (the values, one column for each indicator),
#'   `truth` (a table like `X` with `"error"`, `"shock"` or `""`) and `seed`.
#' @examples
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' table(sim$truth)
#'
#' # as a table, such as a user would have
#' mydata <- cbind(sim$df, sim$X)
#' mydata[1:3, 1:6]
#' @name tarp_simulate
#' @usage tarp_simulate(seed = NULL, n_region = 4, n_per_region = 5, years = 2000:2024,
#'   n_errors = 25, n_shocks = 7, p = TARP_DEFAULTS, shape = c("straight", "curved"))
#' @rawNamespace export(tarp_simulate)
NULL

#' The engine of TARP
#'
#' The functions behind [tarp()] and [tarp_run()], for those who want a single step. They are
#' ported from the research code of the paper and tested to give its results. Most users do
#' not need them.
#'
#' * `tarp_from_table()` makes a panel from a clean data frame; [tarp_prepare()] also
#'   corrects the table and sets the neighbours.
#' * `tarp_analyse()` analyses one series: one country and one indicator.
#' * `tarp_classify_panel()` gives the verdict of every flagged value of a panel.
#' * `tarp_repair_panel()` proposes a repair for every data error: linear interpolation
#'   for an isolated spike, multiple imputation otherwise.
#'
#' @param d A data frame with the columns `country` and `year`, optionally `region`, and one
#'   numeric column for each indicator.
#' @param nonneg,pct Names of the indicators that cannot be negative, and of those that are
#'   percentages (0 to 100).
#' @param p Settings, from [tarp_config()].
#' @param max_cells The largest panel accepted (rows x indicators).
#' @param P A panel, from [tarp_prepare()], [tarp_simulate()] or `tarp_from_table()`.
#' @param country,variable The series.
#' @param mods Changes to try on the series before it is analysed, for teaching: a list with
#'   `err_on = TRUE`, `err_year`, `err_kind` (`"shift"`, `"x10"` or `"d10"`) and `err_size` for
#'   an error, and `shock_on = TRUE`, `shock_year`, `shock_size` and `shock_n` for a shock.
#'   An empty list changes nothing.
#' @param light Leave out the values of the peers, which is faster.
#' @param progress Optional function called with a number between 0 and 1.
#' @param V The verdicts, from `tarp_classify_panel()`.
#' @return `tarp_from_table()`: a panel. `tarp_analyse()`: a list whose `tab` has one row for
#'   each year, with the value, the trend, the evidence, the score and the verdict, and whose
#'   `partners` names the related indicators. `tarp_classify_panel()`: a data frame with one row for each
#'   flagged value, or `NULL` when there is none. `tarp_repair_panel()`: a data frame with one row for each data error,
#'   its `original` and `repaired` value and the `method`.
#' @examples
#' sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
#' a <- tarp_analyse(sim, "Country 05", "infant_mortality", light = TRUE)
#' a$tab[a$tab$candidate, c("year", "value", "trend", "zw", "zc", "score", "verdict")]
#'
#' V <- tarp_classify_panel(sim)
#' table(V$verdict)
#' head(tarp_repair_panel(sim, V))
#' @name tarp_engine
#' @aliases tarp_from_table tarp_analyse tarp_classify_panel tarp_repair_panel
#' @usage
#' tarp_from_table(d, nonneg = character(0), pct = character(0), p = TARP_DEFAULTS,
#'   max_cells = 300000)
#'
#' tarp_analyse(P, country, variable, mods = list(), p = TARP_DEFAULTS, light = FALSE)
#'
#' tarp_classify_panel(P, p = TARP_DEFAULTS, progress = NULL)
#'
#' tarp_repair_panel(P, V, p = TARP_DEFAULTS, progress = NULL)
#' @rawNamespace export(tarp_from_table, tarp_analyse, tarp_classify_panel, tarp_repair_panel)
NULL
