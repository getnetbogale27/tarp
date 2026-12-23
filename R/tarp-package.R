#' tarp: Flag and Repair Data Errors in Indicator Panels
#'
#' TARP is the trend-aware robust procedure. Start with [tarp()]: it checks a table, flags its data errors and proposes repairs;
#' [tarp_clean()] puts the repairs in place.
#'
#' The package is also the engine behind the TARP web application, which uses the
#' single steps: [tarp_validate()] (check a raw table), [tarp_prepare()] (turn it into a panel),
#' [tarp_run()] (classify every
#' cell and propose repairs), [tarp_explain()] (why one cell was flagged) and
#' [tarp_apply_decisions()] (the cleaned table and change log).
#'
#' @keywords internal
#' @import stats utils
"_PACKAGE"
