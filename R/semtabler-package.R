#' semtabler: Publication-Ready Tables for Structural Equation Models
#'
#' Main functions:
#' * [semtable()] - parameter table for one or more lavaan models/groups.
#' * [compare_fit()] - fit-comparison table with difference tests.
#' * [save_semtable()] - write HTML, LaTeX, Markdown, Word, CSV.
#' * [sim_semtable()] - Monte Carlo simulation summaries (Mplus), with
#'   [sim_problems()] for improper solutions and [sim_conditions()] for
#'   condition factors read from folder names.
#' * [sem_params()], [sem_fit_measures()], [sim_params()], [sim_long()] - the
#'   tidy data behind the tables.
#'
#' The design is inspired by the archived 'semTable' package by Paul E.
#' Johnson and Benjamin Kite. semtabler is a new implementation that reads
#' lavaan objects only through lavaan's exported functions.
#'
#' @keywords internal
"_PACKAGE"
