#' Put a table's ARD in its producer's row order, without row names.
#' @noRd
.tlg_canonical_ard <- function(x, source) {
  ard <- x@ard
  ard <- ard[order(match(.ard_keys(ard), .ard_keys(source))), , drop = FALSE]
  rownames(ard) <- NULL
  methods::initialize(x, ard = ard)
}

#' Trace displayed cells to their analysis results
#'
#' List, for every displayed result cell of a table, the ARD results that
#' the cell shows. Use it to check a displayed value against the unrounded
#' result, or to find the cells built from one result.
#'
#' @param x A \code{\linkS4class{tinyard}} table built by a tinyard table
#'   function, such as \code{\link{tbl_summary}()}, \code{\link{tbl_ae}()},
#'   \code{\link{tbl_lab_shift}()}, \code{\link{tbl_from_ard}()} (and the
#'   tables built on it), or \code{\link{tbl_stack}()}.
#' @details A cell that shows several statistics, such as
#'   \code{"{mean} ({sd})"}, has one record per statistic, in the order of
#'   its template. Headings and structural blanks have none. Cells that a
#'   table derives from its results also list them: a category in a group
#'   with no records (\code{"0"}) lists \code{n} and \code{p}, a p-value
#'   cell lists \code{p.value}, and a non-estimable difference
#'   (\code{"NE"}) lists the missing \code{estimate}. Every listed key
#'   identifies exactly one row of \code{x$ard}. In a
#'   \code{\link{tbl_stack}()} result, rows from an input table without a
#'   cell map have no records.
#' @returns A data frame with one row per displayed result value: \code{row}
#'   (row index in \code{x$table_body}), \code{column} (display column ID,
#'   a column name of \code{x$table_body}), the ARD result keys
#'   (all group and stratum pairs, \code{variable}, \code{context}, and
#'   \code{stat_name}), and the unrounded \code{stat_value}. Rows are in
#'   display column order, then display row order.
#' @examples
#' tab <- ard_summary(adsl[c("TRT01A", "AGE", "SEX")], by = "TRT01A") |>
#'   tbl_summary()
#' cells <- trace_ard(tab)
#' head(cells)
#'
#' # The results behind the first age cell, before rounding.
#' first <- cells[cells$row == 1L & cells$column == "stat_1", ]
#' first[c("stat_name", "stat_value")]
#' tab$table_body$stat_1[[1L]]
#' @seealso \code{\link{compare_ard}} to reconcile the results themselves.
#' @export
trace_ard <- function(x) {
  .tlg_assert(x, check_state = FALSE)
  .tlg_assert_current_ard(x)
  map <- x@state[["ard_cells"]]
  if (is.null(map)) {
    .ard_stop("`x` has no cell map; rebuild it with a tinyard table function.")
  }
  map <- map[order(match(map$column, names(x@table_body)), map$row), ,
    drop = FALSE]
  map$stat_value <- x@ard$stat_value[
    match(.ard_wire_keys(map), .ard_wire_keys(x@ard))]
  rownames(map) <- NULL
  map
}
