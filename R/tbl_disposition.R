#' Display subject disposition
#'
#' @param ard Results from [ard_disposition()].
#' @param digits Number of decimal places for percentages, from 0 to 15.
#'   Defaults to 1.
#' @param column_labels Optional character vector of headers named by group
#'   level or display column ID (`"result_1"`, `"result_2"`, ...).
#' @details This builder uses only the stored results and design rows.
#'   Status and flag percentages use the input population N; reason
#'   percentages use the N with the relevant status. A zero denominator
#'   displays as `NE`. Missing statuses, reasons, and flags are shown
#'   explicitly. Strata form separate blocks.
#' @returns A `tinyard` table with the displayed, unrounded ARD results.
#' @examples
#' randomized <- adsl[adsl$RANDFL == "Y", ]
#' ard_disposition(randomized, by = "TRT01P", subject = "USUBJID",
#'   status = "EOSSTT", reason = "DCSREAS", reason_for = "DISCONTINUED") |>
#'   tbl_disposition()
#' @seealso [ard_disposition()], [tbl_from_ard()]
#' @md
#' @export
tbl_disposition <- function(ard, digits = NULL, column_labels = NULL) {
  if (.ard_has_strata(ard)) {
    return(.tlg_by_strata(ard, function(part) {
      tbl_disposition(part, digits = digits, column_labels = column_labels)
    }, "ard_disposition"))
  }
  source <- ard
  contexts <- paste0("disposition:", c("status", "reason", "flag", "flag_missing"))
  ard <- .tbl_engine_ard(ard, "tbl_disposition", "ard_disposition", contexts)
  digits <- .tbl_digits(digits, 1)
  groups <- .ard_design_group_info(ard, "ard_disposition")
  order <- .ard_design_order_info(ard, select = function(x) x %in% contexts)
  if (!nrow(order)) {
    .ard_stop("`ard` has no disposition order rows; recreate it with `ard_disposition()`.")
  }
  rows <- data.frame(variable = order$variable, context = order$context,
    label = order$label, template = "{n} ({p}%)", digits = digits,
    row_type = ifelse(order$context %in%
      c("disposition:reason", "disposition:flag_missing"), "level", "term"),
    strata_var = NA_character_, strata_level = NA_character_,
    stringsAsFactors = FALSE)
  cells <- .tbl_arm_cells(rows, rep("arm", nrow(rows)), groups)
  levels <- unique(groups$group_level)
  ids <- paste0("result_", seq_along(levels))
  cells$column <- ids[match(cells$column, levels)]
  shown <- vapply(levels, function(level) {
    .ard_group_label(ard, groups$group_var[[1L]], level, quote = FALSE)
  }, character(1), USE.NAMES = FALSE)
  results <- ard[ard$context %in% contexts & ard$stat_name == "n", , drop = FALSE]
  overall <- !is.na(groups$group_var[[1L]]) && any(is.na(results$group_var))
  if (overall) {
    id <- paste0("result_", length(ids) + 1L)
    cells <- rbind(cells, data.frame(row = seq_len(nrow(rows)), column = id,
      group_var = NA_character_, group_level = NA_character_, blank = FALSE))
    ids <- c(ids, id)
    shown <- c(shown, "Overall")
  }
  if (!is.null(names(column_labels))) {
    keys <- names(column_labels)
    matched <- match(keys, ids)
    if (any(is.na(matched) & keys %in% shown[duplicated(shown)])) {
      .ard_stop("Group labels are ambiguous; name `column_labels` by display column IDs.")
    }
    unmatched <- is.na(matched)
    matched[unmatched] <- match(keys[unmatched], shown)
    keys[!is.na(matched)] <- ids[matched[!is.na(matched)]]
    names(column_labels) <- keys
  }
  labels <- .tbl_column_labels(stats::setNames(shown, ids), column_labels)
  tbl_from_ard(source, .ard_to_wire(rows), column_labels = labels,
    cells = .ard_to_wire(cells, design = ard)) |>
    add_footnote(paste(
      "n (%). Status and flag percentages use the input population;",
      "reason percentages use subjects with the corresponding status.",
      "NE: denominator is zero."))
}
