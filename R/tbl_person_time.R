#' Display person-time incidence rates
#'
#' Lays out the results of [ard_person_time()] with one column per group:
#' population size, subjects with an event, event records, person-time, and
#' the incidence rate with its exact Poisson confidence interval. It is a
#' fixed layout over [tbl_from_ard()] and calculates nothing.
#'
#' @param ard Results from [ard_person_time()]. Raw data and ARDs from
#'   other engines are errors.
#' @param digits `NULL` (2 decimals) or one whole number from 0 to 15 for
#'   person-time, rates, and confidence limits. Counts are integers.
#' @param column_labels Optional character vector of headers named by group
#'   level (for example `c(Placebo = "PBO")`) or by display column ID
#'   (`"result_1"`, `"result_2"`, ... in group order, the IDs used by
#'   [modify_header()]); groups not named keep their level as header.
#'   Display column IDs take precedence over matching group labels; use IDs
#'   when joint group labels are ambiguous.
#' @details Group order and labels come from the ARD design rows. The
#'   person-time and rate row labels are the stored labels, so they carry
#'   the follow-up and rate units; the CI label uses the stored confidence
#'   level. Rows are unindented `"term"` rows. A group with no exposure shows `"NE"` for its rate. Footnotes
#'   describe the counts and the interval method.
#'
#'   The result equals the corresponding [tbl_from_ard()] call with a
#'   `cells` map followed by [add_footnote()].
#'
#'   Headers do not include `"(N = x)"` by design: the population size is
#'   the first body row. To add it to a header, use [modify_header()] with
#'   the display column IDs, for example
#'   `modify_header(result_1 = "Placebo\n(N = 86)")`.
#' @returns A `tinyard` table whose `ard` holds the displayed results at
#'   full precision.
#' @examples
#' exposure <- adex[adex$SAFFL == "Y" & adex$PARAMCD == "TRTDUR", ]
#' exposure$YEARS <- exposure$AVAL / 365.25
#' teae <- adae[adae$TRTEMFL == "Y" & adae$SAFFL == "Y", ]
#' ard_person_time(teae, exposure, by = "TRT01A", subject = "USUBJID",
#'   follow_up = "YEARS", follow_up_unit = "years") |>
#'   tbl_person_time()
#' @seealso [ard_person_time()] to compute the results; [tbl_from_ard()]
#' @md
#' @export
tbl_person_time <- function(ard, digits = NULL, column_labels = NULL) {
  if (.ard_has_strata(ard)) {
    return(.tlg_by_strata(ard, function(part) {
      tbl_person_time(part, digits = digits, column_labels = column_labels)
    }, "ard_person_time"))
  }
  source <- ard
  ard <- .tbl_engine_ard(ard, "tbl_person_time", "ard_person_time",
    "person_time")
  digits <- .tbl_digits(digits, 2)
  groups <- .ard_design_group_info(ard, "ard_person_time")
  results <- ard[ard$context == "person_time", , drop = FALSE]
  label <- function(stat) unique(results$stat_label[results$stat_name == stat])
  level <- unique(results$stat_value[results$stat_name == "conf.level"])
  if (length(level) != 1L || length(label("person_time")) != 1L ||
    length(label("rate")) != 1L || length(unique(results$variable)) != 1L) {
    .ard_stop("`ard` must hold the results of one `ard_person_time()` call; recreate it if it lacks `conf.level`.")
  }
  rows <- data.frame(variable = results$variable[[1L]],
    label = c("N", "Subjects with event", "Event records",
      label("person_time"), label("rate"),
      sprintf("%s%% CI", format(100 * level))),
    template = c("{N}", "{subjects_with_event}", "{events}",
      "{person_time}", "{rate}", "({rate_ci_low}, {rate_ci_high})"),
    context = "person_time", digits = c(NA, NA, NA, digits, digits, digits),
    row_type = "term", stringsAsFactors = FALSE)
  cells <- .tbl_arm_cells(cbind(rows, strata_var = NA_character_,
    strata_level = NA_character_), rep("arm", nrow(rows)), groups)
  columns <- unique(groups$group_level)
  ids <- paste0("result_", seq_along(columns))
  cell_ids <- if (any(!nzchar(columns))) ids else columns
  cells$column <- cell_ids[match(cells$column, columns)]
  shown <- vapply(columns, function(level) {
    .ard_group_label(ard, groups$group_var[[1L]], level, quote = FALSE)
  }, character(1), USE.NAMES = FALSE)
  if (!is.null(names(column_labels))) {
    keys <- names(column_labels)
    matched <- match(keys, ids)
    if (any(is.na(matched) & keys %in% shown[duplicated(shown)])) {
      .ard_stop("Joint group labels are ambiguous; name `column_labels` by display column IDs.")
    }
    unmatched <- is.na(matched)
    matched[unmatched] <- match(keys[unmatched], shown)
    keys[!is.na(matched)] <- cell_ids[matched[!is.na(matched)]]
    names(column_labels) <- keys
  }
  labels <- .tbl_column_labels(stats::setNames(shown, cell_ids), column_labels)
  notes <- c(
    paste("Subjects with event count each subject once; event records",
      "count every record. Rate: event records divided by summed",
      "person-time."),
    sprintf("%s%% CI: exact (Garwood) Poisson interval for the event count.",
      format(100 * level))
  )
  tbl_from_ard(source, rows, column_labels = labels,
    cells = .ard_to_wire(cells, design = ard)) |>
    add_footnote(notes)
}
