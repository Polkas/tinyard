#' Display ANCOVA results in the standard efficacy layout
#'
#' Lays out the results of [ard_ancova()] with one column per treatment arm:
#' descriptive summaries, least-squares (LS) means, and differences versus
#' the stored reference arm. It is a fixed layout over [tbl_from_ard()]: no
#' statistic is calculated and the reference arm is read from the ARD
#' design rows, never inferred from comparison labels.
#'
#' @param ard Results from [ard_ancova()], unchanged apart from row
#'   selection. Raw data and ARDs from other engines are errors.
#' @param digits `NULL` (2 decimals) or one whole number from 0 to 15 for
#'   every non-integer statistic. Counts are integers and p-values keep the
#'   default bounded p-value display of [tbl_from_ard()].
#' @param column_labels Optional character vector of headers named by
#'   treatment arm level (for example `c(Placebo = "PBO")`) or by display
#'   column ID (`"result_1"`, `"result_2"`, ... in arm order, the IDs used
#'   by [modify_header()]); arms not named keep their level as header.
#' @details Rows within each stratum:
#'   * for each `describe` column, `n` and `Mean (SD)` under a heading with
#'     the column label;
#'   * `n` (analysis-set observations), `LS mean (SE)` and its CI;
#'   * `Difference vs <reference> (SE)`, its CI, and the two-sided p-value,
#'     blank in the reference column.
#'
#'   With descriptive rows, the model rows follow an "Analysis of
#'   covariance" heading. CI labels use the stored confidence level.
#'   Footnotes state the LS-mean weighting and the interval method. The
#'   overall F test stays in the ARD (`context == "ancova:test"`).
#'
#'   The result equals the corresponding [tbl_from_ard()] call with a
#'   `cells` map followed by [add_footnote()]; use that call, or the table
#'   verbs, for another layout.
#'
#'   Headers do not include `"(N = x)"` by design: the analysis-set `n` can
#'   differ by stratum and is shown in the `n` rows instead. To add a count,
#'   use [modify_header()] with the display column IDs, for example
#'   `modify_header(result_1 = "Placebo\n(N = 79)")`.
#'
#'   A stratified ARD (`ard_ancova(strata = )`) is shown as one block per
#'   stratum, in stored order, each under a `column: level` heading, as in
#'   [tbl_summary()]; a footnote states that each stratum has its own model.
#' @returns A `tinyard` table whose `ard` holds the displayed results at
#'   full precision.
#' @examples
#' wk8 <- adqs[adqs$EFFFL == "Y" & adqs$PARAMCD == "ADASCOG" &
#'   adqs$AVISIT == "Week 8" & adqs$ANL02FL == "Y", ]
#' ard_ancova(wk8, by = "TRT01P", response = "CHG", covariates = "BASE",
#'   reference = "Placebo") |>
#'   tbl_ancova()
#'
#' # Descriptive rows, and one fit per visit stratum.
#' observed <- adqs[adqs$EFFFL == "Y" & adqs$PARAMCD == "ADASCOG" &
#'   adqs$AVISITN > 0 & adqs$ANL01FL == "Y", ]
#' by_visit <- ard_ancova(observed, by = "TRT01P", strata = "AVISIT",
#'   response = "CHG", covariates = "BASE", reference = "Placebo",
#'   describe = c(Baseline = "BASE"))
#' tbl_ancova(by_visit, digits = 1)$table_body
#'
#' # Rename columns by arm or by display column ID; a wrong name lists the
#' # valid ones.
#' tbl_ancova(by_visit,
#'   column_labels = c(Placebo = "PBO", result_2 = "Low dose"))$meta$headers
#' try(tbl_ancova(by_visit, column_labels = c(Active = "A")))
#' @seealso [ard_ancova()] to compute the results; [tbl_from_ard()]
#' @md
#' @export
tbl_ancova <- function(ard, digits = NULL, column_labels = NULL) {
  if (.ard_has_strata(ard)) {
    out <- .tlg_by_strata(ard, function(part) {
      tbl_ancova(part, digits = digits, column_labels = column_labels)
    }, "ard_ancova")
    return(add_footnote(out,
      "A separate ANCOVA model is fitted within each stratum."))
  }
  source <- ard
  lsmeans <- paste0("ancova:lsmean:", c("equal", "proportional"))
  ard <- .tbl_engine_ard(ard, "tbl_ancova", "ard_ancova", lsmeans)
  digits <- .tbl_digits(digits, 2)
  groups <- .ard_design_group_info(ard, "ard_ancova")
  if (!any(groups$reference)) {
    .ard_stop("`ard` stores no reference arm; recreate it with `ard_ancova()`.")
  }
  context <- intersect(lsmeans, ard$context)
  lsmean <- ard[ard$context == context[[1L]], , drop = FALSE]
  response <- unique(lsmean$variable)
  level <- unique(lsmean$stat_value[lsmean$stat_name == "conf.level"])
  if (length(context) != 1L || length(response) != 1L || length(level) != 1L) {
    .ard_stop("`ard` must hold the results of one `ard_ancova()` call.")
  }
  # Stored order rows, not ARD row order, fix the describe sequence.
  described_all <- .ard_design_order_info(ard, variables = TRUE)
  if (any(ard$context == "ancova:descriptive") && !nrow(described_all)) {
    .ard_stop("`ard` has no describe order rows; recreate it with `ard_ancova()`.")
  }
  ci <- sprintf("%s%% CI", format(100 * level))
  reference <- groups$group_level[groups$reference]
  described <- data.frame(variable = described_all$variable,
    variable_label = described_all$label, stringsAsFactors = FALSE)
  rows <- list()
  add <- function(variable, context, label, template, digits, kind,
                  row_type = "level") {
    rows[[length(rows) + 1L]] <<- data.frame(variable = variable,
      label = label, template = template, context = context,
      strata_var = NA_character_, strata_level = NA_character_,
      digits = digits, row_type = row_type, kind = kind,
      stringsAsFactors = FALSE)
  }
  for (j in seq_len(nrow(described))) {
    add(described$variable[[j]], "ancova:descriptive",
      described$variable_label[[j]], "", NA, "none", "label")
    add(described$variable[[j]], "ancova:descriptive",
      c("n", "Mean (SD)"), c("{n}", "{mean} ({sd})"),
      c(NA, digits), "arm")
  }
  if (nrow(described)) {
    add(response, context, "Analysis of covariance", "", NA, "none",
      "label")
  }
  add(response, context, c("n", "LS mean (SE)", ci),
    c("{n}", "{estimate} ({std.error})", "({conf.low}, {conf.high})"),
    c(NA, digits, digits), "arm")
  add(response, "ancova:difference",
    c(sprintf("Difference vs %s (SE)", reference), ci, "p-value"),
    c("{estimate} ({std.error})", "({conf.low}, {conf.high})",
      "{p.value}"), c(digits, digits, NA), "comparison")
  rows <- do.call(rbind, rows)
  rownames(rows) <- NULL
  cells <- .tbl_arm_cells(rows, rows$kind, groups)
  rows$kind <- NULL
  columns <- .tbl_group_columns(ard, groups, rows, cells, column_labels)

  weights <- if (context == lsmeans[[1L]]) {
    "equally"
  } else {
    "by their observed proportions"
  }
  notes <- c(
    sprintf(paste("LS mean: least-squares mean from an analysis of",
      "covariance; categorical covariate levels are weighted %s."), weights),
    sprintf(paste("Differences are versus the reference arm; %s and",
      "two-sided p-values use Student t with the residual degrees of",
      "freedom, without multiplicity adjustment."), ci)
  )
  tbl_from_ard(source, .ard_to_wire(rows), column_labels = columns$labels,
    cells = .ard_to_wire(columns$cells, design = ard)) |>
    add_footnote(notes)
}

#' Translate display column IDs (`result_j`) in `column_labels` to the
#' column keys of a fixed non-group layout (such as `tbl_model()`'s statistic
#' columns), so `column_labels` accepts the IDs used by
#' `modify_header()` as well as the keys. Keys take precedence; unknown
#' names are left for `.tbl_column_labels()` to reject.
#' @noRd
.tbl_column_keys <- function(keys, column_labels) {
  ids <- names(column_labels)
  if (is.null(ids)) return(column_labels)
  j <- match(ids, paste0("result_", seq_along(keys)))
  swap <- !is.na(j) & !ids %in% keys
  ids[swap] <- keys[j[swap]]
  names(column_labels) <- ids
  column_labels
}
