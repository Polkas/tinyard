#' Compute a reusable safety analysis
#'
#' Compute adverse-event incidence or laboratory shift counts once. Save
#' the analysis with [saveRDS()] to rebuild the table with
#' [tbl_from_analysis()] without access to the event, laboratory or
#' population records. Use the same numeric ARD for independent QC or plots.
#'
#' @inheritParams tbl_ae
#' @return A versioned analysis object of S3 class `tinyard_analysis` (a
#'   list; its `print()` method shows a compact summary) with an unrounded
#'   `ard` data frame.
#'   The object also contains group and safety row descriptors used to
#'   rebuild the table. No input records are retained. Review small counts
#'   and labels before sharing the artifact or its outputs.
#' @details The analysis follows the population, denominator and ordering
#'   rules of [tbl_ae()] or [tbl_lab_shift()]. The adverse-event arguments are
#'   ordered as `data`, `population`, `by`, `subject`, `soc`, and `pt`, matching
#'   [analyze_lab_shift()]. Prefer named arguments for safety analyses so the
#'   population and subject identifiers are unambiguous. For adverse events,
#'   filter `data` to treatment-emergent records before calling this function.
#' @examples
#' saf <- adsl[adsl$SAFFL == "Y", ]
#' events <- analyze_ae(adae, population = saf, by = "TRT01A",
#'   subject = "USUBJID", soc = "AEBODSYS", pt = "AEDECOD"
#' )
#' tbl_from_analysis(events)
#' subset(events$ard, context == "ae:any" & stat_name == "p")
#'
#' shifts <- analyze_lab_shift(adlb[adlb$AVISITN > 0, ], saf,
#'   by = "TRT01A", subject = "USUBJID", parameter = "PARAMCD",
#'   baseline = "BNRIND", post_baseline = "ANRIND",
#'   categories = c("LOW", "NORMAL", "HIGH"), post_rule = "max"
#' )
#' head(tbl_from_analysis(shifts)$table_body)
#' @seealso [tbl_from_analysis()], [compare_ard()]
#' @rdname analyze_safety
#' @md
#' @export
analyze_ae <- function(data, population, by = NULL, subject, soc, pt,
                       sort = c("levels", "frequency"), grade = NULL) {
  # Retain the old positional mapping for internal callers such as tbl_ae(),
  # whose released public signature is unchanged.
  if (is.data.frame(pt)) {
    old_by <- population
    old_subject <- by
    old_soc <- subject
    old_pt <- soc
    population <- pt
    by <- old_by
    subject <- old_subject
    soc <- old_soc
    pt <- old_pt
  }
  built <- .ard_ae(data, by, subject, soc, pt, population,
    match.arg(sort), grade)
  .tlg_safety_analysis("ae", built, by)
}

#' @rdname analyze_safety
#' @export
analyze_lab_shift <- function(data, population, by = NULL, subject, parameter,
                              baseline, post_baseline, breaks = NULL,
                              categories, post_rule = NULL) {
  built <- .ard_lab_shift(data, population, by, subject, parameter, baseline,
    post_baseline, breaks, categories, post_rule)
  .tlg_safety_analysis("lab_shift", built, by, parameter)
}

#' Keep reportable descriptors and arm totals, not safety records.
#' @noRd
.tlg_safety_analysis <- function(kind, built, by, parameter = NULL) {
  if (!length(built$groups$levels)) {
    .ard_stop("The safety population has no treatment groups.")
  }
  .tlg_new_analysis(kind, built$ard, by, built$groups,
    list(rows = built$rows, parameter = parameter))
}

#' Validate required safety keys and restore the canonical safety ARD order.
#' @noRd
.tlg_safety_analysis_table <- function(analysis) {
  groups <- analysis$groups
  rows <- analysis$rows
  ae <- identical(analysis$kind, "ae")
  roles <- if (ae) c("any", "soc", "pt", "grade") else "shift"
  fields <- c("variable", "context", "label", "row_type")
  if (!is.data.frame(rows) || !all(fields %in% names(rows)) ||
    !all(vapply(rows[fields], .tlg_text_vector, logical(1))) ||
    !all(rows$row_type %in% roles) ||
    anyDuplicated(rows[c("variable", "context")]) ||
    (ae && (!length(rows$row_type) || !identical(rows$row_type[[1L]], "any"))) ||
    (!ae && !.tlg_scalar_text(analysis$parameter))) {
    .ard_stop("Invalid safety analysis row metadata.")
  }
  by <- if (is.null(analysis$by)) NA_character_ else analysis$by
  grid <- expand.grid(stat = c("n", "p", "N"), arm = groups$levels,
    row = seq_len(nrow(rows)), KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  required <- .tlg_analysis_keys(by, grid$arm, rows$variable[grid$row],
    rows$context[grid$row], grid$stat)
  ard <- .tlg_analysis_rows(analysis$ard, required)
  if (nrow(analysis$ard) != nrow(ard)) {
    .ard_stop("Safety analysis contains unexpected result keys.")
  }
  denominators <- ard[ard$stat_name == "N", , drop = FALSE]
  n <- groups$n[match(denominators$group_level, groups$levels)]
  if (anyNA(denominators$stat_value) || any(denominators$stat_value != n)) {
    .ard_stop("Safety analysis denominators do not match the group totals.")
  }
  display <- if (ae) .tlg_ae_display_rows(rows) else {
    .tlg_lab_display_rows(rows, analysis$parameter)
  }
  .tlg_safety_table(ard, display, groups, analysis$kind)
}
