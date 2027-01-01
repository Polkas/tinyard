#' Count records, missing responses, and selected values
#'
#' These summaries count records, not distinct subjects. Subset the input
#' to the intended analysis population before calling them.
#'
#' @param data A data frame with one row per record to count.
#' @param by Optional grouping column names. Multiple columns define joint
#'   groups; records missing a grouping value are excluded. Declared factor
#'   and logical groups can be retained even when empty.
#' @param strata Optional distinct stratum column names, separate from `by`.
#'   Only tuples observed among eligible records are analysed, including
#'   tuples with missing stratum values.
#' @param variables Character vector of distinct response column names.
#' @param value Required non-missing atomic scalar to count, shared by all
#'   `variables`. Matching uses [match()] and does not require both flag
#'   levels to be present. The result `context` is the text of `value`,
#'   using locale-independent, lossless text for real numbers. For
#'   `POSIXct` timestamps the context is `posix:` followed by the exact
#'   seconds since the Unix epoch, independent of time zone.
#' @param denominators Optional externally supplied record denominators for
#'   `ard_tabulate_value()`. Supply one row per variable, group and observed
#'   stratum, keyed by `variable` and the exact numbered group and stratum
#'   pairs in the ARD. Numeric `N` must be a finite nonnegative whole number
#'   at least as large as the number of non-missing responses in that cell,
#'   including responses other than `value`. To use all eligible records
#'   from a separately defined denominator population, take the `N` rows
#'   from `ard_total_n()`, rename `stat_value` to `N` and set `variable`
#'   to the response column name, repeating those rows for each response
#'   that uses this population.
#' @param missing Whether to include the variable-level missingness results
#'   from `ard_missing()` alongside the selected value.
#'
#' @details
#' - `ard_total_n()` gives `N`, the number of eligible records, with
#'   `variable = "population"` and `context = "variable"`.
#' - `ard_missing()` gives `n_miss`, `p_miss`, `n_nonmiss`, `p_nonmiss`,
#'   and `N_obs` with `context = "variable"`. `N_obs` is the denominator
#'   for both percentages: all eligible records in that group and stratum,
#'   not just non-missing responses. Both `NA` and `NaN`
#'   (and `NA` encoded as a factor level) count as missing.
#' - `ard_tabulate_value()` gives `n`, `p`, and `N` for the selected value
#'   only. By default `N` counts non-missing responses in the same group
#'   and stratum. A value that never occurs still produces zero counts.
#'   External denominators only affect the selected-value percentage and
#'   its `N`; they do not include additional records in the missingness
#'   calculation.
#'
#' Counts of zero are valid. Percentages are unrounded, on the 0 to 100
#' scale, and are `NA` when their denominator is zero.
#'
#' @returns A numeric ARD data frame with the applicable numbered group and
#'   stratum selector pairs. Use [tbl_from_ard()] with the indicated
#'   variable, context and statistic IDs to display these results. For
#'   stratified results, include the exact stratum pairs in `rows`. For
#'   standard summary tables, [ard_summary()] already includes missingness;
#'   [tbl_summary()] displays missing counts via its `missing` argument.
#' @examples
#' dat <- data.frame(arm = c("A", "A", "B"), flag = c("Y", NA, "N"))
#' total <- ard_total_n(dat, by = "arm")
#' tbl_from_ard(total, by = "arm", rows = data.frame(
#'   variable = "population", label = "Total records", template = "{N}"
#' ))
#' tbl_from_ard(ard_missing(dat, "arm", variables = "flag"), by = "arm",
#'   rows = data.frame(variable = "flag", label = "Missing flag",
#'     template = "{n_miss} ({p_miss}%)"))
#' tbl_from_ard(ard_tabulate_value(dat, "arm", variables = "flag", value = "Y"),
#'   by = "arm", rows = data.frame(variable = "flag", context = "Y",
#'     label = "Flagged", template = "{n} / {N} ({p}%)"))
#' @seealso [ard_categorical()], [ard_continuous()]
#' @name ard_counts
#' @md
NULL

#' @rdname ard_counts
#' @export
ard_total_n <- function(data, by = NULL, strata = NULL) {
  .ard_check_data(data)
  layout <- .ard_count_layout(data, by, strata)
  n <- layout$total
  out <- if (length(n)) {
    .ard_row(layout$groups$group_var, rep_len(layout$groups$group_level, length(n)),
      "population", "Population", "variable", "N", "Total N", n, "integer",
      layout$info$variable, layout$strata_level)
  } else {
    .ard_schema()
  }
  .ard_count_wire(out, layout, by)
}

#' @rdname ard_counts
#' @export
ard_missing <- function(data, by = NULL, strata = NULL, variables) {
  variables <- .ard_variables(data, variables)
  layout <- .ard_count_layout(data, by, strata)
  out <- .ard_variable_missing(data, variables, layout)
  .ard_count_wire(out, layout, by)
}

#' @rdname ard_counts
#' @export
ard_tabulate_value <- function(data, by = NULL, strata = NULL, variables,
                               value, denominators = NULL, missing = FALSE) {
  variables <- .ard_variables(data, variables)
  .tlg_flag(missing, "missing")
  if (!is.atomic(value) || length(value) != 1L || !is.null(dim(value)) ||
    .ard_response_missing(value)) {
    .ard_stop("`value` must be one non-missing atomic scalar.")
  }
  layout <- .ard_count_layout(data, by, strata)
  groups <- layout$groups
  info <- layout$info
  supplied_N <- .ard_supplied_N(denominators, groups, info, variables, layout$joint, by)
  context <- if (inherits(value, "POSIXct")) {
    paste0("posix:", .ard_csv_number(as.numeric(value)))
  } else if (is.double(value) && !is.object(value)) {
    .ard_csv_number(value)
  } else {
    as.character(value)
  }
  n_cells <- length(layout$total)
  pieces <- lapply(seq_along(variables), function(i) {
    variable <- variables[[i]]
    x <- .ard_column(data, variable, "variables")
    miss <- .ard_response_missing(x)
    observed <- layout$total - .ard_record_tally(groups, info, which(miss))
    n <- .ard_record_tally(groups, info, which(!miss & match(x, value, 0L) == 1L))
    N <- if (is.null(supplied_N)) observed else {
      cell_N <- supplied_N[(i - 1L) * n_cells + seq_len(n_cells)]
      .ard_check_denominator_min(cell_N, observed, variable)
      cell_N
    }
    rows <- .ard_count_rows(groups, variable, variable, context, n, N,
      strata_var = info$variable, strata_level = layout$strata_level)
    if (missing) {
      rows <- rbind(rows, .ard_missing_count_rows(variable, layout,
        layout$total - observed))
    }
    rows
  })
  .ard_count_wire(do.call(rbind, c(list(.ard_schema()), pieces)), layout, by)
}

.ard_count_layout <- function(data, by, strata,
                              joint = .ard_joint_by(list(data = data), by),
                              groups = .ard_group_info(joint$frames$data, joint$by),
                              info = .ard_strata_tuples(data, strata, by, groups)) {
  list(joint = joint, groups = groups, info = info,
    total = .ard_record_tally(groups, info),
    strata_level = rep(info$levels, each = length(groups$group_level)))
}

.ard_record_tally <- function(groups, info, use = seq_along(groups$index)) {
  as.vector(.ard_crosstab(groups$index[use], length(groups$group_level),
    info$index[use], length(info$levels)))
}

.ard_count_wire <- function(out, layout, by) {
  .ard_wire_strata_order(.ard_strata_to_wire(out, layout$joint, length(by),
    layout$info))
}

.ard_response_missing <- function(x) {
  if (is.factor(x)) is.na(as.character(x)) else is.na(x)
}

.ard_missing_count_rows <- function(variable, layout, n) {
  if (!length(n)) return(.ard_schema())
  total <- layout$total
  present <- total - n
  .ard_row(
    layout$groups$group_var,
    rep(rep_len(layout$groups$group_level, length(n)), each = 5L),
    variable, variable, "variable",
    c("n_miss", "p_miss", "n_nonmiss", "p_nonmiss", "N_obs"),
    c(.ard_stat_meta("n_miss")$label, .ard_stat_meta("p_miss")$label,
      "Non-missing n", "Non-missing (%)", "Records"),
    rbind(n, .ard_pct(n, total), present, .ard_pct(present, total), total),
    c("integer", "percent", "integer", "percent", "integer"),
    strata_var = rep(rep_len(layout$info$variable, length(n)), each = 5L),
    strata_level = rep(layout$strata_level, each = 5L)
  )
}

.ard_variable_missing <- function(data, variables, layout) {
  pieces <- lapply(variables, function(variable) {
    x <- .ard_column(data, variable, "variables")
    n <- .ard_record_tally(layout$groups, layout$info,
      which(.ard_response_missing(x)))
    .ard_missing_count_rows(variable, layout, n)
  })
  do.call(rbind, c(list(.ard_schema()), pieces))
}
