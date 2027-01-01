#' Summarize subject disposition
#'
#' @param data The intended analysis population, with one row per subject.
#'   Select the population upstream; no population flag is applied implicitly.
#' @param by Optional character vector of grouping columns. Multiple columns
#'   define joint groups. Missing group values are an error.
#' @param strata Optional character vector of subject-level stratification
#'   columns. Missing values form their own stratum.
#' @param subject Column containing a unique, non-missing subject identifier.
#' @param status Column containing the study or treatment status selected by
#'   the caller. Character and factor values are supported.
#' @param reason Optional column containing reasons for the statuses named
#'   in `reason_for`.
#' @param reason_for Character vector of status values for which reasons
#'   apply. Supply it with `reason`; neither is inferred.
#' @param flags Optional character vector of Y/N population-flag column names.
#'   Names of the vector supply display labels; unnamed entries use the
#'   column names. Missing flags get separate missing-count rows.
#' @param overall Add a pooled column. Requires `by`.
#' @details
#' Each status and flag percentage uses the number of input subjects in its
#' group and stratum. Each reason percentage uses the number with its
#' selected status, including subjects with a missing reason. The actual
#' denominator is stored as `N` for every result. An empty denominator gives
#' a missing percentage. Reasons on subjects outside the selected status are
#' not counted.
#'
#' Missing, empty, and whitespace-only statuses, reasons, and flags are
#' reported as missing, not treated as "No". The literal category
#' `"(Missing)"` is reserved for missing values. Factor levels determine
#' category order, including unobserved levels; other categories are sorted.
#' Population flags accept only `"Y"`, `"N"`, or missing values. Status and
#' reason meanings, treatment assignment, and population eligibility must be
#' specified by the caller; no clinical rules are inferred.
#' @returns A flat numeric ARD with group, stratum and row-order design rows.
#'   Each disposition row has `n`, `N`, and `p` statistics. Row identifiers
#'   are opaque; their display labels are stored in the design rows.
#' @examples
#' randomized <- subset(adsl, RANDFL == "Y")
#' ard_disposition(randomized, by = "TRT01P", subject = "USUBJID",
#'   status = "EOSSTT", reason = "DCSREAS", reason_for = "DISCONTINUED",
#'   flags = c("Safety population" = "SAFFL"), overall = TRUE) |>
#'   tbl_disposition()
#' @seealso [tbl_disposition()], [compare_ard()]
#' @md
#' @export
ard_disposition <- function(data, by = NULL, strata = NULL, subject, status,
                            reason = NULL, reason_for = NULL, flags = NULL,
                            overall = FALSE) {
  .ard_check_data(data)
  .tlg_flag(overall, "overall")
  if (!nrow(data)) .ard_stop("`data` must contain at least one subject.")
  if (overall && is.null(by)) .ard_stop("`overall` requires `by`.")
  ids <- .ard_column(data, subject, "subject")
  if (anyNA(ids) || any(!nzchar(trimws(as.character(ids)))) ||
    anyDuplicated(as.character(ids))) {
    .ard_stop("`data` must have one non-missing, unique row per subject.")
  }
  if (!is.null(by) && (!.tlg_text_vector(by) || !length(by) ||
    any(!nzchar(by)) || anyDuplicated(by) || !all(by %in% names(data)))) {
    .ard_stop("`by` must name distinct columns in `data`.")
  }
  if (!is.null(strata) && (!.tlg_text_vector(strata) || !length(strata) ||
    any(!nzchar(strata)) || anyDuplicated(strata) ||
    !all(strata %in% names(data)) || any(strata %in% by))) {
    .ard_stop("`strata` must name distinct columns in `data`, separate from `by`.")
  }
  if (xor(is.null(reason), is.null(reason_for))) {
    .ard_stop("Supply both `reason` and `reason_for`, or neither.")
  }
  if (!is.null(flags)) {
    if (!.tlg_text_vector(flags) || !length(flags) || any(!nzchar(flags)) ||
      anyDuplicated(flags) || !all(flags %in% names(data))) {
      .ard_stop("`flags` must name distinct columns in `data`.")
    }
    labels <- names(flags)
    if (is.null(labels)) labels <- rep("", length(flags))
    if (anyNA(labels)) .ard_stop("`flags` labels cannot be missing.")
    labels[!nzchar(labels)] <- flags[!nzchar(labels)]
    if (anyDuplicated(labels)) .ard_stop("`flags` labels must be distinct.")
    names(flags) <- labels
  }
  roles <- c(subject, status, reason, unname(flags), by, strata)
  if (anyDuplicated(roles)) {
    .ard_stop("Subject, status, reason, flags, by, and strata must name different columns.")
  }
  text <- function(column, arg) {
    x <- .ard_column(data, column, arg)
    if (!is.character(x) && !is.factor(x)) {
      .ard_stop("`%s` must name a character or factor column.", arg)
    }
    value <- as.character(x)
    if (any(value == "(Missing)", na.rm = TRUE) ||
      (is.factor(x) && "(Missing)" %in% levels(x))) {
      .ard_stop("`(Missing)` is reserved for missing categories in `%s`.", arg)
    }
    missing <- is.na(value) | !nzchar(trimws(value))
    value[missing] <- "(Missing)"
    list(value = value, levels = c(
      if (is.factor(x)) levels(x)[!is.na(levels(x)) & nzchar(trimws(levels(x)))] else
        sort(unique(value[!missing]), method = "radix"),
      if (any(missing)) "(Missing)"
    ))
  }
  status_data <- text(status, "status")
  if (!is.null(reason_for) && (!.tlg_text_vector(reason_for) ||
    !length(reason_for) || any(!nzchar(trimws(reason_for))) ||
    anyDuplicated(reason_for) || !all(reason_for %in% status_data$levels) ||
    any(reason_for == "(Missing)"))) {
    .ard_stop("`reason_for` must contain distinct, non-missing status values.")
  }
  reason_data <- if (!is.null(reason)) text(reason, "reason")
  flag_data <- lapply(flags, function(column) {
    value <- text(column, "flags")$value
    if (any(!value %in% c("Y", "N", "(Missing)"))) {
      .ard_stop("Flag `%s` must contain Y, N, or missing values.", column)
    }
    value
  })

  rows <- list()
  add <- function(id, label, kind, value, parent = NA_character_) {
    rows[[length(rows) + 1L]] <<- list(
      id = id, label = label, kind = kind, value = value, parent = parent)
  }
  for (i in seq_along(flags)) {
    add(paste0("flag:", .ard_key_part(flags[[i]])), names(flags)[[i]],
      "flag", unname(flags[[i]]))
    if (any(flag_data[[i]] == "(Missing)")) {
      add(paste0("flag_missing:", .ard_key_part(flags[[i]])),
        "Missing", "flag_missing", unname(flags[[i]]))
    }
  }
  for (level in status_data$levels) {
    add(paste0("status:", .ard_key_part(level)), level, "status", level)
    if (!is.null(reason_for) && level %in% reason_for) {
      observed <- unique(reason_data$value[status_data$value == level])
      reasons <- if (is.factor(data[[reason]])) {
        reason_data$levels[reason_data$levels != "(Missing)" |
          "(Missing)" %in% observed]
      } else {
        reason_data$levels[reason_data$levels %in% observed]
      }
      for (value in reasons) {
        add(paste0("reason:", .ard_key_part(level), .ard_key_part(value)),
          value, "reason", value, level)
      }
    }
  }
  joint <- .ard_joint_by(list(data = data), by)
  groups <- .ard_group_info(joint$frames$data, joint$by)
  if (anyNA(groups$index)) .ard_stop("Grouping values cannot be missing.")
  if (overall && length(by) == 1L && "Overall" %in% groups$group_level) {
    .ard_stop("A group named `Overall` cannot be combined with `overall = TRUE`.")
  }
  info <- .ard_strata_tuples(data, strata, by, groups)
  if (!length(info$levels) || !length(groups$group_level)) {
    return(.ard_wire_schema(length(by), length(strata)))
  }
  contexts <- vapply(rows, function(row) paste0("disposition:", row$kind), "")
  variables <- vapply(rows, `[[`, "", "id")
  labels <- vapply(rows, `[[`, "", "label")
  parts <- lapply(seq_along(info$levels), function(s) {
    in_stratum <- info$index %in% s
    group_n <- tabulate(groups$index[in_stratum], length(groups$group_level))
    design <- rbind(
      .ard_design_groups(joint$by, groups$group_level, group_n),
      .ard_design_order(variables, labels, contexts, labels))
    results <- lapply(seq_along(rows), function(i) {
      row <- rows[[i]]
      eligible <- in_stratum
      if (row$kind == "reason") {
        eligible <- eligible & status_data$value == row$parent
        hit <- reason_data$value == row$value
      } else if (row$kind == "status") {
        hit <- status_data$value == row$value
      } else {
        value <- flag_data[[match(row$value, flags)]]
        hit <- value == if (row$kind == "flag") "Y" else "(Missing)"
      }
      n <- tabulate(groups$index[eligible & hit], length(groups$group_level))
      den <- tabulate(groups$index[eligible], length(groups$group_level))
      result <- .ard_count_rows(groups, row$id, row$label, contexts[[i]], n, den)
      if (overall) {
        pool <- list(group_var = NA_character_, group_level = "Overall")
        result <- rbind(result, .ard_count_rows(pool, row$id, row$label,
          contexts[[i]], sum(eligible & hit), sum(eligible)))
      }
      result
    })
    out <- do.call(rbind, c(list(design), results))
    if (!is.null(strata)) {
      out$strata_var <- info$variable
      out$strata_level <- info$levels[[s]]
    }
    out
  })
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out <- .ard_strata_to_wire(out, joint, length(by), info)
  if (!is.null(strata)) out <- .ard_wire_strata_order(out)
  out
}
