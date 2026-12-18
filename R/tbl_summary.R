#' Adapt the ARD grouping information for display-table builders.
#' @noRd
.tlg_groups <- function(data, by) {
  groups <- .ard_group_info(data, by)
  list(
    levels = groups$group_level, index = groups$index,
    n = tabulate(groups$index, nbins = length(groups$group_level))
  )
}

#' Normalize common or per-variable options into a named list.
#' @noRd
.tlg_options <- function(value, variables, arg, global = FALSE) {
  if (!length(value)) {
    return(list())
  }
  if (global && length(value) == 1L && is.null(names(value)) &&
    !is.list(value)) {
    return(stats::setNames(rep(list(value), length(variables)), variables))
  }
  keys <- names(value)
  if (is.null(keys) || anyNA(keys) || any(!nzchar(keys)) ||
    anyDuplicated(keys) || any(!keys %in% variables)) {
    stop(
      sprintf(
        "`%s` must be named by included variables%s.", arg,
        if (global) " or supplied as one common value" else ""
      ),
      call. = FALSE
    )
  }
  as.list(value)
}

.tlg_summary_stats <- list(
  continuous = .ard_continuous_field("name"),
  categorical = c("n", "N", "p")
)

.tlg_summary_default <- c(
  continuous = "{mean} ({sd})",
  categorical = "{n} ({p}%)"
)

#' Identify dates, date-times, and durations.
#' @noRd
.tlg_is_time <- function(x) inherits(x, c("Date", "POSIXt", "difftime"))

#' Resolve the summary type and reject incompatible overrides.
#' @noRd
.tlg_type <- function(x, variable, type) {
  if (.tlg_is_time(x)) {
    stop(
      sprintf(paste(
        "`%s` is a date, time, or duration; convert it to",
        "numeric or character to summarize it."
      ), variable),
      call. = FALSE
    )
  }
  numeric <- is.numeric(x)
  if (is.null(type)) {
    return(if (numeric) "continuous" else "categorical")
  }
  arg <- sprintf("`type` for `%s`", variable)
  if (!.tlg_scalar_text(type) || !type %in% names(.tlg_summary_stats)) {
    stop(sprintf("%s must be \"continuous\" or \"categorical\".", arg),
      call. = FALSE
    )
  }
  if (type == "continuous" && !numeric) {
    stop(sprintf("%s can be \"continuous\" only for a numeric column.", arg),
      call. = FALSE
    )
  }
  type
}

#' Validate the template shape and its statistic placeholders.
#' @noRd
.tlg_check_templates <- function(templates, kind, variable) {
  arg <- sprintf("`statistic` for `%s`", variable)
  one <- kind == "categorical"
  if (!is.character(templates) || !length(templates) ||
    !is.null(dim(templates)) ||
    (one && (length(templates) != 1L || !is.null(names(templates))))) {
    stop(sprintf("%s must be %s.", arg, if (one) {
      "one unnamed string"
    } else {
      "a character vector of templates"
    }), call. = FALSE)
  }
  for (template in templates) {
    keys <- .tlg_parse_template(template, arg)$keys
    .tlg_check_stats(keys[!is.na(keys)], .tlg_summary_stats[[kind]], arg)
  }
}

#' Resolve a display label from an override, attribute, or column name.
#' @noRd
.tlg_label <- function(data, variable, labels) {
  out <- labels[[variable]]
  if (is.null(out)) out <- attr(data[[variable]], "label", exact = TRUE)
  if (is.null(out)) out <- variable
  if (!.tlg_scalar_text(out)) {
    stop(sprintf("The label for `%s` must be one string.", variable),
      call. = FALSE
    )
  }
  out
}

#' Build default treatment headers, counts, and display alignments.
#' @noRd
.tlg_meta <- function(groups) {
  ids <- paste0("stat_", seq_along(groups$levels))
  headers <- c(
    label = "Characteristic",
    stats::setNames(sprintf(
      "%s\n(N = %d)", groups$levels,
      groups$n
    ), ids)
  )
  list(
    headers = headers, Ns = stats::setNames(groups$n, ids),
    alignments = stats::setNames(
      c("l", rep("c", length(ids))),
      names(headers)
    ),
    spanners = list(), footnotes = character()
  )
}

# A category in a group with no evaluable records displays as "0", not
# "0 (NA%)"; the ARD keeps p = NA. Continuous statistics render normally, so
# an undefined mean in an empty group shows as NA rather than 0.
#' Render one statistic cell from the matching group and context.
#' @noRd
.tlg_cell <- function(ard, group, context, template, digits,
                      continuous = FALSE) {
  use <- ard$group_level == group & ard$context == context
  values <- stats::setNames(ard$stat_value[use], ard$stat_name[use])
  if (!continuous && identical(unname(values["N"]), 0)) {
    return("0")
  }
  .tlg_render_template(template, values, ard$fmt_fn[use], digits)
}

#' Use supplied row labels or derive them from statistic labels.
#' @noRd
.tlg_row_labels <- function(templates, ard) {
  out <- names(templates)
  if (is.null(out)) out <- character(length(templates))
  derive <- is.na(out) | !nzchar(out)
  out[derive] <- vapply(templates[derive], function(template) {
    parsed <- .tlg_parse_template(template)
    keys <- parsed$keys[!is.na(parsed$keys)]
    .tlg_fill_template(parsed, ard$stat_label[match(keys, ard$stat_name)])
  }, character(1), USE.NAMES = FALSE)
  out
}

#' Compute the numeric results for one summary variable.
#' @noRd
.tlg_summary_ard <- function(data, by, groups, state, variable) {
  continuous <- state$continuous[[variable]]
  label <- state$labels[[variable]]
  ard <- if (continuous) {
    ard_continuous(data, by, variable)
  } else {
    ard_categorical(data, by, variable)
  }
  ard$variable_label <- rep(label, nrow(ard))

  if (!continuous) {
    # A factor can carry NA as a level; such records are missing too.
    n_miss <- tabulate(groups$index[is.na(as.character(data[[variable]]))],
      nbins = length(groups$levels)
    )
    group_var <- if (is.null(by)) NA_character_ else by
    miss <- Map(function(name, value) {
      stat <- .ard_stat_meta(name)
      .ard_row(
        group_var, groups$levels, variable, label, "variable",
        stat$name, stat$label, value, stat$fmt_fn
      )
    }, c("n_miss", "p_miss"), list(n_miss, .ard_pct(n_miss, groups$n)))
    ard <- do.call(rbind, c(list(ard), unname(miss)))
  }
  ard
}

#' Render one summary variable from checked numeric results.
#' @noRd
.tlg_summary_variable <- function(ard, groups, state, variable, categories) {
  label <- state$labels[[variable]]
  templates <- state$statistic[[variable]]
  missing <- state$show_missing[[variable]]
  if (state$continuous[[variable]]) {
    contexts <- rep("variable", length(templates))
    stacked <- length(templates) > 1L || !is.null(names(templates))
    levels <- if (stacked) .tlg_row_labels(templates, ard) else character()
  } else {
    levels <- contexts <- categories
    templates <- rep(templates, length(levels))
    stacked <- TRUE
  }
  body <- data.frame(
    variable = variable,
    row_type = c("label", rep("level", length(levels)), if (missing) "missing"),
    label = c(label, levels, if (missing) "Missing"),
    stringsAsFactors = FALSE
  )

  for (j in seq_along(groups$levels)) {
    cells <- vapply(seq_along(contexts), function(i) {
      .tlg_cell(
        ard, groups$levels[[j]], contexts[[i]], templates[[i]],
        state$digits[[variable]], state$continuous[[variable]]
      )
    }, character(1))
    miss <- if (missing) as.character(ard$stat_value[
      ard$group_level == groups$levels[[j]] & ard$stat_name == "n_miss"
    ])
    body[[paste0("stat_", j)]] <- c(if (stacked) "", cells, miss)
  }
  body
}

#' Compute summary results using explicit arm and category order.
#' @noRd
.tlg_summary_compute <- function(data, by, state) {
  indexed <- .tlg_groups(data, by)
  pieces <- lapply(stats::setNames(state$include, state$include), function(v) {
    .tlg_summary_ard(data, by, indexed, state, v)
  })
  categories <- lapply(names(pieces), function(v) {
    if (state$continuous[[v]]) return(character())
    ard <- pieces[[v]]
    unique(ard$context[ard$stat_name == "n"])
  })
  list(ard = do.call(rbind, unname(pieces)), groups = indexed[c("levels", "n")],
    categories = stats::setNames(categories, names(pieces)))
}

#' Render summary rows using selected variables and supplied display options.
#' @noRd
.tlg_summary_render <- function(ard, groups, state, categories) {
  do.call(rbind, lapply(state$include, function(v) {
    .tlg_summary_variable(ard[ard$variable == v, , drop = FALSE],
      groups, state, v, categories[[v]])
  }))
}

#' Display a clinical summary table
#'
#' Format the results of \code{\link{ard_summary}()} as a clinical table.
#' No statistics are computed: the table is laid out from the design rows
#' stored in the ARD (group order and N, variable order, labels and types,
#' category order, test descriptions and difference methods) and every
#' displayed value comes from the ARD.
#'
#' @param ard A data frame returned by \code{\link{ard_summary}()}, possibly
#'   saved and reloaded. Its design and result rows must be complete: a
#'   missing or unexpected result, or a data frame without summary design
#'   rows (such as raw data), is an error.
#' @param include Variables to display, in the desired order. Defaults to
#'   all variables in the ARD.
#' @param label Labels named by variable. They override the labels stored
#'   in the ARD in the display only.
#' @param statistic One template for every variable, or templates named by
#'   variable. \code{NULL} uses the default templates; an explicitly supplied
#'   empty value is invalid. Statistics are placeholders in braces, for example
#'   \code{"{median} ({q25}, {q75})"}; write \code{\{\{} and \code{\}\}}
#'   for literal braces. A continuous variable can take a character vector
#'   of templates to show one row per template, labelled by its name or,
#'   if unnamed, by the template with statistic labels substituted (for
#'   example \code{"Mean (SD)"}). See Details for the available statistics.
#' @param digits Decimal places: one value for every variable, or values
#'   named by variable. A single number sets every non-count statistic.
#'   A vector named by statistic sets only those statistics, including
#'   counts, for example \code{list(age = c(mean = 1, sd = 2))}. By
#'   default, counts (\code{N}, \code{n}, \code{n_miss}) use zero decimal
#'   places and other statistics one.
#' @param missing Display missing-count rows when present (\code{"ifany"}),
#'   for every variable (\code{"always"}), or never (\code{"no"}).
#' @param overall,p,n,difference Whether to show the pooled column, the
#'   test column, the pooled non-missing count column, and the treatment
#'   difference columns. When \code{NULL}, a column is shown if its results
#'   are in the ARD; requesting a column whose results were not computed is
#'   an error.
#' @param overall_last Place the overall column after the group columns
#'   instead of before them. Requires showing the overall column.
#' @param pvalue_fun Optional function to format p-values for display. The
#'   default displays three decimal places, \code{<0.001} below 0.001, and
#'   \code{>0.999} above 0.999.
#' @param difference_digits Decimal places for treatment differences: one
#'   nonnegative whole number, or a vector named by \code{estimate},
#'   \code{conf.low}, and \code{conf.high}. Defaults to one decimal place.
#'   Requires showing the differences.
#' @details Continuous variables default to one row, \code{"{mean} ({sd})"},
#' on the variable's label row; supply several templates for stacked rows such
#' as \code{c("{n}", "{mean} ({sd})", "{median} ({q25}, {q75})")}. Their
#' templates can use \code{N} (records in the group), \code{n} (non-missing),
#' \code{n_miss}, \code{p_miss}, \code{mean}, \code{sd}, \code{mean_ci_low}
#' and \code{mean_ci_high} (95\% t-interval), \code{median},
#' \code{q25}, \code{q75}, \code{iqr}, \code{min}, \code{max}, \code{cv}
#' (coefficient of variation, \%), and \code{geo_mean} (geometric mean).
#' Quartiles use \code{\link[stats]{quantile}} type 2, as in
#' \code{\link{ard_continuous}}. Confidence limits are \code{NA} for zero
#' standard error or essentially constant data.
#'
#' Categorical variables default to \code{"{n} ({p}\%)"}, one row per level.
#' Their templates can use \code{n}, \code{N} (the denominator), and \code{p}.
#' The denominator for each variable is the number of its non-missing
#' responses in the column, which can be smaller than the header \code{N}
#' (all records in that column). A category in a group with no evaluable
#' records displays as \code{"0"}.
#'
#' Statistics are rounded half away from zero on their decimal value, so
#' 2.675 to two places is \code{"2.68"} and 58.5 to none is \code{"59"}. This
#' differs from \code{\link{sprintf}} and \code{\link{round}}. Unavailable
#' statistics display as \code{NA}. The ARD keeps unrounded values.
#' Displayed missing rows show the count, not the percentage.
#'
#' Columns are, in order: \code{label}, the non-missing count \code{n}, the
#' overall column \code{stat_0} (unless \code{overall_last = TRUE}), the
#' group columns \code{stat_j}, \code{stat_0} when last, the test column
#' \code{p.value}, and one difference column \code{diff_j} per non-reference
#' group \code{j}. Each p-value cell ends with a marker such as \code{[2]}
#' pointing at the footnote \code{"[2] <test>"} built from the test
#' description stored in the ARD; \code{\link{tbl_stack}()} renumbers
#' markers when it merges footnotes. Difference cells read
#' \code{"estimate (conf.low, conf.high)"}, or \code{"NE"} when not
#' estimable, and plain footnotes name the methods used.
#'
#' The \code{ard} of the returned table holds the result rows for the
#' displayed variables and columns, in display-column order, without the
#' design rows; display it again with \code{tbl_summary()} by keeping the
#' ARD from \code{ard_summary()}.
#' @returns A \code{\linkS4class{tinyard}} object.
#' @examples
#' ard <- ard_summary(adsl, by = "TRT01A", include = c("AGE", "SEX"),
#'   overall = TRUE, p = TRUE)
#' ard |> tbl_summary()
#'
#' # Hide computed columns and change the display without recomputing.
#' tbl_summary(ard, include = "AGE", p = FALSE, overall_last = TRUE,
#'   statistic = "{median} ({q25}, {q75})")
#'
#' # Stacked statistics for one variable and no missing rows in the display;
#' # missingness remains in the ARD.
#' bmi <- ard_summary(adsl, by = "TRT01A", include = "BMIBL") |>
#'   tbl_summary(missing = "no",
#'     statistic = list(BMIBL = c("{n}", "{mean} ({sd})",
#'       Range = "{min}, {max}"
#'     ))
#'   )
#' bmi$table_body
#' subset(bmi$ard, stat_name %in% c("n_miss", "p_miss"),
#'   select = c(group_level, stat_name, stat_value)
#' )
#' @seealso \code{\link{ard_summary}}, \code{\link{modify_header}},
#'   \code{\link{tbl_stack}}
#' @export
tbl_summary <- function(ard, include = NULL, label = NULL, statistic = NULL,
                        digits = NULL, missing = c("ifany", "always", "no"),
                        overall = NULL, overall_last = FALSE, p = NULL,
                        pvalue_fun = NULL, n = NULL, difference = NULL,
                        difference_digits = NULL) {
  if (is.data.frame(ard)) ard <- .ard_restore_types(ard)
  spec <- .tlg_summary_spec(ard)
  if (is.null(include)) include <- spec$variables
  if (!.tlg_text_vector(include) || !length(include) ||
    anyDuplicated(include) || any(!include %in% spec$variables)) {
    .ard_stop("`include` must name distinct variables in the ARD.")
  }
  include <- unname(include)
  labels <- .tlg_options(label, include, "label")
  labels <- vapply(stats::setNames(include, include), function(v) {
    text <- labels[[v]]
    if (is.null(text)) return(spec$labels[[v]])
    if (!.tlg_scalar_text(text)) .ard_stop("The label for `%s` must be one string.", v)
    text
  }, character(1))
  state <- list(kind = "summary", include = include, labels = labels,
    continuous = spec$continuous[include])
  display <- .tlg_summary_display(state, statistic, digits)
  missing <- match.arg(missing)
  overall <- .tlg_analysis_column(overall, spec$overall, "overall")
  .tlg_flag(overall_last, "overall_last")
  if (overall_last && !overall) {
    .ard_stop("`overall_last` requires showing the overall column.")
  }
  p <- .tlg_analysis_column(p, !is.null(spec$tests), "p")
  n <- .tlg_analysis_column(n, spec$nonmissing, "n")
  difference <- .tlg_analysis_column(difference, !is.null(spec$contrasts),
    "difference")
  if (!difference && !is.null(difference_digits)) {
    .ard_stop("`difference_digits` requires showing treatment differences.")
  }
  if (p) pvalue_fun <- .tlg_check_pvalue_fun(pvalue_fun)

  by <- if (is.null(spec$by)) NA_character_ else spec$by
  groups <- spec$groups
  categories <- spec$categories
  render <- c(state, display)
  results <- .tlg_analysis_rows(ard,
    .tlg_summary_keys(by, groups$levels, state, categories))
  misses <- results[results$stat_name == "n_miss", , drop = FALSE]
  render$show_missing <- stats::setNames(
    missing == "always" | (missing == "ifany" &
      include %in% misses$variable[misses$stat_value > 0]),
    include
  )
  body <- .tlg_summary_render(results, groups, render, categories)
  out <- .new_tinyard(body, results, .tlg_meta(groups), state)
  if (overall) {
    pooled <- .tlg_analysis_rows(ard,
      .tlg_summary_keys(NA_character_, "Overall", state, categories))
    pooled_body <- .tlg_summary_render(pooled, list(levels = "Overall"),
      render, categories)
    out <- .tlg_summary_add_overall(out, pooled_body$stat_1, pooled,
      sum(groups$n), last = overall_last, col_label = "Overall\n(N = {N})")
  }
  if (p) {
    keys <- do.call(rbind, lapply(include, function(v) {
      .tlg_analysis_keys(by, NA_character_, v, "test", spec$test_stats[[v]])
    }))
    tests <- .tlg_analysis_rows(ard, keys)
    out <- .tlg_summary_add_p(out, tests, spec$tests[include], pvalue_fun)
  }
  if (n) {
    counts <- .tlg_analysis_rows(ard,
      .tlg_analysis_keys(NA_character_, "Overall", include,
        rep("variable", length(include)), rep("n_nonmiss", length(include))))
    out <- .tlg_summary_add_n(out, counts)
  }
  if (difference) {
    computed <- spec$contrasts
    computed$ard <- ard
    out <- .tlg_render_difference(out, computed, difference_digits)
  }
  out
}

#' Resolve eligible records, summary variables, labels, and types.
#' @noRd
.tlg_summary_input <- function(data, by, include, label, type) {
  if (!is.data.frame(data) || anyDuplicated(names(data))) {
    stop("`data` must be a data.frame with unique column names.",
      call. = FALSE
    )
  }
  groups <- .tlg_groups(data, by)
  if (!length(groups$levels)) {
    stop("`by` has no non-missing treatment groups.", call. = FALSE)
  }
  columns <- setdiff(names(data), by)
  # ADaM datasets carry dates; summarize them only when explicitly included.
  if (is.null(include)) {
    include <- columns[!vapply(data[columns], .tlg_is_time, logical(1))]
  }
  if (!is.character(include) || !length(include) || anyNA(include) ||
    anyDuplicated(include) || any(!include %in% columns)) {
    stop("`include` must name one or more distinct non-grouping columns.",
      call. = FALSE
    )
  }
  include <- stats::setNames(unname(include), include)
  for (variable in include) .ard_column(data, variable, "include")
  labels <- .tlg_options(label, include, "label")
  labels <- vapply(include, .tlg_label, character(1),
    data = data,
    labels = labels
  )
  data <- data[!is.na(groups$index), , drop = FALSE]

  type <- .tlg_options(type, include, "type", global = TRUE)
  continuous <- vapply(include, function(v) {
    .tlg_type(data[[v]], v, type[[v]]) == "continuous"
  }, logical(1))
  list(data = data, by = by, include = unname(include),
    continuous = continuous, labels = labels)
}

#' Resolve and validate summary formatting options.
#' @noRd
.tlg_summary_display <- function(state, statistic, digits) {
  include <- state$include
  if (!is.null(statistic) && !length(statistic)) {
    stop("`statistic` must be `NULL` or a non-empty value.", call. = FALSE)
  }
  statistic <- .tlg_options(statistic, include, "statistic", global = TRUE)
  digits <- .tlg_options(digits, include, "digits", global = TRUE)
  for (variable in include) {
    kind <- if (state$continuous[[variable]]) "continuous" else "categorical"
    if (is.null(statistic[[variable]])) {
      statistic[[variable]] <- .tlg_summary_default[[kind]]
    }
    .tlg_check_templates(statistic[[variable]], kind, variable)
    arg <- sprintf("`digits` for `%s`", variable)
    .tlg_check_digits(digits[[variable]], arg)
    .tlg_check_stats(
      names(digits[[variable]]), .tlg_summary_stats[[kind]],
      arg
    )
  }

  list(statistic = statistic[include], digits = digits)
}
