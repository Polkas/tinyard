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
    n_miss <- tabulate(groups$index[is.na(data[[variable]])],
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

#' Compute or render a summary using explicit arm and category order.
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

#' Combine per-variable summaries into table and ARD components.
#' @noRd
.tlg_summary_parts <- function(data, by, state) {
  result <- .tlg_summary_compute(data, by, state)
  list(
    body = .tlg_summary_render(result$ard, result$groups, state,
      result$categories),
    ard = result$ard,
    meta = .tlg_meta(result$groups)
  )
}

#' Build a clinical summary table
#'
#' Summarize continuous and categorical variables in a clinical table,
#' optionally stratified by treatment group.
#'
#' @param data A data frame of observations.
#' @param by Optional name of the column defining the groups. Observations
#'   with missing group values are excluded, including from overall
#'   summaries, non-missing counts, and hypothesis tests.
#' @param include Character vector of columns to summarize. \code{NULL}
#'   includes all columns except the grouping column and date or time
#'   columns, such as ADaM \code{TRTSDT}.
#' @param label Labels named by variable. Unspecified labels fall back to
#'   the column's \code{label} attribute and then its name.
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
#'   This does not change the missingness statistics in the returned ARD.
#' @param type \code{"continuous"} or \code{"categorical"}: one value for
#'   every variable, or values named by variable. By default, numeric
#'   columns are continuous and all other columns categorical. Only numeric
#'   columns can be continuous. Date, date-time, and \code{difftime}
#'   columns are rejected; convert them to numbers or text first.
#' @details Continuous variables default to one row, \code{"{mean} ({sd})"}, on the
#' variable's label row; supply several templates for stacked rows such as
#' \code{c("{n}", "{mean} ({sd})", "{median} ({q25}, {q75})")}. Their templates
#' can use \code{N} (records in the group), \code{n} (non-missing),
#' \code{n_miss}, \code{p_miss}, \code{mean}, \code{sd}, \code{mean_ci_low}
#' and \code{mean_ci_high} (95\% t-interval), \code{median},
#' \code{q25}, \code{q75}, \code{iqr}, \code{min}, \code{max}, \code{cv}
#' (coefficient of variation, \%), and \code{geo_mean} (geometric mean). Quartiles
#' use \code{\link[stats]{quantile}} type 2, as in \code{\link{ard_continuous}}.
#' Confidence limits are \code{NA} for zero standard error or essentially
#' constant data. For eligible records, continuous measurements must be
#' finite or missing (\code{NA} or \code{NaN}).
#'
#' Categorical variables default to \code{"{n} ({p}\%)"}, one row per level.
#' Their templates can use \code{n}, \code{N} (the denominator), and \code{p}.
#' The denominator for each variable is the number of its non-missing
#' responses in the column, which can be smaller than the header \code{N}
#' (all records in that column). Factor levels keep their order, including
#' unused levels; logical columns show \code{FALSE} and \code{TRUE}; other
#' values are sorted, numbers by value and text in the C locale.
#'
#' Statistics are rounded half away from zero on their decimal value, as in
#' SAS \code{ROUND()}, so 2.675 to two places is \code{"2.68"} and 58.5 to
#' none is \code{"59"}. This differs from \code{\link{sprintf}} and
#' \code{\link{round}}. Unavailable statistics display as \code{NA}. The ARD
#' keeps unrounded values.
#'
#' The ARD always includes \code{n_miss} (missing count) and
#' \code{p_miss} (missing percentage) for both continuous and categorical
#' variables. The missing percentage uses all records in the group as its
#' denominator and is undefined for an empty group. Displayed missing rows
#' show the count, not the percentage.
#'
#' Set \code{by = NULL} for one unstratified column. With \code{by} supplied,
#' unused factor levels produce empty columns; a missing group value does
#' not produce a column. Use \code{\link{add_overall}()} to pool the
#' eligible records from a grouped summary.
#'
#' The returned table keeps eligible input records for analysis verbs.
#' To save a reusable analysis without input records, use
#' \code{\link{analyze_summary}()} and render it with
#' \code{\link{tbl_from_analysis}()}.
#' @returns A \code{\linkS4class{tinyard}} object.
#' @examples
#' tab <- tbl_summary(adsl,
#'   by = "TRT01A",
#'   include = c("AGE", "AGEGR1", "SEX", "RACE", "BMIBL")
#' ) |>
#'   add_overall() |>
#'   add_p()
#' tab$table_body
#'
#' # Stacked statistics for one variable and no missing rows in the display;
#' # missingness remains in the ARD.
#' bmi <- tbl_summary(adsl,
#'   by = "TRT01A", include = "BMIBL", missing = "no",
#'   statistic = list(BMIBL = c("{n}", "{mean} ({sd})",
#'     Range = "{min}, {max}"
#'   ))
#' )
#' bmi$table_body
#' subset(bmi$ard, stat_name %in% c("n_miss", "p_miss"),
#'   select = c(group_level, stat_name, stat_value)
#' )
#' @seealso \code{\link{ard_continuous}}, \code{\link{ard_categorical}},
#'   \code{\link{add_overall}}
#' @export
tbl_summary <- function(data, by = NULL, include = NULL, label = NULL,
                        statistic = NULL, digits = NULL,
                        missing = c("ifany", "always", "no"), type = NULL) {
  state <- .tlg_summary_input(data, by, include, label, type)
  state <- c(state, .tlg_summary_display(state, statistic, digits))
  missing <- match.arg(missing)
  state$show_missing <- vapply(state$include, function(v) {
    missing == "always" || (missing == "ifany" && anyNA(state$data[[v]]))
  }, logical(1))
  parts <- .tlg_summary_parts(state$data, by, state)
  .new_tinyard(parts$body, parts$ard, parts$meta, state)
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
  list(kind = "summary", data = data, by = by, include = unname(include),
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
