#' Compute a reusable clinical summary
#'
#' Compute unrounded continuous and categorical results once, optionally
#' including pooled results, hypothesis tests and treatment differences.
#' The result can be saved
#' with [saveRDS()] and used without the input data.
#'
#' @param data,by,include,label,type As in [tbl_summary()]. If `by` is
#'   supplied, records with missing group values are also excluded from
#'   the pooled results and tests.
#' @param overall,p Logical flags requesting pooled results or tests,
#'   respectively. Both require `by`.
#' @param test Test selection and options as in [add_p()]. Requires `p = TRUE`.
#' @param n Compute pooled non-missing counts as in [add_n()].
#' @param difference Compute treatment differences as in [add_difference()].
#'   Requires at least two groups in `by`.
#' @param reference,conf.level,method As in [add_difference()]. Supply these
#'   only when `difference = TRUE`; the selected categorical interval method
#'   is retained in the saved analysis for rendering.
#'
#' @return A versioned analysis object of S3 class `tinyard_analysis`
#'   (a list; its `print()` method shows a compact summary) with an `ard`
#'   data frame in
#'   the same schema as [tbl_summary()]. Use `ard` for keyed QC or plotting
#'   and save the entire object to rebuild tables. Other fields carry the
#'   metadata required for rendering, such as group order and counts,
#'   category order, and test annotations. The input data are not stored.
#' @details This analysis uses the same denominator, missingness, and
#'   quantile rules as [tbl_summary()]. Keep a separate audit manifest with
#'   source dataset versions, upstream population and record filters, and
#'   the provenance of the denominator populations and derivations. The
#'   artifact stores aggregate counts, not that provenance. Review small
#'   counts and category labels before sharing.
#' @examples
#' result <- analyze_summary(adsl, by = "TRT01A",
#'   include = c("AGE", "SEX"), overall = TRUE, p = TRUE,
#'   n = TRUE, difference = TRUE, reference = "Placebo"
#' )
#' tbl_from_analysis(result)
#' tbl_from_analysis(result, include = "AGE", p = FALSE, difference = FALSE,
#'   statistic = "{median} ({q25}, {q75})"
#' )
#' subset(result$ard, variable == "AGE" & stat_name == "mean")
#' @seealso [tbl_from_analysis()], [compare_ard()]
#' @md
#' @export
analyze_summary <- function(data, by = NULL, include = NULL, label = NULL,
                            type = NULL, overall = FALSE, p = FALSE,
                            test = NULL, n = FALSE, difference = FALSE,
                            reference = NULL, conf.level = 0.95,
                            method = c("wald", "newcombe")) {
  method_missing <- missing(method)
  method <- match.arg(method)
  .tlg_flag(overall, "overall")
  .tlg_flag(p, "p")
  .tlg_flag(n, "n")
  .tlg_flag(difference, "difference")
  if ((overall || p) && is.null(by)) {
    .ard_stop("`overall` and `p` require a grouping column in `by`.")
  }
  if (!p && !is.null(test)) {
    .ard_stop("`test` requires `p = TRUE`.")
  }
  if (!difference && (!is.null(reference) || !missing(conf.level) ||
    !method_missing)) {
    .ard_stop("`reference`, `conf.level`, and `method` require `difference = TRUE`.")
  }
  if (difference && is.null(by)) {
    .ard_stop("`difference` requires a grouping column in `by`.")
  }
  state <- .tlg_summary_input(data, by, include, label, type)
  grouped <- .tlg_summary_compute(state$data, by, state)
  pooled <- if (overall) .tlg_summary_compute(state$data, NULL, state)
  tested <- if (p) .tlg_summary_test(state, test)
  counted <- if (n) .tlg_summary_n(state)
  contrasted <- if (difference) {
    .tlg_summary_difference(grouped, state, reference, conf.level, method)
  }
  contrast_ard <- contrasted$ard
  contrasted$ard <- NULL
  .tlg_new_analysis("summary",
    rbind(grouped$ard, pooled$ard, tested$ard, counted, contrast_ard),
    by, grouped$groups, list(
      variables = state$include,
      continuous = state$continuous,
      labels = state$labels,
      categories = grouped$categories,
      overall = overall,
      tests = tested$annotations,
      test_stats = if (p) split(tested$ard$stat_name, tested$ard$variable),
      nonmissing = n,
      contrasts = contrasted
    ))
}

#' Calculate contrasts from already computed summaries and eligible records.
#' @noRd
.tlg_summary_difference <- function(grouped, state, reference, conf.level,
                                    method = "wald") {
  targets <- .tlg_summary_difference_targets(state$include, state$continuous,
    state$labels, grouped$categories)
  groups <- .tlg_groups(state$data, state$by)
  .tlg_difference_ard(grouped$ard, targets, state$by, groups, state$data,
    reference, conf.level, method)
}

#' Describe all contrast targets from summary metadata, before display selection.
#' @noRd
.tlg_summary_difference_targets <- function(vars, continuous, labels, categories) {
  do.call(rbind, lapply(vars, function(v) {
    is_continuous <- continuous[[v]]
    context <- if (is_continuous) "variable" else categories[[v]]
    data.frame(variable = rep(v, length(context)), context = context,
      variable_label = rep(labels[[v]], length(context)),
      continuous = rep(is_continuous, length(context)), stringsAsFactors = FALSE)
  }))
}

#' Assemble a versioned analysis from numeric results and result metadata.
#' @noRd
.tlg_new_analysis <- function(kind, ard, by, groups, details) {
  structure(c(list(
    version = 1L, kind = kind, ard = ard, by = by, groups = groups,
    producer = c(tinyard = as.character(utils::packageVersion("tinyard")),
      R = as.character(getRversion()))
  ), details), class = "tinyard_analysis")
}

#' Print a compact summary of a saved analysis
#'
#' Show the analysis kind, grouping variable, groups with their N,
#' analysed variables, ARD row count and producer version. Use
#' [tbl_from_analysis()] to render the table and `x$ard` for the results.
#'
#' @param x A `tinyard_analysis` object from an `analyze_*()` function.
#' @param ... Not used.
#' @return `x`, invisibly.
#' @examples
#' analyze_summary(adsl, by = "TRT01A", include = c("AGE", "SEX"))
#' @md
#' @export
print.tinyard_analysis <- function(x, ...) {
  groups <- x$groups
  variables <- if (identical(x$kind, "summary")) x$variables else {
    unique(x$rows$variable)
  }
  shown <- function(v, max = 6L) {
    v <- as.character(v)
    if (length(v) > max) v <- c(v[seq_len(max)], sprintf("... (%d more)", length(v) - max))
    paste(v, collapse = ", ")
  }
  cat("<tinyard_analysis>\n")
  cat("Kind:      ", if (is.null(x$kind)) "<missing>" else x$kind, "\n", sep = "")
  cat("By:        ", if (is.null(x$by)) "<none>" else x$by, "\n", sep = "")
  if (is.list(groups) && length(groups$levels)) {
    cat("Groups:    ", shown(sprintf("%s (N = %s)", groups$levels,
      format(groups$n, trim = TRUE))), "\n", sep = "")
  }
  cat("Variables: ", shown(variables), "\n", sep = "")
  cat("ARD rows:  ", if (is.data.frame(x$ard)) nrow(x$ard) else NA_integer_,
    "\n", sep = "")
  producer <- x$producer
  cat("Producer:  ", paste(names(producer), producer, collapse = ", "), "\n", sep = "")
  invisible(x)
}

#' Make a clinical table from a saved analysis
#'
#' Select and format precomputed results. No input data are needed and
#' no statistics are recomputed. Use display verbs such as [modify_header()]
#' and [add_footnote()] on the resulting table.
#'
#' @param analysis A result of [analyze_summary()], [analyze_ae()], or
#'   [analyze_lab_shift()]. For safety analyses pass only `analysis`;
#'   the remaining arguments apply to summary analyses.
#' @param include Variables to display, in the desired order. Defaults to all
#'   variables in the analysis.
#' @param label,statistic,digits,missing As in [tbl_summary()]. Labels override
#'   the defaults in the display only, not in the stored numeric results.
#' @param overall,p,n,difference Whether to show pooled results, tests,
#'   pooled non-missing counts, and treatment differences, respectively.
#'   When `NULL`, display them if computed. Requesting a column that was
#'   not computed is an error.
#' @param pvalue_fun Optional formatter as in [add_p()].
#' @param difference_digits Optional decimal places for treatment
#'   differences, as in the `digits` argument to [add_difference()].
#' @details The supported saved format is a `tinyard_analysis` list with
#'   `version = 1L`, `kind` (`"summary"`, `"ae"` or `"lab_shift"`),
#'   `ard` (a data frame with numeric `stat_value`), `by` (grouping column name or
#'   `NULL`), `groups` (`levels` in display order and their counts `n`),
#'   and `producer` (tinyard and R versions).
#'
#'   Summary metadata comprises `variables` (order), `continuous` (type
#'   flags), `labels`, `categories` (level order), `overall` and
#'   `nonmissing` (computed-result flags), `tests` and `test_stats`
#'   (annotations and result names, or `NULL`), and `contrasts` (or `NULL`).
#'   `contrasts` carries named `columns` (each with `group_var`,
#'   `comparison`, `conf.level` and `method`) and `footnotes`; the numerical results
#'   are in `ard`. Version 1 contrasts without a stored method use Wald
#'   for categorical intervals. Safety metadata comprises `rows` (the
#'   variable, context, label and row type of each result) and `parameter`
#'   (the lab parameter column name, or `NULL` for AE).
#'
#'   Persist the entire artifact for rendering and use `ard` for numeric
#'   QC. Use the display arguments, not edits to saved metadata, to
#'   select results for presentation. Keep source versions, analysis
#'   filters and denominator provenance in a separate audit manifest.
#' @return A \code{\linkS4class{tinyard}} table with no input observations.
#'   Its ARD contains the results for the selected variables and columns.
#'   To change the analysis, call the corresponding analysis function again
#'   on the input data.
#' @seealso [analyze_summary()], [analyze_ae()], [analyze_lab_shift()], [tbl_from_ard()]
#' @md
#' @export
tbl_from_analysis <- function(analysis, include = NULL, label = NULL,
                              statistic = NULL, digits = NULL,
                              missing = c("ifany", "always", "no"),
                              overall = NULL, p = NULL, pvalue_fun = NULL,
                              n = NULL, difference = NULL,
                              difference_digits = NULL) {
  .tlg_check_analysis(analysis)
  if (!identical(analysis$kind, "summary")) {
    if (!missing(include) || !missing(label) || !missing(statistic) ||
      !missing(digits) || !missing(missing) || !missing(overall) ||
      !missing(p) || !missing(pvalue_fun) || !missing(n) ||
      !missing(difference) || !missing(difference_digits)) {
      .ard_stop("Safety analyses accept only `analysis` in `tbl_from_analysis()`.")
    }
    return(.tlg_safety_analysis_table(analysis))
  }
  .tlg_check_summary_analysis(analysis)
  if (is.null(include)) include <- analysis$variables
  if (!.tlg_text_vector(include) || !length(include) ||
    anyDuplicated(include) || any(!include %in% analysis$variables)) {
    .ard_stop("`include` must name distinct variables in the analysis.")
  }
  include <- unname(include)
  labels <- .tlg_options(label, include, "label")
  labels <- vapply(stats::setNames(include, include), function(v) {
    text <- labels[[v]]
    if (is.null(text)) return(analysis$labels[[v]])
    if (!.tlg_scalar_text(text)) .ard_stop("The label for `%s` must be one string.", v)
    text
  }, character(1))
  state <- list(include = include, labels = labels, continuous = analysis$continuous)
  state <- c(state, .tlg_summary_display(state, statistic, digits))
  missing <- match.arg(missing)
  overall <- .tlg_analysis_column(overall, analysis$overall, "overall")
  p <- .tlg_analysis_column(p, !is.null(analysis$tests), "p")
  n <- .tlg_analysis_column(n, analysis$nonmissing, "n")
  difference <- .tlg_analysis_column(difference, !is.null(analysis$contrasts),
    "difference")
  if (!difference && !is.null(difference_digits)) {
    .ard_stop("`difference_digits` requires showing treatment differences.")
  }
  if (p) pvalue_fun <- .tlg_check_pvalue_fun(pvalue_fun)

  by <- if (is.null(analysis$by)) NA_character_ else analysis$by
  groups <- analysis$groups
  categories <- analysis$categories
  ard <- .tlg_analysis_rows(analysis$ard,
    .tlg_summary_keys(by, groups$levels, state, categories))
  misses <- ard[ard$stat_name == "n_miss", , drop = FALSE]
  state$show_missing <- stats::setNames(
    missing == "always" | (missing == "ifany" &
      include %in% misses$variable[misses$stat_value > 0]),
    include
  )
  body <- .tlg_summary_render(ard, groups, state, categories)
  out <- .new_tinyard(body, ard, .tlg_meta(groups), list(kind = "analysis_summary"))
  if (overall) {
    pooled <- .tlg_analysis_rows(analysis$ard,
      .tlg_summary_keys(NA_character_, "Overall", state, categories))
    pooled_body <- .tlg_summary_render(pooled, list(levels = "Overall"),
      state, categories)
    out <- .tlg_summary_add_overall(out, pooled_body$stat_1, pooled,
      sum(groups$n), last = FALSE, col_label = "Overall\n(N = {N})")
  }
  if (p) {
    keys <- do.call(rbind, lapply(include, function(v) {
      .tlg_analysis_keys(by, NA_character_, v, "test", analysis$test_stats[[v]])
    }))
    tests <- .tlg_analysis_rows(analysis$ard, keys)
    out <- .tlg_summary_add_p(out, tests, analysis$tests[include], pvalue_fun)
  }
  if (n) {
    counts <- .tlg_analysis_rows(analysis$ard,
      .tlg_analysis_keys(NA_character_, "Overall", include,
        rep("variable", length(include)), rep("n_nonmiss", length(include))))
    out <- .tlg_summary_add_n(out, counts)
  }
  if (difference) {
    out <- .tlg_summary_render_difference(out, analysis, state, difference_digits)
  }
  out
}

#' Format stored contrasts against the selected summary rows.
#' @noRd
.tlg_summary_render_difference <- function(x, analysis, state, digits) {
  computed <- analysis$contrasts
  computed$ard <- analysis$ard
  .tlg_render_difference(x, computed, digits, state = state)
}

#' Check the shared artifact version, type, numeric schema and groups.
#' @noRd
.tlg_check_analysis <- function(x) {
  if (!inherits(x, "tinyard_analysis") || !is.list(x) ||
    !identical(x$version, 1L)) {
    .ard_stop("`analysis` must be a supported result of an `analyze_*()` function.")
  }
  if (!.tlg_scalar_text(x$kind) ||
    !x$kind %in% c("summary", "ae", "lab_shift")) {
    .ard_stop("`analysis$kind` must be one of \"summary\", \"ae\", or \"lab_shift\".")
  }
  if (!is.data.frame(x$ard)) .ard_stop("`analysis$ard` must be a data frame.")
  problem <- .tlg_ard_problem(x$ard)
  if (!is.null(problem)) .ard_stop("Invalid analysis: %s", problem)
  groups <- x$groups
  counts <- if (is.list(groups)) groups$n
  if (!is.list(groups) || !.tlg_text_vector(groups$levels) ||
    anyDuplicated(groups$levels) || !length(groups$levels) ||
    !.tlg_numeric_vector(counts) || length(counts) != length(groups$levels) ||
    any(!is.finite(counts) | counts < 0 | counts != floor(counts)) ||
    (!is.null(x$by) && !.tlg_scalar_text(x$by)) ||
    (is.null(x$by) && !identical(groups$levels, "Overall"))) {
    .ard_stop("Invalid analysis group metadata.")
  }
}

#' Check metadata specific to a reusable summary.
#' @noRd
.tlg_check_summary_analysis <- function(x) {
  vars <- x$variables
  text_set <- function(v) .tlg_text_vector(v) && !anyDuplicated(v)
  .tlg_flag(x$overall, "analysis$overall")
  .tlg_flag(x$nonmissing, "analysis$nonmissing")
  if (!text_set(vars) || !length(vars) ||
    !is.logical(x$continuous) || !is.null(dim(x$continuous)) ||
    anyNA(x$continuous) ||
    !identical(names(x$continuous), vars) ||
    !.tlg_text_vector(x$labels) || !identical(names(x$labels), vars) ||
    !is.list(x$categories) || !identical(names(x$categories), vars) ||
    !all(vapply(x$categories, text_set, logical(1))) ||
    any(lengths(x$categories)[x$continuous] != 0L) ||
    (is.null(x$by) && (x$overall || !is.null(x$tests) ||
      !is.null(x$contrasts)))) {
    .ard_stop("Invalid summary analysis metadata.")
  }
  if (xor(is.null(x$tests), is.null(x$test_stats)) ||
    (!is.null(x$tests) &&
    (!.tlg_text_vector(x$tests) || !identical(names(x$tests), vars) ||
      !is.list(x$test_stats) || !.tlg_valid_names(x$test_stats) ||
      !setequal(names(x$test_stats), vars) ||
      !all(vapply(x$test_stats, function(s) {
        text_set(s) && all(c("p.value", "statistic") %in% s)
      }, logical(1)))))) {
    .ard_stop("Invalid summary analysis test metadata.")
  }
  .tlg_check_summary_group_counts(x)
  .tlg_check_summary_keys(x)
}

#' Reconcile every saved result key, even for columns the caller will hide.
#' @noRd
.tlg_check_summary_keys <- function(x) {
  # Enumerate full keys rather than classifying observed contexts by prefix:
  # a literal categorical level may itself be "test" or "difference:...".
  by <- if (is.null(x$by)) NA_character_ else x$by
  vars <- x$variables
  state <- list(include = vars, continuous = x$continuous)
  base <- .tlg_summary_keys(by, x$groups$levels, state, x$categories)
  pooled <- if (x$overall) {
    .tlg_summary_keys(NA_character_, "Overall", state, x$categories)
  }
  tests <- if (!is.null(x$tests)) {
    do.call(rbind, lapply(vars, function(v) {
      .tlg_analysis_keys(by, NA_character_, v, "test", x$test_stats[[v]])
    }))
  }
  counts <- if (x$nonmissing) {
    .tlg_analysis_keys(NA_character_, "Overall", vars,
      rep("variable", length(vars)), rep("n_nonmiss", length(vars)))
  }
  contrasts <- .tlg_summary_contrast_keys(x)
  required <- rbind(base, pooled, tests, counts, contrasts)
  observed <- .tlg_analysis_rows(x$ard, required)
  if (nrow(x$ard) != nrow(observed)) {
    extra <- !.ard_keys(x$ard) %in% .ard_keys(required)
    row <- x$ard[which(extra)[1L], , drop = FALSE]
    .ard_stop(paste(
      "Analysis contains a result not described by summary metadata:",
      "`%s` for `%s` (group `%s`, context `%s`)."
    ), row$stat_name, row$variable, row$group_level, row$context)
  }
  if (!is.null(contrasts)) {
    is_conf <- contrasts$stat_name == "conf.level"
    values <- utils::tail(observed$stat_value, nrow(contrasts))[is_conf]
    levels <- vapply(x$contrasts$columns, function(col) col$conf.level, numeric(1))
    expected <- levels[match(contrasts$group_level[is_conf],
      vapply(x$contrasts$columns, function(col) col$comparison, character(1)))]
    if (anyNA(values) || any(values != expected)) {
      .ard_stop("Difference confidence levels do not match column metadata.")
    }
  }
}

#' Validate comparison metadata and enumerate its keys without parsing labels.
#' @noRd
.tlg_summary_contrast_keys <- function(x) {
  computed <- x$contrasts
  if (is.null(computed)) return(NULL)
  columns <- if (is.list(computed)) computed[["columns"]]
  notes <- if (is.list(computed)) computed[["footnotes"]]
  arms <- x$groups$levels
  ids <- paste0("diff_", seq_along(arms))
  omitted <- setdiff(ids, names(columns))
  targets <- .tlg_summary_difference_targets(x$variables, x$continuous,
    x$labels, x$categories)
  if (length(arms) < 2L || !NROW(targets) ||
    !is.list(columns) || !.tlg_valid_names(columns) ||
    any(!names(columns) %in% ids) || length(omitted) != 1L ||
    !.tlg_text_vector(notes) || !.tlg_valid_names(notes) ||
    !setequal(names(notes), unique(.tlg_diff_method(targets)))) {
    .ard_stop("Invalid summary analysis difference metadata.")
  }
  stats <- c(.tlg_diff_stats, "conf.level")
  reference <- arms[[match(omitted, ids)]]
  do.call(rbind, lapply(names(columns), function(id) {
    column <- columns[[id]]
    comparison <- sprintf("%s vs %s", arms[[match(id, ids)]], reference)
    if (!is.list(column)) {
      .ard_stop("Invalid metadata for difference column `%s`.", id)
    }
    conf <- column[["conf.level"]]
    method <- column[["method"]]
    if (!identical(column[["group_var"]], x$by) ||
      !identical(column[["comparison"]], comparison) ||
      !.tlg_numeric_vector(conf) || length(conf) != 1L ||
      !is.finite(conf) || conf <= 0 || conf >= 1 ||
      (!is.null(method) && (!.tlg_scalar_text(method) ||
        !method %in% c("wald", "newcombe")))) {
      .ard_stop("Invalid metadata for difference column `%s`.", id)
    }
    .tlg_analysis_keys(x$by, comparison,
      rep(targets$variable, each = length(stats)),
      rep(.tlg_diff_context(targets), each = length(stats)),
      rep(stats, nrow(targets)))
  }))
}

#' Reconcile stored group and pooled record counts against the summary ARD.
#' @noRd
.tlg_check_summary_group_counts <- function(x) {
  by <- if (is.null(x$by)) NA_character_ else x$by
  verify <- function(group_var, levels, expected) {
    for (variable in x$variables) {
      if (x$continuous[[variable]]) {
        required <- .tlg_analysis_keys(group_var, levels, variable,
          rep("variable", length(levels)), rep("N", length(levels)))
        observed <- .tlg_analysis_rows(x$ard, required)$stat_value
      } else {
        contexts <- x$categories[[variable]]
        per_group <- length(contexts) + 1L
        required <- .tlg_analysis_keys(
          group_var,
          rep(levels, each = per_group),
          rep(variable, length(levels) * per_group),
          rep(c(contexts, "variable"), times = length(levels)),
          rep(c(rep("n", length(contexts)), "n_miss"),
            times = length(levels))
        )
        values <- .tlg_analysis_rows(x$ard, required)$stat_value
        observed <- colSums(matrix(values, nrow = per_group))
      }
      if (anyNA(observed) || !identical(as.numeric(observed),
        as.numeric(expected))) {
        .ard_stop(
          "Analysis group counts do not agree with ARD for variable `%s`.",
          variable
        )
      }
    }
  }
  verify(by, x$groups$levels, x$groups$n)
  if (isTRUE(x$overall)) {
    verify(NA_character_, "Overall", sum(x$groups$n))
  }
}

#' Resolve whether a precomputed column should be shown.
#' @noRd
.tlg_analysis_column <- function(show, available, arg) {
  if (is.null(show)) return(available)
  .tlg_flag(show, arg)
  if (show && !available) .ard_stop("`%s` results were not computed.", arg)
  show
}

#' Make unstratified result keys without any display or numeric values.
#' @noRd
.tlg_analysis_keys <- function(by, groups, variable, context, stats) {
  data.frame(group_var = rep_len(by, length(stats)), group_level = groups,
    strata_var = rep_len(NA_character_, length(stats)),
    strata_level = rep_len(NA_character_, length(stats)),
    variable = rep_len(variable, length(stats)), context = context,
    stat_name = stats, stringsAsFactors = FALSE)
}

#' Enumerate required keys in canonical summary order.
#' @noRd
.tlg_summary_keys <- function(by, groups, state, categories) {
  grid_keys <- function(v, contexts, stats) {
    grid <- expand.grid(stat = stats, group = groups, context = contexts,
      KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
    .tlg_analysis_keys(by, grid$group, v, grid$context, grid$stat)
  }
  do.call(rbind, lapply(state$include, function(v) {
    if (state$continuous[[v]]) {
      return(grid_keys(v, "variable", .tlg_summary_stats$continuous))
    }
    missing <- .tlg_analysis_keys(by, rep(groups, 2L), v,
      rep("variable", 2L * length(groups)),
      rep(c("n_miss", "p_miss"), each = length(groups)))
    rbind(grid_keys(v, categories[[v]], c("n", "p", "N")), missing)
  }))
}

#' Select required results by full key, rejecting incomplete artifacts.
#' @noRd
.tlg_analysis_rows <- function(ard, required) {
  rows <- match(.ard_keys(required), .ard_keys(ard))
  if (anyNA(rows)) {
    key <- required[which(is.na(rows))[1L], , drop = FALSE]
    .ard_stop("Analysis is missing required statistic `%s` for `%s` (group `%s`, context `%s`).",
      key$stat_name, key$variable, key$group_level, key$context)
  }
  result <- ard[rows, , drop = FALSE]
  rownames(result) <- NULL
  result
}
