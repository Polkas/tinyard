#' Retrieve private summary state, optionally requiring groups.
#' @noRd
.tlg_summary_state <- function(x, verb, grouped = FALSE) {
  .tlg_assert(x)
  state <- x@state
  if (identical(state$kind, "custom")) {
    .ard_stop("`%s()` requires source data and cannot modify a `tbl_from_ard()` result.", verb)
  }
  if (identical(state$kind, "analysis_summary")) {
    stop(sprintf(
      "`%s()` requires source data and cannot modify a `tbl_from_analysis()` result.",
      verb
    ), call. = FALSE)
  }
  if (!identical(state$kind, "summary")) {
    stop(sprintf("`%s()` requires a `tbl_summary()` result.", verb),
      call. = FALSE
    )
  }
  if (grouped && is.null(state$by)) {
    stop(sprintf("`%s()` requires a grouped summary.", verb), call. = FALSE)
  }
  state
}

#' Insert display cells and append their numeric results to the ARD.
#' @noRd
.tlg_add_column <- function(x, id, cells, heading, align, after, ard,
                            meta = x@meta) {
  if (id %in% names(meta$headers)) {
    stop(sprintf("Column `%s` has already been added.", id), call. = FALSE)
  }
  meta$headers <- append(meta$headers, stats::setNames(heading, id), after)
  meta$alignments <- c(meta$alignments, stats::setNames(align, id))[
    names(meta$headers)
  ]
  body <- x@table_body
  body[[id]] <- cells
  methods::initialize(
    x,
    table_body = body[c("variable", "row_type", names(meta$headers))],
    ard = rbind(x@ard, ard), meta = meta
  )
}

#' Expand the population-count placeholder in a column header.
#' @noRd
.tlg_heading <- function(text, n) {
  if (!.tlg_scalar_text(text)) {
    stop("Headers must be single strings.", call. = FALSE)
  }
  if (!grepl("{N}", text, fixed = TRUE)) {
    return(text)
  }
  if (is.na(n)) {
    stop("`{N}` is only available for a column with a population count.",
      call. = FALSE
    )
  }
  gsub("{N}", n, text, fixed = TRUE)
}

#' Place per-variable display values on label rows only.
#' @noRd
.tlg_label_cells <- function(x, values) {
  rows <- x@table_body
  is_label <- rows$row_type == "label"
  cells <- character(nrow(rows))
  cells[is_label] <- as.character(values[rows$variable[is_label]])
  cells
}

#' Format p-values with display bounds for values near zero and one.
#' @noRd
.tlg_pvalue <- function(p) {
  if (p < 0.001) "<0.001" else if (p > 0.999) ">0.999" else sprintf("%.3f", p)
}

# add_p() writes "[k] test" footnotes and "p [k]" cells; tbl_stack()
# renumbers them, so both use these definitions.
.tlg_note_pattern <- "^\\[([0-9]+)\\] "
.tlg_cell_pattern <- " \\[([0-9]+)\\]$"
#' Format a numbered test footnote shared by add_p() and tbl_stack().
#' @noRd
.tlg_note <- function(mark, text) sprintf("[%d] %s", mark, text)
#' Append a test footnote marker to a display cell.
#' @noRd
.tlg_mark <- function(text, mark) sprintf("%s [%d]", text, mark)

#' Append titles or footnotes while protecting test marker syntax.
#' @noRd
.tlg_append_text <- function(x, key, text) {
  .tlg_assert(x)
  if (!.tlg_text_vector(text) || !length(text) || !all(nzchar(text))) {
    stop("`text` must be one or more non-empty strings.", call. = FALSE)
  }
  reserved <- grepl(.tlg_note_pattern, text, useBytes = TRUE)
  if (key == "footnotes" && any(reserved)) {
    stop("Footnotes starting with \"[k] \" are reserved for `add_p()` ",
      "test markers; reword the footnote.",
      call. = FALSE
    )
  }
  meta <- x@meta
  meta[[key]] <- c(meta[[key]], text)
  methods::initialize(x, meta = meta)
}

#' Augment and customize clinical tables
#'
#' Add overall summaries, hypothesis tests, or non-missing counts to summary
#' tables, and customize headers, spanning headers, titles, and footnotes on
#' clinical tables.
#'
#' @param x A \code{\linkS4class{tinyard}} object. \code{add_overall},
#'   \code{add_p}, and \code{add_n} apply only to \code{\link{tbl_summary}}
#'   results; they do not accept \code{\link{tbl_from_analysis}} results.
#'   For a saved analysis, request these columns with the \code{overall},
#'   \code{p}, and \code{n} arguments of \code{\link{analyze_summary}} and
#'   show or hide them with the same arguments of
#'   \code{\link{tbl_from_analysis}}.
#' @param last Place the overall column after the group columns instead
#'   of before them.
#' @param col_label Overall column header template. \code{\{N\}} is replaced
#'   with the overall analysis population size.
#' @param test A common test ID or a named selection by variable. Test IDs
#'   are \code{"t.test"} (Welch), \code{"student"} (pooled-variance
#'   t-test), \code{"wilcox.test"} (rank-sum), \code{"brunner.munzel"}
#'   (Brunner-Munzel), \code{"kruskal.test"}
#'   (Kruskal-Wallis rank-sum), \code{"oneway.test"} (Welch one-way
#'   analysis of means), \code{"mantelhaen.test"} (Cochran-Mantel-Haenszel),
#'   \code{"chisq.test"} (Pearson chi-squared; see Details for the
#'   continuity correction), and \code{"fisher.test"} (Fisher's
#'   exact test; Fisher-Freeman-Halton for tables larger than 2-by-2).
#'   For paired continuous data, \code{"t.test"} and
#'   \code{"wilcox.test"} also accept \code{paired = TRUE} and a \code{pair}
#'   option naming the explicit subject/pair identifier column. A
#'   per-variable list may specify the ID as \code{method} along with options
#'   for that test, for example
#'   \code{list(method = "mantelhaen.test", strata = "SITE")}.
#' @param pvalue_fun Optional function to format p-values for display. The
#'   default displays three decimal places, \code{<0.001} below 0.001, and
#'   \code{>0.999} above 0.999.
#' @param ... For \code{modify_header()}, named header strings keyed by
#'   display column IDs, listed in \code{names(x$meta$headers)}; for
#'   population columns, the optional \code{\{N\}} token inserts that
#'   column's population size. For \code{modify_spanning_header()}, spanner
#'   labels naming character vectors of adjacent display column IDs, for
#'   example \code{Treatment = c("stat_1", "stat_2")}; a label set to
#'   \code{NULL} removes that spanner. Spanners must not overlap.
#' @param text A character vector of non-empty footnote or title lines,
#'   appended in order.
#' @details \code{add_overall()} recomputes summaries from the pooled records in a
#' grouped table rather than averaging group results.
#' \code{add_n()} reports non-missing observation counts. Neither includes
#' records missing the grouping variable when the table is grouped.
#'
#' Tests are opt-in. Whether a table reports p-values, and which test it
#' uses, follows the protocol, statistical analysis plan, and sponsor
#' standards.
#'
#' \code{add_p()} defaults to Welch's t-test for continuous variables
#' (Welch's one-way ANOVA, \code{oneway.test}, with more than two arms) and
#' Fisher's exact test for categorical variables. Unlike \pkg{gtsummary},
#' the categorical default is always Fisher's test, regardless of expected
#' cell counts. It requires a grouped
#' summary and omits observations with missing groups or responses for each
#' test. The unpaired t-tests and Wilcoxon rank-sum test need exactly two
#' groups with complete observations for the variable being tested.
#' Paired t-tests and Wilcoxon signed-rank tests are available only when
#' \code{paired = TRUE} is accompanied by \code{pair = "<column>"} in that
#' variable's test specification. Among rows with a non-missing treatment,
#' pair identifiers must be non-missing and each pair must have exactly one
#' record in each of the two arms. Duplicate pair-arm records and pairs
#' absent from either arm are errors. Pairs with a missing response in either
#' arm are excluded as a complete pair. The first and second treatment arms
#' follow the grouped table's arm order.
#' The Brunner-Munzel test (base R; Brunner and Munzel, 2000) needs at
#' least two independent observations per arm and accepts only
#' \code{alternative}. It is not appropriate for paired, repeated-measures,
#' or clustered data. It tests stochastic equality,
#' \eqn{P(X < Y) + P(X = Y)/2 = 1/2}, using
#' rank-based variance estimates per arm and Welch-Satterthwaite degrees of
#' freedom, so unlike the rank-sum test it does not assume equal
#' distribution shapes. Neither test compares means or medians in general.
#' \code{"greater"} means the first arm tends to exceed the second. Arms
#' without overlap make its variance estimate zero and the test fails. Its
#' t approximation can be unreliable with fewer than about 10 observations
#' per arm, where a permutation version is recommended.
#' The Kruskal-Wallis test needs at least two such groups and compares all
#' of them at once, with the tie correction of \code{stats::kruskal.test()};
#' it accepts no options. The Welch one-way analysis of means
#' (\code{stats::oneway.test()} with \code{var.equal = FALSE}) also compares
#' all such groups; it reports both degrees of freedom. Chi-squared and
#' Fisher's tests need at least two such groups and two observed response
#' levels. The Cochran-Mantel-Haenszel test requires a \code{strata} option
#' naming a column of the summarized data; it uses a response by group by
#' stratum table after also dropping records missing the stratum, and needs
#' at least two groups, response levels and strata. Its \code{alternative}
#' and \code{exact} options apply only to 2-by-2-by-K tables. An empty arm
#' shown in the summary does not
#' count as a group for the test. Non-finite responses are rejected for the
#' t-tests and the rank tests rather than silently dropped.
#'
#' Chi-squared and Fisher's tests use response levels as rows and treatment
#' groups as columns. For a 2-by-2 Fisher test, the odds ratio compares the
#' odds of the first versus second response level in the first group
#' relative to the second group. Set factor levels explicitly to control
#' that order. Supply \code{alternative} or \code{or} only for a 2-by-2
#' table after missing records and unused levels have been removed. For
#' \code{"chisq.test"} and \code{"fisher.test"}, \code{simulate.p.value = TRUE}
#' accepts an optional whole-number \code{seed} option for reproducible
#' p-values; the random number generator state is restored afterwards. Without
#' \code{seed}, the session's random number stream is used.
#'
#' Options not given keep the base-R defaults. In particular,
#' \code{"chisq.test"} applies Yates' continuity correction to 2-by-2 tables,
#' and \code{"wilcox.test"} uses a normal approximation with a continuity
#' correction instead of an exact p-value when there are ties or at least 50
#' observations (per arm for the rank-sum test, pairs for the signed-rank
#' test). Turn the correction off with a per-variable list such as
#' \code{list(method = "chisq.test", correct = FALSE)} or
#' \code{list(method = "wilcox.test", correct = FALSE)}. Exact Fisher
#' enumeration can be infeasible for large tables with many levels; the
#' error then suggests a larger \code{workspace} option or
#' \code{simulate.p.value = TRUE} with a \code{seed}.
#'
#' If any requested test fails (for example, because a variable has
#' observations in only one arm), the entire \code{add_p()} call errors
#' instead of returning a partially tested table. Warnings from the
#' underlying R tests are signalled normally, not stored in the ARD.
#' This differs from the per-result \code{warning} and \code{error} columns
#' used by \pkg{cards} and shown in \pkg{cardx} test output.
#'
#' The ARD retains the p-value (\code{p.value}), the test statistic
#' (\code{statistic}), and the degrees of freedom or other test parameter
#' (\code{parameter}), with \code{NA} values when the test returns none.
#' A test with several parameters, such as the numerator and denominator
#' degrees of freedom of \code{"oneway.test"}, gives one row each, named
#' \code{parameter_1}, \code{parameter_2}, and so on and labelled with
#' the base-R names. Test
#' names are shown in footnotes, with the alternative hypothesis when it is
#' not two-sided. Each p-value cell ends with a marker such as \code{[2]}
#' pointing at the footnote \code{"[2] <test>"}; the marker is the footnote's
#' position, and \code{\link{tbl_stack}()} renumbers markers when it merges
#' footnotes. \code{add_p()} is not a general test-ARD builder and does not
#' store estimates and confidence intervals.
#'
#' \code{add_n()} places its column after the label column;
#' \code{add_overall()} places the overall column immediately before or after
#' the group columns; \code{add_p()} appends its column. Adding the same
#' column twice is an error.
#'
#' \code{modify_header()}, \code{modify_spanning_header()},
#' \code{add_title()}, and \code{add_footnote()} modify only the display
#' metadata and work on any \code{tinyard} object, including
#' \code{\link{tbl_from_analysis}} results; the other verbs require a
#' \code{\link{tbl_summary}} result and error on a
#' \code{tbl_from_analysis()} table, which has no input data. Compute
#' pooled results, tests, and non-missing counts in
#' \code{\link{analyze_summary}} (\code{overall}, \code{p}, \code{test},
#' \code{n}) and choose which to display with \code{tbl_from_analysis()}.
#' All verbs leave their input unchanged.
#' @returns An updated \code{\linkS4class{tinyard}} object.
#' @examples
#' saf <- adsl[adsl$SAFFL == "Y", ] # safety population, three arms
#' tab <- tbl_summary(saf, by = "TRT01A", include = c("AGE", "SEX")) |>
#'   add_overall() |>
#'   add_p() |>
#'   modify_header(label = "Baseline characteristic") |>
#'   add_title("Demographics, safety population")
#' subset(tab$ard, context == "test", select = c(variable, stat_name, stat_value))
#'
#' ## Defaults match base R: Welch one-way ANOVA and Fisher's exact test
#' p <- function(x, v) {
#'   with(x$ard, stat_value[variable == v &
#'     context == "test" & stat_name == "p.value"])
#' }
#' stopifnot(
#'   abs(p(tab, "AGE") - oneway.test(AGE ~ TRT01A, saf)$p.value) < 1e-10,
#'   abs(p(tab, "SEX") - fisher.test(table(saf$SEX, saf$TRT01A))$p.value)
#'   < 1e-10
#' )
#'
#' ## Two-sample and stratified tests need two arms
#' two <- droplevels(saf[saf$TRT01A != "Xanomeline Low Dose", ])
#' two_tab <- tbl_summary(two, by = "TRT01A", include = c("AGE", "SEX")) |>
#'   add_p(test = list(
#'     AGE = "student",
#'     SEX = list(
#'       method = "mantelhaen.test",
#'       strata = "SITEID"
#'     )
#'   ))
#' mh <- mantelhaen.test(table(two$SEX, two$TRT01A, two$SITEID))
#' stopifnot(
#'   abs(p(two_tab, "AGE") -
#'     t.test(AGE ~ TRT01A, two, var.equal = TRUE)$p.value) < 1e-10,
#'   abs(p(two_tab, "SEX") - mh$p.value) < 1e-10
#' )
#' @seealso \code{\link{tbl_summary}};
#'   \href{https://pharmaverse.github.io/cards/reference/eval_capture_conditions.html}{cards condition capture},
#'   \href{https://pharmaverse.github.io/cardx/reference/ard_stats_t_test.html}{cardx t-test reference}
#' @rdname table_verbs
#' @export
add_overall <- function(x, last = FALSE, col_label = "Overall\n(N = {N})") {
  state <- .tlg_summary_state(x, "add_overall", grouped = TRUE)
  .tlg_flag(last, "last")
  n <- nrow(state$data)
  overall <- .tlg_summary_parts(state$data, NULL, state)
  .tlg_summary_add_overall(x, overall$body$stat_1, overall$ard,
    n, last, col_label)
}

#' Insert an overall column from computed results.
#' @noRd
.tlg_summary_add_overall <- function(x, cells, ard, n, last, col_label) {
  meta <- x@meta
  arms <- match(names(meta$Ns), names(meta$headers))
  meta$Ns[["stat_0"]] <- n
  .tlg_add_column(
    x, "stat_0", cells, .tlg_heading(col_label, n), "c",
    after = if (last) max(arms) else min(arms) - 1L, ard, meta
  )
}

#' @rdname table_verbs
#' @export
add_n <- function(x) {
  state <- .tlg_summary_state(x, "add_n")
  .tlg_summary_add_n(x, .tlg_summary_n(state))
}

#' Compute pooled non-missing counts for the eligible records.
#' @noRd
.tlg_summary_n <- function(state) {
  n <- vapply(
    state$data[state$include], function(v) sum(!is.na(v)),
    integer(1)
  )
  .ard_row(
    NA_character_, "Overall", state$include, state$labels,
    "variable", "n_nonmiss", "Non-missing n", unname(n),
    "integer"
  )
}

#' Insert the stored non-missing counts on variable label rows.
#' @noRd
.tlg_summary_add_n <- function(x, ard) {
  n <- stats::setNames(ard$stat_value, ard$variable)
  .tlg_add_column(x, "n", .tlg_label_cells(x, n), "N", "r", after = 1L, ard)
}

#' @rdname table_verbs
#' @export
add_p <- function(x, test = NULL, pvalue_fun = NULL) {
  state <- .tlg_summary_state(x, "add_p", grouped = TRUE)
  pvalue_fun <- .tlg_check_pvalue_fun(pvalue_fun)
  computed <- .tlg_summary_test(state, test)
  .tlg_summary_add_p(x, computed$ard, computed$annotations, pvalue_fun)
}

#' Resolve and validate the p-value formatter.
#' @noRd
.tlg_check_pvalue_fun <- function(pvalue_fun) {
  if (is.null(pvalue_fun)) {
    pvalue_fun <- .tlg_pvalue
  }
  if (!is.function(pvalue_fun)) {
    stop("`pvalue_fun` must be a function.", call. = FALSE)
  }
  pvalue_fun
}

#' Compute tests and retain the annotations needed to describe them.
#' @noRd
.tlg_summary_test <- function(state, test) {
  tests <- .tlg_options(test, state$include, "test", global = TRUE)
  results <- lapply(stats::setNames(nm = state$include), function(v) {
    .tlg_test(state$data, state$by, v, tests[[v]],
      continuous = state$continuous[[v]]
    )
  })
  annotations <- vapply(results, function(result) {
    alternative <- result$alternative
    if (is.na(alternative) || alternative == "two.sided") {
      return(result$method)
    }
    sprintf("%s (alternative: %s)", result$method, alternative)
  }, character(1))
  label <- function(name, fallback) ifelse(is.na(name), fallback, name)
  ard <- do.call(rbind, lapply(state$include, function(v) {
    result <- results[[v]]
    k <- length(result$parameter)
    parameter <- if (k == 1L) "parameter" else paste0("parameter_", seq_len(k))
    .ard_row(
      state$by, NA_character_, v, state$labels[[v]], "test",
      c("p.value", "statistic", parameter),
      c(
        "p-value", label(result$statistic_name, "statistic"),
        label(result$parameter_name, parameter)
      ),
      c(result$p.value, result$statistic, result$parameter),
      c("pvalue", "decimal", rep("decimal", k))
    )
  }))
  list(ard = ard, annotations = annotations)
}

#' Render a test column and method notes from computed results.
#' @noRd
.tlg_summary_add_p <- function(x, ard, annotations, pvalue_fun) {
  test_names <- unique(annotations)
  meta <- x@meta
  offset <- length(meta$footnotes)
  meta$footnotes <- c(
    meta$footnotes, .tlg_note(offset + seq_along(test_names), test_names)
  )
  marks <- offset + match(annotations, test_names)
  p <- ard[ard$stat_name == "p.value", , drop = FALSE]
  values <- p$stat_value[match(names(annotations), p$variable)]
  cells <- vapply(seq_along(values), function(i) {
    text <- pvalue_fun(values[[i]])
    if (!.tlg_scalar_text(text)) {
      stop("`pvalue_fun` must return one non-missing string.", call. = FALSE)
    }
    .tlg_mark(text, marks[[i]])
  }, character(1))
  names(cells) <- names(annotations)
  .tlg_add_column(x, "p.value", .tlg_label_cells(x, cells), "p-value", "r",
    after = length(meta$headers), ard, meta
  )
}

#' Check that named display updates use unique, permitted keys.
#' @noRd
.tlg_named_dots <- function(updates, what, allowed = NULL) {
  ids <- names(updates)
  if (length(updates) &&
    (is.null(ids) || !all(nzchar(ids)) || anyDuplicated(ids) ||
      (!is.null(allowed) && !all(ids %in% allowed)))) {
    stop(sprintf("`...` must be uniquely named by %s.", what), call. = FALSE)
  }
  ids
}

#' @rdname table_verbs
#' @export
modify_header <- function(x, ...) {
  .tlg_assert(x)
  meta <- x@meta
  updates <- list(...)
  ids <- .tlg_named_dots(updates, sprintf(
    "display column IDs: %s", paste(names(meta$headers), collapse = ", ")
  ), names(meta$headers))
  for (id in ids) {
    meta$headers[[id]] <- .tlg_heading(updates[[id]], meta$Ns[id])
  }
  methods::initialize(x, meta = meta)
}

#' @rdname table_verbs
#' @export
modify_spanning_header <- function(x, ...) {
  .tlg_assert(x)
  meta <- x@meta
  updates <- list(...)
  for (id in .tlg_named_dots(updates, "spanner labels")) {
    meta$spanners[[id]] <- updates[[id]]
  }
  methods::initialize(x, meta = meta)
}

#' @rdname table_verbs
#' @export
add_footnote <- function(x, text) .tlg_append_text(x, "footnotes", text)

#' @rdname table_verbs
#' @export
add_title <- function(x, text) .tlg_append_text(x, "titles", text)
