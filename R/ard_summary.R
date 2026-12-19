#' Compute clinical summary results
#'
#' Compute unrounded continuous and categorical summaries, optionally with
#' pooled results, hypothesis tests, non-missing counts and treatment
#' differences, as one flat Analysis Results Data (ARD) frame. The ARD also
#' stores the table design (group order and N,
#' variable order, labels and types, category order, test descriptions and
#' difference methods) as
#' ordinary rows, so it can be saved, combined or exported as CSV and later
#' displayed with \code{\link{tbl_summary}()} without the input data.
#'
#' @param data A data frame of observations.
#' @param by Optional character vector naming one or more columns defining
#'   groups. Multiple columns form joint groups (for example, treatment by
#'   sex), not separate strata. Observations with a missing value in any
#'   grouping column are excluded, including from overall summaries,
#'   non-missing counts, hypothesis tests and differences. For differences
#'   between joint groups, supply one reference level per column in \code{by}.
#' @param strata Optional character vector of distinct columns that
#'   partition the records into strata, such as parameter and visit. Every
#'   requested summary, pooled column, test and difference is computed
#'   separately within each observed stratum combination. See
#'   \strong{Strata} in Details.
#' @param variables Character vector of columns to summarize. \code{NULL}
#'   uses all columns except grouping, stratum, and date or time columns,
#'   such as ADaM \code{TRTSDT}.
#' @param label Labels named by variable. Unspecified labels fall back to
#'   the column's \code{label} attribute and then its name.
#' @param type \code{"continuous"} or \code{"categorical"}: one value for
#'   every variable, or values named by variable. By default, numeric
#'   columns are continuous and all other columns categorical. Only numeric
#'   columns can be continuous. Date, date-time, and \code{difftime}
#'   columns are rejected; convert them to numbers or text first.
#' @param overall Compute pooled results over all eligible records
#'   (all group selectors missing). Requires
#'   \code{by}.
#' @param p Compute a hypothesis test per variable. Requires \code{by}.
#' @param test A common test ID or a named selection by variable; requires
#'   \code{p = TRUE}. Test IDs are \code{"t.test"} (Welch),
#'   \code{"student"} (pooled-variance t-test), \code{"wilcox.test"}
#'   (rank-sum), \code{"brunner.munzel"} (Brunner-Munzel),
#'   \code{"kruskal.test"} (Kruskal-Wallis rank-sum), \code{"oneway.test"}
#'   (Welch one-way analysis of means), \code{"mantelhaen.test"}
#'   (Cochran-Mantel-Haenszel), \code{"chisq.test"} (Pearson chi-squared;
#'   see Details for the continuity correction), and \code{"fisher.test"}
#'   (Fisher's exact test; Fisher-Freeman-Halton for tables larger than
#'   2-by-2). For \code{"mantelhaen.test"}, its \code{strata} option
#'   configures that pooled test; it does not request separate within-stratum
#'   analyses or add ARD stratum keys. For paired continuous data,
#'   \code{"t.test"} and
#'   \code{"wilcox.test"} also accept \code{paired = TRUE} and a \code{pair}
#'   option naming the explicit subject/pair identifier column. A
#'   per-variable list may specify the ID as \code{method} along with options
#'   for that test, for example
#'   \code{list(method = "mantelhaen.test", strata = "SITE")}.
#' @param n Compute pooled non-missing counts per variable.
#' @param difference Compute treatment differences against a reference
#'   group. Requires at least two groups in \code{by}. With several
#'   \code{by} columns, \code{reference} must be supplied.
#' @param reference The reference treatment group, one of the group levels.
#'   Defaults to the first group when \code{by} has one column. For several
#'   \code{by} columns, supply levels in \code{by} order, such as
#'   \code{c("Placebo", "F")}. If named, names must match \code{by} in
#'   order. Requires \code{difference = TRUE}.
#' @param conf.level Confidence level, strictly between 0 and 1 (default
#'   0.95), of the t interval for the mean of continuous variables
#'   (\code{mean_ci_low}, \code{mean_ci_high}) and, with
#'   \code{difference = TRUE}, of the difference intervals. The level is
#'   stored in the \code{stat_label} of the mean limits (for example
#'   \code{"Mean 90\% CI lower"}), which labels stacked
#'   \code{tbl_summary()} rows, and in the \code{conf.level} rows of the
#'   differences.
#' @param method Categorical difference interval method: \code{"newcombe"}
#'   (the default; Newcombe hybrid-score interval based on two Wilson score
#'   intervals) or \code{"wald"} (unpooled Wald interval, which has zero
#'   width when both proportions are 0 or 1). Continuous variables always
#'   use the Welch interval. Requires
#'   \code{difference = TRUE} when supplied.
#' @details
#' \strong{Summaries.} Continuous variables get \code{N} (records in the
#' group), \code{n} (non-missing), \code{n_miss}, \code{p_miss},
#' \code{mean}, \code{sd}, \code{mean_ci_low} and \code{mean_ci_high}
#' (t-interval at \code{conf.level}, 95\% by default), \code{median}, \code{q25}, \code{q75}, \code{iqr},
#' \code{min}, \code{max}, \code{cv} (coefficient of variation, \%), and
#' \code{geo_mean} (geometric mean), as in \code{\link{ard_continuous}}.
#' Categorical variables get \code{n}, \code{N} (the non-missing
#' denominator) and \code{p} per level, plus \code{n_miss} and
#' \code{p_miss}. The missing percentage uses all records in the group as
#' its denominator. Factor levels keep their order, including unused
#' levels; logical columns show \code{FALSE} and \code{TRUE}; other values
#' are sorted, numbers by value and text in the C locale. With \code{by}
#' supplied, unused factor levels produce empty groups and a missing group
#' value does not produce a group. \code{overall = TRUE} recomputes
#' summaries from the pooled records rather than averaging group results;
#' \code{n = TRUE} adds \code{n_nonmiss} rows for the pooled records.
#'
#' \strong{Design rows.} Rows with \code{variable = "design"} and
#' \code{context = "design:group"} give each group's display \code{order},
#' \code{N} and, with \code{difference = TRUE}, a \code{reference} flag.
#' Rows with \code{context = "design:variable"} give each variable's
#' \code{order} (label in \code{stat_label}) and type (\code{stat_name}
#' \code{"continuous"}: 1 continuous, 0 categorical). Category order rows
#' have \code{stat_name = "order"}, missing group selectors,
#' and the category in \code{context} and
#' \code{stat_label}, numbered across all categorical variables. For numeric
#' QC of results only, drop rows with \code{variable} \code{"design"} or
#' \code{stat_name} \code{"order"} or \code{"continuous"}. A column named
#' \code{"design"} and a category level \code{"design:variable"} are
#' reserved.
#'
#' \strong{Tests.} Tests are opt-in. Whether a table reports p-values, and
#' which test it uses, follows the protocol, statistical analysis plan, and
#' sponsor standards. The default is Welch's t-test for continuous variables
#' (Welch's one-way ANOVA, \code{oneway.test}, with more than two arms) and
#' Fisher's exact test for categorical variables. Unlike \pkg{gtsummary},
#' the categorical default is always Fisher's test, regardless of expected
#' cell counts. Observations with missing groups or responses are omitted
#' for each test. The unpaired t-tests and Wilcoxon rank-sum test need
#' exactly two groups with complete observations for the variable being
#' tested. Paired t-tests and Wilcoxon signed-rank tests are available only
#' when \code{paired = TRUE} is accompanied by \code{pair = "<column>"} in
#' that variable's test specification. Among rows with a non-missing
#' treatment, pair identifiers must be non-missing and each pair must have
#' exactly one record in each of the two arms. Duplicate pair-arm records and
#' pairs absent from either arm are errors. Pairs with a missing response in
#' either arm are excluded as a complete pair. The first and second treatment
#' arms follow the group order.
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
#' does not count as a group for the test. Non-finite responses are rejected
#' for the t-tests and the rank tests rather than silently dropped.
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
#' observations in only one arm), \code{ard_summary()} errors instead of
#' returning partial results. Warnings from the underlying R tests are
#' signalled normally, not stored in the ARD.
#'
#' Test rows have \code{context = "test"}, group names, and missing group levels:
#' the p-value (\code{p.value}), the test statistic (\code{statistic}), and
#' the degrees of freedom or other test parameter (\code{parameter}). A test
#' that returns no statistic or parameter, such as Fisher's exact test, or
#' a missing one, such as the degrees of freedom of a simulated chi-square
#' test, has no row for it. A test with several
#' parameters, such as the numerator and denominator degrees of freedom of
#' \code{"oneway.test"}, gives one row each, named \code{parameter_1},
#' \code{parameter_2}, and so on and labelled with the base-R names. The
#' \code{stat_label} of the \code{p.value} row names the test, with the
#' alternative hypothesis when it is not two-sided; \code{tbl_summary()}
#' shows it as a numbered footnote.
#'
#' \strong{Differences.} Each group other than \code{reference} is compared
#' with it. For a continuous variable the estimate is
#' \code{mean(group) - mean(reference)} over non-missing values and the
#' interval is the Welch interval of \code{stats::t.test(group, reference,
#' conf.level = conf.level)}. The interval is \code{NA} when either group has
#' fewer than two values or the standard error is zero or below the Welch
#' test's numerical threshold. Non-missing values must be finite; numerical
#' overflow is an error.
#'
#' For a categorical level, the estimate is \eqn{100(p_1 - p_0)} percentage
#' points, with \eqn{p = n / N} from the counts and non-missing
#' denominators. By default (\code{method = "newcombe"}), the interval is
#' Newcombe's hybrid-score interval (method 10 of Newcombe, 1998): combine
#' the two independent Wilson score intervals \eqn{(l_1, u_1)} and
#' \eqn{(l_0, u_0)} at the same two-sided confidence level as
#' \eqn{(p_1 - p_0) - \sqrt{(p_1 - l_1)^2 + (u_0 - p_0)^2}} and
#' \eqn{(p_1 - p_0) + \sqrt{(u_1 - p_1)^2 + (p_0 - l_0)^2}}, then multiply
#' the difference and limits by 100. It keeps a positive width for sparse
#' rows such as 0/30 versus 0/29. With \code{method = "wald"}, the interval
#' is \eqn{100[(p_1 - p_0) \pm z
#' \sqrt{p_1(1 - p_1)/N_1 + p_0(1 - p_0)/N_0}]}, with
#' \eqn{z} = \code{qnorm(1 - (1 - conf.level) / 2)}. It is not truncated and
#' has zero width when both proportions are 0 or 1. A comparison involving a group with no values or a zero denominator
#' is not estimable: its values are \code{NA}.
#'
#' Difference rows store the comparison group's levels (without the reference),
#' \code{context} \code{"difference"} for a continuous variable or
#' \code{"difference:<level>"} for a level, and \code{stat_name}
#' \code{estimate}, \code{conf.low}, \code{conf.high}, and
#' \code{conf.level}. Values are unrounded and the \code{stat_label} of
#' \code{estimate} names the method.
#'
#' Keep a separate audit manifest with source dataset versions, upstream
#' population and record filters, and the provenance of the denominator
#' populations and derivations. The ARD stores aggregate results, not that
#' provenance. Review small counts and category labels before sharing.
#'
#' \strong{Strata.} With \code{strata}, eligible records are split by the
#' observed combinations of the stratum columns, ordered like groups (factor
#' levels first, then sorted values; the first column varies slowest), with
#' a missing stratum value as its own stratum. Each stratum is analysed as
#' its own summary, including its design rows, and every row carries the
#' stratum as \code{strata1}/\code{strata1_level}, \code{strata2}/
#' \code{strata2_level}, and so on. Groups, variable types, labels and
#' categories are fixed on all records, so every stratum lists the same
#' groups and categories, with an empty group having \code{N = 0}.
#' Overall columns pool the groups within a stratum. Tests and differences
#' compare groups within a stratum and are not pooled across strata (for a
#' stratified test, use \code{"mantelhaen.test"} instead). A test that fails
#' in any stratum is an error naming that stratum.
#' @returns A data frame with the ARD group pairs, if grouped, and stratum
#'   pairs, if stratified, followed by
#'   \code{variable}, \code{variable_label}, \code{context},
#'   \code{stat_name}, \code{stat_label}, \code{stat_value} (numeric), and
#'   \code{fmt_fn}: the design rows first, then the results. If the grouping
#'   specification is valid but no strata are observed, the ARD has zero rows.
#'   Display non-empty results with \code{\link{tbl_summary}()}.
#' @examples
#' ard <- ard_summary(adsl, by = "TRT01A", variables = c("AGE", "SEX"),
#'   overall = TRUE, p = TRUE)
#' ard |> tbl_summary()
#' subset(ard, variable == "AGE" & stat_name == "mean")
#'
#' ## Within-stratum summaries: one block per parameter and visit
#' vs <- advs[advs$SAFFL == "Y" & advs$PARAMCD %in% c("SYSBP", "DIABP"), ]
#' ard_summary(vs, by = "TRT01A", strata = c("PARAM", "AVISIT"),
#'   variables = "AVAL", label = c(AVAL = "Value")) |>
#'   tbl_summary()
#'
#' ## Defaults match base R: Welch one-way ANOVA and Fisher's exact test
#' saf <- adsl[adsl$SAFFL == "Y", ] # safety population, three arms
#' tested <- ard_summary(saf, by = "TRT01A", variables = c("AGE", "SEX"),
#'   p = TRUE)
#' p <- function(ard, v) {
#'   with(ard, stat_value[variable == v & context == "test" &
#'     stat_name == "p.value"])
#' }
#' stopifnot(
#'   abs(p(tested, "AGE") - oneway.test(AGE ~ TRT01A, saf)$p.value) < 1e-10,
#'   abs(p(tested, "SEX") - fisher.test(table(saf$SEX, saf$TRT01A))$p.value)
#'   < 1e-10
#' )
#'
#' ## Two-sample and stratified tests need two arms
#' two <- droplevels(saf[saf$TRT01A != "Xanomeline Low Dose", ])
#' two_ard <- ard_summary(two, by = "TRT01A", variables = c("AGE", "SEX"),
#'   p = TRUE, test = list(AGE = "student",
#'     SEX = list(method = "mantelhaen.test", strata = "SITEID")))
#' mh <- mantelhaen.test(table(two$SEX, two$TRT01A, two$SITEID))
#' stopifnot(
#'   abs(p(two_ard, "AGE") -
#'     t.test(AGE ~ TRT01A, two, var.equal = TRUE)$p.value) < 1e-10,
#'   abs(p(two_ard, "SEX") - mh$p.value) < 1e-10
#' )
#'
#' ## Treatment differences match base R
#' diff_ard <- ard_summary(saf, by = "TRT01A", variables = c("AGE", "SEX"),
#'   difference = TRUE, reference = "Placebo")
#' d <- subset(diff_ard, group1_level == "Xanomeline High Dose" &
#'   startsWith(context, "difference"))
#' ci <- function(ctx) d$stat_value[d$context == ctx][1:3] # est, low, high
#' s <- split(saf, saf$TRT01A)
#' hi <- s[["Xanomeline High Dose"]]
#' pl <- s[["Placebo"]]
#' welch <- t.test(hi$AGE, pl$AGE)
#' p1 <- mean(hi$SEX == "F")
#' p0 <- mean(pl$SEX == "F")
#' # Newcombe from two Wilson score intervals (prop.test without correction)
#' w1 <- prop.test(sum(hi$SEX == "F"), nrow(hi), correct = FALSE)$conf.int
#' w0 <- prop.test(sum(pl$SEX == "F"), nrow(pl), correct = FALSE)$conf.int
#' newcombe <- 100 * (p1 - p0 + c(0,
#'   -sqrt((p1 - w1[1])^2 + (w0[2] - p0)^2),
#'   sqrt((w1[2] - p1)^2 + (p0 - w0[1])^2)))
#' stopifnot(
#'   abs(ci("difference") - c(diff(rev(welch$estimate)), welch$conf.int))
#'   < 1e-10,
#'   abs(ci("difference:F") - newcombe) < 1e-10
#' )
#' @seealso \code{\link{tbl_summary}}, \code{\link{ard_continuous}},
#'   \code{\link{ard_categorical}}, \code{\link{compare_ard}}
#' @export
ard_summary <- function(data, by = NULL, strata = NULL, variables = NULL,
                        label = NULL, type = NULL, overall = FALSE, p = FALSE,
                        test = NULL, n = FALSE, difference = FALSE,
                        reference = NULL, conf.level = 0.95,
                        method = c("newcombe", "wald")) {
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
  if (!difference && (!is.null(reference) || !method_missing)) {
    .ard_stop("`reference` and `method` require `difference = TRUE`.")
  }
  .ard_check_conf_level(conf.level)
  if (difference && is.null(by)) {
    .ard_stop("`difference` requires a grouping column in `by`.")
  }
  if (difference && length(by) > 1L && is.null(reference)) {
    .ard_stop(paste(
      "With several `by` columns, `difference = TRUE` needs an explicit",
      "`reference` vector in `by` order; use `strata` for",
      "within-subgroup contrasts."
    ))
  }
  if (!is.null(strata) && (!.tlg_text_vector(strata) || !length(strata) ||
    any(!nzchar(strata)) || anyDuplicated(strata) ||
    !all(strata %in% names(data)))) {
    .ard_stop("`strata` must be NULL or name distinct columns in `data`.")
  }
  if (any(strata %in% by)) {
    .ard_stop("`strata` and `by` must identify different columns.")
  }
  if (any(strata %in% variables)) {
    .ard_stop("`strata` and `variables` must identify different columns.")
  }
  joint <- .ard_joint_by(list(data = data), by)
  if (difference) reference <- .ard_joint_reference(reference, joint)
  state <- .tlg_summary_input(joint$frames$data, joint$by, variables, label,
    type, exclude = c(joint$by, by, strata))
  by_columns <- by
  by <- joint$by
  if ("design" %in% state$include) {
    .ard_stop("`design` is reserved for ARD layout rows; rename that column.")
  }
  state$conf.level <- conf.level
  if (is.null(strata)) {
    out <- .ard_summary_one(state, by, overall, p, test, n, difference,
      reference, conf.level, method)
    return(.ard_to_wire(out, joint))
  }
  # Fix groups and categories on all eligible records, so every stratum
  # shows the same columns and category rows, including empty ones.
  if (!is.null(by) && !is.factor(state$data[[by]])) {
    state$data[[by]] <- factor(as.character(state$data[[by]]),
      levels = .ard_levels(state$data[[by]]))
  }
  for (v in state$include[!state$continuous]) {
    x <- state$data[[v]]
    if (!is.factor(x)) {
      state$data[[v]] <- factor(as.character(x), levels = .ard_levels(x))
    }
  }
  groups <- .ard_group_info(state$data, by)
  info <- .ard_strata_tuples(state$data, strata, by_columns, groups)
  if (!length(info$levels)) {
    return(.ard_wire_schema(length(by_columns), length(strata)))
  }
  parts <- lapply(seq_along(info$levels), function(i) {
    part <- state
    part$data <- state$data[info$index %in% i, , drop = FALSE]
    out <- tryCatch(.ard_summary_one(part, by, overall, p, test, n,
      difference, reference, conf.level, method), error = function(e) {
        selector <- unlist(info$pairs[i, , drop = FALSE], use.names = FALSE)
        where <- paste0(selector[c(TRUE, FALSE)], " = ",
          ifelse(is.na(selector[c(FALSE, TRUE)]), "NA",
            encodeString(selector[c(FALSE, TRUE)], quote = "\"")),
          collapse = ", ")
        .ard_stop("In stratum %s: %s", where, conditionMessage(e))
      })
    out$strata_var <- rep_len(info$variable, nrow(out))
    out$strata_level <- rep_len(info$levels[[i]], nrow(out))
    out
  })
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out <- .ard_strata_to_wire(out, joint, length(by_columns), info)
  .ard_wire_strata_order(out)
}

#' Compute the design and result rows of one (unstratified) summary.
#' @noRd
.ard_summary_one <- function(state, by, overall, p, test, n, difference,
                             reference, conf.level, method) {
  grouped <- .tlg_summary_compute(state$data, by, state)
  reserved <- vapply(grouped$categories, function(levels) {
    any(levels %in% .ard_design_variable_context)
  }, logical(1))
  if (any(reserved)) {
    .ard_stop("Variable `%s` has the reserved category level \"%s\".",
      names(which(reserved))[[1L]], .ard_design_variable_context)
  }
  pooled <- if (overall) .tlg_summary_compute(state$data, NULL, state)
  tested <- if (p) .tlg_summary_test(state, test)
  if (p) {
    # The test description travels as the label of the p-value result.
    is_p <- tested$ard$stat_name == "p.value"
    tested$ard$stat_label[is_p] <-
      unname(tested$annotations[tested$ard$variable[is_p]])
  }
  counted <- if (n) .tlg_summary_n(state)
  contrasted <- if (difference) {
    .tlg_summary_difference(grouped, state, reference, conf.level, method)
  }
  if (difference && is.null(reference)) reference <- grouped$groups$levels[[1L]]
  design <- .tlg_summary_design(by, grouped$groups,
    if (difference) reference, state$include, state$labels,
    state$continuous, grouped$categories)
  out <- rbind(design, grouped$ard, pooled$ard,
    tested$ard, counted, contrasted$ard)
  rownames(out) <- NULL
  out
}

#' Build the design rows of a summary ARD.
#' @noRd
.tlg_summary_design <- function(by, groups, reference, vars, labels,
                                continuous, categories) {
  labels <- unname(labels[vars])
  cat_vars <- rep(vars, lengths(categories[vars]))
  cats <- as.character(unlist(categories[vars], use.names = FALSE))
  rbind(
    .ard_design_groups(by, groups$levels, groups$n, reference),
    .ard_design_order(vars, labels, .ard_design_variable_context, labels),
    .ard_design_type(vars, labels, unname(continuous[vars])),
    .ard_design_order(cat_vars, unname(stats::setNames(labels, vars)[cat_vars]),
      cats, cats)
  )
}

#' Calculate contrasts from already computed summaries and eligible records.
#' @noRd
.tlg_summary_difference <- function(grouped, state, reference, conf.level,
                                    method = "newcombe") {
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

#' Identify design rows of an ARD.
#' @noRd
.tlg_design_rows <- function(ard) .ard_is_design(ard)

#' Read the summary design and result inventory stored in an ARD.
#'
#' Returns the metadata list used to render a summary: by, groups, variables,
#' continuous, labels, categories, overall, tests, test_stats, nonmissing and
#' contrasts. Every result and design row must be accounted for.
#' @noRd
.tlg_summary_spec <- function(ard) {
  if (!is.data.frame(ard)) {
    .ard_stop("`ard` must be a data frame from `ard_summary()`.")
  }
  ard <- .ard_restore_types(ard)
  problem <- .tlg_ard_problem(ard)
  if (!is.null(problem)) {
    .ard_stop("`ard` must be an ARD from `ard_summary()`: %s", problem)
  }
  if (!nrow(ard)) {
    .ard_stop("`ard` has no rows to display.")
  }
  info <- .ard_design_group_info(ard, "ard_summary")
  by <- info$group_var[[1L]]
  if (is.na(by)) by <- NULL
  if (any(!is.na(info$strata_var) | !is.na(info$strata_level)) ||
    (is.null(by) && !identical(info$group_level, "Overall"))) {
    .ard_stop("`ard` group design rows do not describe an `ard_summary()` result.")
  }
  variables <- .ard_design_order_info(ard, variables = TRUE)
  continuous <- .ard_design_type_info(ard)
  if (!nrow(variables) || is.null(continuous)) {
    .ard_stop("`ard` has no variable design rows; create it with `ard_summary()`.")
  }
  vars <- variables$variable
  if (anyDuplicated(vars) || !setequal(names(continuous), vars) ||
    any(!is.na(variables$strata_var) | !is.na(variables$strata_level))) {
    .ard_stop("`ard` variable design rows must list each variable once with its type.")
  }
  continuous <- continuous[vars]
  labels <- stats::setNames(variables$label, vars)
  rows <- .ard_design_order_info(ard)
  if (any(!rows$variable %in% vars[!continuous])) {
    .ard_stop("`ard` category order rows must belong to categorical variables.")
  }
  categories <- lapply(stats::setNames(vars, vars), function(v) {
    rows$context[rows$variable == v]
  })
  groups <- list(levels = info$group_level, n = as.integer(info$N))

  tests <- ard[ard$context %in% "test" & ard$group_var %in% by &
    is.na(ard$group_level), , drop = FALSE]
  annotations <- test_stats <- NULL
  if (nrow(tests)) {
    p <- tests[tests$stat_name == "p.value", , drop = FALSE]
    annotations <- stats::setNames(p$stat_label[match(vars, p$variable)], vars)
    if (anyNA(annotations)) {
      .ard_stop("`ard` has no p-value for `%s`.",
        vars[is.na(annotations)][[1L]])
    }
    test_stats <- split(tests$stat_name, tests$variable)
  }
  overall <- !is.null(by) && any(is.na(ard$group_var) &
    ard$group_level %in% "Overall" & ard$stat_name %in% "N" &
    !.ard_is_design(ard))
  reference <- if (any(info$reference)) info$group_level[info$reference]
  spec <- list(by = by, groups = groups, variables = vars,
    continuous = continuous, labels = labels, categories = categories,
    overall = overall, tests = annotations, test_stats = test_stats,
    nonmissing = any(ard$stat_name %in% "n_nonmiss"), reference = reference)
  spec$contrasts <- if (!is.null(reference)) .tlg_summary_contrast_spec(ard, spec)
  .tlg_check_summary_spec(ard, spec)
  spec
}

#' Rebuild difference column metadata and footnotes from stored results.
#' @noRd
.tlg_summary_contrast_spec <- function(ard, spec) {
  if (is.null(spec$by)) {
    .ard_stop("`ard` differences require a grouping column.")
  }
  arms <- spec$groups$levels
  reference <- spec$reference
  js <- setdiff(seq_along(arms), match(reference, arms))
  targets <- .tlg_summary_difference_targets(spec$variables, spec$continuous,
    spec$labels, spec$categories)
  rows <- ard[ard$group_var %in% spec$by & !is.na(ard$group_level) &
    startsWith(ard$context, "difference"), , drop = FALSE]
  estimates <- rows$stat_label[rows$stat_name == "estimate" &
    rows$context %in% .tlg_diff_context(targets[!targets$continuous, ,
      drop = FALSE])]
  method <- if (!length(estimates) ||
    all(estimates == .tlg_diff_methods[["newcombe"]])) {
    "newcombe"
  } else if (all(estimates == .tlg_diff_methods[["categorical"]])) {
    "wald"
  } else {
    .ard_stop("`ard` difference estimates must use one categorical interval method.")
  }
  columns <- lapply(js, function(j) {
    comparison <- sprintf("%s vs %s",
      .ard_group_label(ard, spec$by, arms[[j]]),
      .ard_group_label(ard, spec$by, reference))
    conf <- rows$stat_value[rows$group_level == arms[[j]] &
      rows$stat_name == "conf.level"]
    if (!length(conf)) {
      .ard_stop("`ard` has no difference results for `%s`.", comparison)
    }
    list(group_var = spec$by, arm = arms[[j]], comparison = comparison,
      conf.level = conf[[1L]], method = method)
  })
  names(columns) <- paste0("diff_", js)
  conf <- unique(vapply(columns, function(column) column$conf.level, numeric(1)))
  if (length(conf) != 1L) {
    .ard_stop("`ard` difference columns must share one confidence level.")
  }
  list(columns = columns,
    footnotes = .tlg_diff_footnotes(unique(.tlg_diff_method(targets)),
      method, conf))
}

#' Reconcile every stored result and design key with the summary design.
#' @noRd
.tlg_check_summary_spec <- function(ard, x) {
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
  is_design <- .tlg_design_rows(ard)
  results <- ard[!is_design, , drop = FALSE]
  observed <- .tlg_analysis_rows(results, required)
  if (nrow(results) != nrow(observed)) {
    extra <- !.ard_keys(results) %in% .ard_keys(required)
    row <- results[which(extra)[1L], , drop = FALSE]
    .ard_stop(paste(
      "`ard` contains a result not described by its design rows:",
      "`%s` for `%s` (group `%s`, context `%s`)."
    ), row$stat_name, row$variable, row$group_level, row$context)
  }
  design <- .tlg_summary_design(x$by, x$groups, x$reference, vars, x$labels,
    x$continuous, x$categories)
  joint <- ard$variable %in% "design" &
    ard$context %in% .ard_design_by_context
  strata_design <- ard$variable %in% "design" &
    ard$context %in% .ard_design_strata_context
  parts <- .ard_design_by_info(ard)
  if (nrow(parts) && (!all(parts$group_var %in% by) ||
    !setequal(parts$group_level, x$groups$levels))) {
    .ard_stop("`ard` joint group design rows must describe the summary groups.")
  }
  is_design <- is_design & !joint & !strata_design
  if (sum(is_design) != nrow(design) ||
    !setequal(.ard_keys(ard[is_design, , drop = FALSE]), .ard_keys(design))) {
    .ard_stop("`ard` contains design rows that do not describe an `ard_summary()` result.")
  }
  .tlg_check_summary_group_counts(results, x)
}

#' Validate comparison metadata and enumerate its keys without parsing labels.
#' @noRd
.tlg_summary_contrast_keys <- function(x) {
  computed <- x$contrasts
  if (is.null(computed)) return(NULL)
  columns <- computed$columns
  arms <- x$groups$levels
  targets <- .tlg_summary_difference_targets(x$variables, x$continuous,
    x$labels, x$categories)
  if (length(arms) < 2L || !NROW(targets)) {
    .ard_stop("`ard` differences need two groups and at least one variable.")
  }
  stats <- c(.tlg_diff_stats, "conf.level")
  do.call(rbind, lapply(columns, function(column) {
    .tlg_analysis_keys(x$by, column$arm,
      rep(targets$variable, each = length(stats)),
      rep(.tlg_diff_context(targets), each = length(stats)),
      rep(stats, nrow(targets)))
  }))
}

#' Reconcile stored group and pooled record counts against the summary ARD.
#' @noRd
.tlg_check_summary_group_counts <- function(ard, x) {
  by <- if (is.null(x$by)) NA_character_ else x$by
  verify <- function(group_var, levels, expected) {
    for (variable in x$variables) {
      if (x$continuous[[variable]]) {
        required <- .tlg_analysis_keys(group_var, levels, variable,
          rep("variable", length(levels)), rep("N", length(levels)))
        observed <- .tlg_analysis_rows(ard, required)$stat_value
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
        values <- .tlg_analysis_rows(ard, required)$stat_value
        observed <- colSums(matrix(values, nrow = per_group))
      }
      if (anyNA(observed) || !identical(as.numeric(observed),
        as.numeric(expected))) {
        .ard_stop(
          "`ard` group counts do not agree with the results for variable `%s`.",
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
  if (show && !available) {
    .ard_stop("`%s` results were not computed; request them in `ard_summary()`.",
      arg)
  }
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

#' Select required results by full key, rejecting incomplete results.
#' @noRd
.tlg_analysis_rows <- function(ard, required) {
  rows <- match(.ard_keys(required), .ard_keys(ard))
  if (anyNA(rows)) {
    key <- required[which(is.na(rows))[1L], , drop = FALSE]
    .ard_stop("`ard` is missing required statistic `%s` for `%s` (group `%s`, context `%s`).",
      key$stat_name, key$variable, key$group_level, key$context)
  }
  result <- ard[rows, , drop = FALSE]
  rownames(result) <- NULL
  result
}
