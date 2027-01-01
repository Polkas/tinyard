#' Display model coefficients
#'
#' Lays out the results of [ard_model()] with one row per model term, in
#' fit order, and columns for the estimate, its confidence interval, and the
#' p-value. It is a fixed layout over [tbl_from_ard()] and calculates
#' nothing: coefficients are shown on the scale stored in the ARD.
#'
#' @param ard Results from [ard_model()] for one fit. Raw data and ARDs from
#'   other engines are errors.
#' @param digits `NULL` (2 decimals) or one whole number from 0 to 15 for
#'   estimates and confidence limits. P-values keep the default bounded display of
#'   [tbl_from_ard()].
#' @param column_labels Optional character vector of headers named by the
#'   column keys `"estimate"`, `"ci"`, and `"p.value"`, or by their display
#'   column IDs `"result_1"`, `"result_2"`, and `"result_3"` (the IDs used by
#'   [modify_header()]). Columns not named keep their default header.
#' @details Term labels are the coefficient names stored in the ARD design
#'   rows, including the intercept; use [modify_header()] or
#'   [tbl_from_ard()] to relabel or select terms. Aliased terms show `"NE"`.
#'   The CI header uses the stored confidence level. Linear models
#'   (`"model:coefficient:response:student-t"`) show coefficients on the
#'   response scale with Student t intervals. Logistic models
#'   (`"model:coefficient:log-odds:wald-normal"`) show log-odds
#'   coefficients, not odds ratios, with normal Wald intervals; the
#'   estimate header and a footnote say so.
#'
#'   The result equals the corresponding [tbl_from_ard()] call with a
#'   `cells` map followed by [add_footnote()].
#'
#'   Headers do not include `"(N = x)"` by design: coefficients describe
#'   one fit, not treatment-arm columns, and the ARD stores no column
#'   population. To show the number of observations, add it with
#'   [modify_header()], for example
#'   `modify_header(result_1 = "Estimate\n(N = 254)")`, or with
#'   [add_footnote()].
#' @returns A `tinyard` table whose `ard` holds the displayed results at
#'   full precision.
#' @examples
#' fit <- stats::lm(BMIBL ~ TRT01P + AGE + SEX,
#'   data = subset(adsl, ITTFL == "Y"))
#' ard_model(fit) |> tbl_model()
#'
#' adsl$OLDER <- adsl$AGE >= 75
#' logistic <- stats::glm(OLDER ~ SEX + BMIBL, family = binomial, data = adsl)
#' tbl_model(ard_model(logistic, conf.level = 0.9), digits = 3)$table_body
#' @seealso [ard_model()] to compute the results; [tbl_from_ard()]
#' @md
#' @export
tbl_model <- function(ard, digits = NULL, column_labels = NULL) {
  source <- ard
  contexts <- c("model:coefficient:response:student-t",
    "model:coefficient:log-odds:wald-normal")
  ard <- .tbl_engine_ard(ard, "tbl_model", "ard_model", contexts)
  digits <- .tbl_digits(digits, 2)
  context <- intersect(contexts, ard$context)
  terms <- .ard_design_order_info(ard, variables = TRUE)
  if (!nrow(terms)) {
    .ard_stop("`ard` has no term order rows; recreate it with `ard_model()`.")
  }
  level <- unique(ard$stat_value[ard$context %in% context &
    ard$stat_name == "conf.level"])
  if (length(context) != 1L || length(level) != 1L ||
    anyDuplicated(terms$variable)) {
    .ard_stop("`ard` must hold the results of one `ard_model()` fit.")
  }
  logistic <- context == contexts[[2L]]
  ci <- sprintf("%s%% CI", format(100 * level))
  rows <- data.frame(variable = terms$variable, label = terms$label,
    template = "{estimate}", context = context, digits = NA_real_,
    row_type = "term",
    stringsAsFactors = FALSE)
  n <- nrow(rows)
  cells <- data.frame(row = rep(seq_len(n), 3L),
    column = rep(c("estimate", "ci", "p.value"), each = n),
    group_var = NA_character_, group_level = NA_character_, blank = FALSE,
    template = rep(c("{estimate}", "({conf.low}, {conf.high})",
      "{p.value}"), each = n),
    digits = rep(c(digits, digits, NA), each = n),
    stringsAsFactors = FALSE)
  labels <- .tbl_column_labels(c(
    estimate = if (logistic) "Estimate (log-odds)" else "Estimate",
    ci = ci, p.value = "p-value"
  ), .tbl_column_keys(c("estimate", "ci", "p.value"), column_labels))
  note <- if (logistic) {
    sprintf(paste("Logistic regression coefficients on the log-odds scale",
      "(not odds ratios); %s: Wald interval using the normal",
      "distribution."), ci)
  } else {
    sprintf(paste("Linear regression coefficients; %s uses Student t with",
      "the residual degrees of freedom."), ci)
  }
  tbl_from_ard(source, rows, column_labels = labels, stub_label = "Term",
    cells = .ard_to_wire(cells)) |>
    add_footnote(note)
}
