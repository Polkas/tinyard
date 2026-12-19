#' Check that a column is a supported ANCOVA model term.
#' @noRd
.ard_ancova_supported <- function(x) {
  .tlg_numeric_vector(x) || is.factor(x) || is.character(x) || is.logical(x)
}

#' Resolve display labels for described columns.
#' @noRd
.ard_ancova_labels <- function(data, describe) {
  labels <- names(describe)
  if (is.null(labels)) labels <- rep("", length(describe))
  labels[is.na(labels)] <- ""
  for (i in which(!nzchar(labels))) {
    label <- attr(data[[describe[[i]]]], "label", exact = TRUE)
    labels[[i]] <- if (.tlg_text_vector(label) && length(label) == 1L &&
      nzchar(label)) {
      label
    } else {
      describe[[i]]
    }
  }
  labels
}

#' Fit one ANCOVA analysis set and return its ARD rows.
#' @noRd
.ard_ancova_fit <- function(inputs, described, labels, response, by,
                            reference, weights, conf.level, strata_var,
                            strata_level) {
  keep <- do.call(stats::complete.cases, unname(lapply(inputs, function(z) {
    if (is.factor(z)) as.character(z) else z
  })))
  if (!any(keep)) .ard_stop("The complete-case analysis set is empty.")
  inputs <- lapply(inputs, function(z) z[keep])
  described <- lapply(described, function(z) z[keep])
  finite <- vapply(c(inputs, described), function(z) {
    !is.numeric(z) || all(is.finite(z) | is.na(z))
  }, logical(1))
  if (!all(finite)) {
    .ard_stop("Analysis-set values in `%s` must be finite.",
      names(finite)[which(!finite)[1L]])
  }
  treatment <- as.character(inputs[[2L]])
  arms <- .ard_levels(inputs[[2L]])
  arms <- arms[arms %in% treatment]
  if (length(arms) < 2L) {
    .ard_stop("ANCOVA requires at least two observed treatment arms.")
  }
  if (!reference %in% arms) {
    .ard_stop("`reference` arm \"%s\" is not observed in the analysis set.",
      reference)
  }

  analysis <- data.frame(.response = inputs[[1L]],
    .treatment = factor(treatment, levels = arms)
  )
  x <- inputs[-c(1L, 2L)]
  # Constant covariates are aliased with the intercept and add no term.
  x <- x[vapply(x, function(z) length(unique(z)) > 1L, logical(1))]
  for (i in seq_along(x)) {
    analysis[[paste0(".cov", i)]] <- if (is.numeric(x[[i]])) {
      x[[i]]
    } else {
      factor(x[[i]])
    }
  }
  fit <- stats::lm(.response ~ ., data = analysis, na.action = stats::na.fail,
    x = TRUE
  )
  beta <- stats::coef(fit)
  if (fit$rank < length(beta)) {
    .ard_stop("ANCOVA requires a full-rank model; check for confounded or redundant terms.")
  }
  df <- stats::df.residual(fit)
  if (df <= 0) {
    .ard_stop("ANCOVA requires positive residual degrees of freedom.")
  }
  # Same tolerance as summary.lm()'s "essentially perfect fit" warning.
  fitted <- stats::fitted(fit)
  if (sum(stats::residuals(fit)^2) / df <
    (mean(fitted)^2 + stats::var(fitted)) * 1e-30) {
    .ard_stop("ANCOVA requires positive residual variance; the model fits the response exactly.")
  }

  # LS-mean design rows: numeric covariates at their means (colMeans), factor
  # covariates at observed proportions (colMeans) or, for "equal", the
  # average coding over observed levels. For additive models this equals
  # averaging predictions over the full reference grid.
  design <- fit$x
  term <- attr(design, "assign")
  marginal <- colMeans(design)
  if (weights == "equal") {
    for (i in seq_along(x)) {
      z <- analysis[[i + 2L]]
      if (!is.factor(z)) next
      columns <- term == i + 1L
      marginal[columns] <- colMeans(design[match(levels(z), z), columns,
        drop = FALSE
      ])
    }
  }
  grid <- matrix(marginal, nrow = length(arms), ncol = length(marginal),
    byrow = TRUE
  )
  grid[, term == 1L] <- design[match(arms, treatment), term == 1L,
    drop = FALSE
  ]

  covariance <- stats::vcov(fit)
  critical <- -stats::qt((1 - conf.level) / 2, df)
  contrast <- function(L, what) {
    estimate <- sum(L * beta)
    variance <- drop(L %*% covariance %*% L)
    if (!is.finite(estimate) || !is.finite(variance) || variance <= 0) {
      .ard_stop("ANCOVA %s has non-finite or non-positive variance.", what)
    }
    se <- sqrt(variance)
    statistic <- estimate / se
    c(estimate = estimate, std.error = se,
      conf.low = estimate - critical * se,
      conf.high = estimate + critical * se,
      conf.level = conf.level, parameter = df, statistic = statistic,
      p.value = 2 * stats::pt(-abs(statistic), df))
  }

  row <- function(...) {
    .ard_row(..., strata_var = strata_var, strata_level = strata_level)
  }
  index <- match(treatment, arms)
  rows <- lapply(seq_along(described), function(j) {
    values <- vapply(seq_along(arms), function(i) {
      z <- described[[j]][index == i]
      z <- z[!is.na(z)]
      c(n = length(z),
        mean = if (length(z)) mean(z) else NA_real_,
        sd = if (length(z) > 1L) stats::sd(z) else NA_real_)
    }, numeric(3L))
    row(by, rep(arms, each = 3L), names(described)[[j]], labels[[j]],
      "ancova:descriptive", c("n", "mean", "sd"), c("n", "Mean", "SD"),
      as.vector(values), c("integer", "decimal", "decimal"))
  })
  n <- tabulate(index, length(arms))
  for (i in seq_along(arms)) {
    z <- contrast(grid[i, ], paste("LS mean for arm", arms[[i]]))
    rows[[length(rows) + 1L]] <- row(by, arms[[i]], response, response,
      paste0("ancova:lsmean:", weights),
      c("n", names(z)[1:6]),
      c("Complete-case observations", "Estimate", "Standard error",
        "CI lower limit", "CI upper limit", "Confidence level",
        "Degrees of freedom"),
      c(n[[i]], z[1:6]), c("integer", rep("decimal", 5L), "integer"))
  }
  ref <- match(reference, arms)
  for (i in setdiff(seq_along(arms), ref)) {
    z <- contrast(grid[i, ] - grid[ref, ],
      paste("difference", arms[[i]], "vs", reference))
    rows[[length(rows) + 1L]] <- row(by, arms[[i]],
      response, response, "ancova:difference", names(z),
      c("Estimate", "Standard error", "CI lower limit", "CI upper limit",
        "Confidence level", "Degrees of freedom", "t statistic", "p-value"),
      z, c(rep("decimal", 5L), "integer", "decimal", "pvalue"))
  }

  reduced <- stats::lm(.response ~ . - .treatment, data = analysis,
    na.action = stats::na.fail
  )
  test <- stats::anova(reduced, fit)
  values <- c(p.value = test[["Pr(>F)"]][[2L]], statistic = test$F[[2L]],
    parameter_1 = test$Df[[2L]], parameter_2 = test$Res.Df[[2L]])
  if (!all(is.finite(values))) {
    .ard_stop("The ANCOVA treatment F test is not finite.")
  }
  rows[[length(rows) + 1L]] <- row(by, NA_character_, response, response,
    "ancova:test", names(values),
    c("p-value", "F", "num df", "denom df"),
    values, c("pvalue", "decimal", "integer", "integer"))
  # Layout metadata: arm order, analysis-set N and the explicit reference.
  rows[[length(rows) + 1L]] <- .ard_design_groups(by, arms, n, reference,
    strata_var = strata_var, strata_level = strata_level)
  rows[[length(rows) + 1L]] <- .ard_design_order(names(described), labels,
    .ard_design_variable_context, labels, strata_var = strata_var,
    strata_level = strata_level)
  do.call(rbind, rows)
}

#' Compute adjusted means and treatment differences from an ANCOVA
#'
#' Fits a fixed-effects analysis of covariance with base R
#' `stats::lm(response ~ treatment + covariates)`, optionally separately for
#' each observed stratum tuple, and returns least-squares (LS) means, treatment differences
#' versus a reference arm, an overall treatment F test, and optional
#' descriptive summaries as flat numeric ARD rows.
#'
#' @param data A data frame with one row per subject per analysis record.
#'   Select the population and parameter before calling.
#' @param by Name of one factor, character, logical, or numeric treatment
#'   column. Unlike the descriptive producers, `by` is required: the model
#'   estimates treatment effects and does not support joint grouping; use
#'   additional columns as covariates when appropriate. It follows `data`
#'   positionally, as in every other `ard_*()` producer.
#' @param response Name of a numeric response column.
#' @param covariates Optional character vector of numeric, factor, character,
#'   or logical covariate column names, entered additively.
#' @param reference Optional label of the reference arm; a length-1 non-missing
#'   numeric or logical value is converted with `as.character()` (e.g. `2`
#'   for a numeric `by`). Defaults to the first
#'   observed arm (factor level order, otherwise sorted order) in the first
#'   stratum. It must be observed in every stratum's analysis set.
#' @param strata Optional character vector of stratum columns. One independent
#'   model is fitted per observed tuple (factor level order, otherwise sorted
#'   order); missing values form a stratum.
#' @param describe Optional character vector of numeric column names to
#'   summarise (n, mean, SD) per arm over each analysis set. Names, when
#'   supplied, are display labels; otherwise the column's `"label"`
#'   attribute or its name is used.
#' @param weights Weighting of categorical covariate levels for LS means:
#'   `"equal"` (each observed level weighted equally; the usual LS-means
#'   default, as in emmeans) or `"proportional"` (observed level proportions
#'   in the analysis set).
#' @param conf.level Confidence level, strictly between 0 and 1.
#' @returns A canonical ARD data frame with `group1 = by` on grouped rows.
#'   With `strata`, numbered `strata` selectors identify the analysis tuple.
#'   Contexts:
#'   * `"ancova:descriptive"`: `variable` is the described column,
#'     `variable_label` its display label; per arm `n`, `mean`, `sd` of the
#'     non-missing values in the analysis set (`NA` when unavailable).
#'   * `"ancova:lsmean:equal"` or `"ancova:lsmean:proportional"` (per
#'     `weights`): per arm `n` (analysis-set observations), `estimate`,
#'     `std.error`, `conf.low`, `conf.high`, `conf.level`, `parameter`
#'     (residual df).
#'   * `"ancova:difference"`: `group1_level` identifies the comparison arm;
#'     `estimate`, `std.error`, `conf.low`, `conf.high`, `conf.level`,
#'     `parameter` (residual df), `statistic` (t), `p.value`.
#'   * `"ancova:test"`: `group1_level` missing; `p.value`, `statistic` (F),
#'     `parameter_1` (numerator df), `parameter_2` (denominator df) from
#'     `anova()` of the model without versus with treatment.
#'
#'   * `"design:group"`: `variable` `"design"`; per arm (and stratum) the
#'     display `order`, the analysis-set `N`, and `reference` (1 for the
#'     reference arm, otherwise 0), so [tbl_ancova()] never infers the
#'     reference from comparison labels.
#'   * `"design:variable"`: one `order` row per `describe` column (per
#'   stratum), giving its display order and label.
#'   * `"design:strata"`: one `strata_order` row per observed tuple, giving
#'   its display order.
#'
#'   All values are unrounded.
#' @details The analysis set (per stratum) is the complete cases across
#'   `response`, `by`, and `covariates`; missing values in `describe` columns
#'   do not remove observations. Non-finite analysis-set values are errors.
#'   Constant covariates contribute no model term. Numeric covariates are
#'   fixed at their analysis-set means. Intervals and two-sided p-values use
#'   Student t with the residual degrees of freedom and `stats::vcov()`; no
#'   multiplicity adjustment is applied.
#'
#'   The model assumes homoscedastic normal errors and no
#'   treatment-by-covariate interaction. Separate fits per stratum are not a
#'   mixed model for repeated measures (MMRM) and make no allowance for
#'   missing-data mechanisms beyond complete cases. Rank-deficient fits,
#'   fewer than two observed arms, non-positive residual degrees of freedom,
#'   and zero residual variance are errors; errors within a stratum name it.
#'   Treatment differences do not depend on `weights` in this additive
#'   model; only LS means do, so the weighting is encoded in their context.
#'   The `ancova:*` contexts are tinyard-internal result names, not a
#'   mapping to CDISC Analysis Results Standard (ARS) identifiers.
#' @examples
#' # Efficacy population, ADAS-Cog at Week 8, one LOCF record per subject.
#' wk8 <- adqs[adqs$EFFFL == "Y" & adqs$PARAMCD == "ADASCOG" &
#'   adqs$AVISIT == "Week 8" & adqs$ANL02FL == "Y", ]
#' results <- ard_ancova(wk8,
#'   by = "TRT01P", response = "CHG", covariates = "BASE",
#'   reference = "Placebo", describe = c("BASE", "CHG")
#' )
#' subset(results, context == "ancova:difference")
#'
#' # Parity with base R: the difference equals the treatment coefficient.
#' fit <- stats::lm(CHG ~ TRT01P + BASE, data = wk8)
#' est <- subset(results, context == "ancova:difference" &
#'   stat_name == "estimate")$stat_value
#' stopifnot(isTRUE(all.equal(est, unname(stats::coef(fit)[2:3]))))
#'
#' # One fit per post-baseline visit, observed records only.
#' observed <- adqs[adqs$EFFFL == "Y" & adqs$PARAMCD == "ADASCOG" &
#'   adqs$AVISITN > 0 & adqs$ANL01FL == "Y", ]
#' by_visit <- ard_ancova(observed, by = "TRT01P", response = "CHG",
#'   covariates = "BASE", reference = "Placebo", strata = "AVISIT")
#' subset(by_visit, context == "ancova:difference" & stat_name == "estimate",
#'   select = c(strata1_level, group1_level, stat_value))
#'
#' # Display the established ANCOVA layout.
#' tbl_ancova(results)
#' @seealso [tbl_ancova()] to display the results; [ard_model()]
#' @md
#' @export
ard_ancova <- function(data, by, strata = NULL, response, covariates = NULL,
                       reference = NULL, describe = NULL,
                       weights = c("equal", "proportional"),
                       conf.level = 0.95) {
  .ard_check_data(data)
  if (missing(by) || is.null(by)) {
    .ard_stop("`by` must name the treatment column; `ard_ancova()` estimates treatment effects.")
  }
  if (!is.character(by) || length(by) != 1L || is.na(by) || !nzchar(by)) {
    .ard_stop(paste(
      "`by` must name one treatment column; use covariates to adjust for",
      "additional columns in `ard_ancova()`."
    ))
  }
  if (missing(response)) {
    .ard_stop("`response` must name a numeric column.")
  }
  y <- .ard_column(data, response, "response")
  treatment <- .ard_column(data, by, "by")
  if (!nzchar(response) || !.tlg_numeric_vector(y)) {
    .ard_stop("`response` must name a numeric column.")
  }
  if (!nzchar(by) || response == by || !.ard_ancova_supported(treatment)) {
    .ard_stop("`by` must name a factor, character, logical, or numeric column other than `response`.")
  }
  if (is.null(covariates)) covariates <- character()
  if (!.tlg_text_vector(covariates) || any(!nzchar(covariates)) ||
    anyDuplicated(covariates) || !all(covariates %in% names(data)) ||
    any(covariates %in% c(response, by))) {
    .ard_stop("`covariates` must contain distinct column names other than `response` and `by`.")
  }
  x <- lapply(covariates, function(v) .ard_column(data, v, "covariates"))
  if (!all(vapply(x, .ard_ancova_supported, logical(1)))) {
    .ard_stop("Covariates must be numeric, factor, character, or logical.")
  }
  if (!is.null(strata) && (!.tlg_text_vector(strata) ||
    !length(strata) || any(!nzchar(strata)) || anyDuplicated(strata) ||
    !all(strata %in% names(data)) ||
    any(strata %in% c(response, by, covariates)))) {
    .ard_stop("`strata` must name distinct columns other than `response`, `by`, and `covariates`.")
  }
  if (is.null(describe)) describe <- character()
  if (!.tlg_text_vector(describe) || any(!nzchar(describe)) ||
    anyDuplicated(describe) || !all(describe %in% names(data)) ||
    any(describe %in% c(by, strata))) {
    .ard_stop("`describe` must contain distinct column names other than `by` and `strata`.")
  }
  described <- lapply(describe, function(v) .ard_column(data, v, "describe"))
  if (!all(vapply(described, .tlg_numeric_vector, logical(1)))) {
    .ard_stop("`describe` columns must be numeric.")
  }
  labels <- .ard_ancova_labels(data, describe)
  names(described) <- unname(describe)
  choices <- c("equal", "proportional")
  if (identical(weights, choices)) weights <- choices[[1L]]
  if (!.tlg_text_vector(weights) || length(weights) != 1L ||
    !weights %in% choices) {
    .ard_stop('`weights` must be "equal" or "proportional".')
  }
  if (!.tlg_numeric_vector(conf.level) || length(conf.level) != 1L ||
    !is.finite(conf.level) || conf.level <= 0 || conf.level >= 1) {
    .ard_stop("`conf.level` must be one number between 0 and 1.")
  }

  inputs <- c(stats::setNames(list(y, treatment), c(response, by)),
    stats::setNames(x, covariates))
  strata_info <- .ard_strata_tuples(data, strata, by,
    list(index = rep.int(1L, nrow(data))))
  sets <- if (is.null(strata)) {
    list(rep(TRUE, nrow(data)))
  } else {
    lapply(seq_along(strata_info$levels), function(i) {
      strata_info$index == i
    })
  }
  if (!length(sets)) .ard_stop("`strata` has no observed tuples.")
  if (is.null(reference)) {
    complete <- do.call(stats::complete.cases, unname(lapply(inputs,
      function(z) if (is.factor(z)) as.character(z) else z)))
    arms <- .ard_levels(treatment)
    first <- complete & sets[[1L]]
    # An empty first stratum fails later with an error naming that stratum.
    if (!any(first)) first <- complete
    reference <- arms[arms %in% as.character(treatment[first])][1L]
  }
  if (is.atomic(reference) && is.null(dim(reference)) &&
    length(reference) == 1L && !is.na(reference)) {
    reference <- as.character(reference)
  }
  if (!.tlg_text_vector(reference) || length(reference) != 1L ||
    !reference %in% as.character(treatment)) {
    .ard_stop("`reference` must match one observed treatment arm.")
  }

  rows <- lapply(seq_along(sets), function(i) {
    fit <- function() {
      .ard_ancova_fit(lapply(inputs, function(z) z[sets[[i]]]),
        lapply(described, function(z) z[sets[[i]]]), labels, response, by,
        reference, weights, conf.level,
        if (is.null(strata)) NA_character_ else strata[[1L]],
        if (is.null(strata)) NA_character_ else as.character(i))
    }
    if (is.null(strata)) {
      return(fit())
    }
    tryCatch(fit(), error = function(e) {
      selector <- unlist(strata_info$pairs[i, , drop = FALSE],
        use.names = FALSE)
      where <- paste0(selector[seq(1L, length(selector), 2L)], " = ",
        ifelse(is.na(selector[seq(2L, length(selector), 2L)]), "NA",
          encodeString(selector[seq(2L, length(selector), 2L)], quote = '"')),
        collapse = ", ")
      .ard_stop("In stratum %s: %s", where, conditionMessage(e))
    })
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  if (!is.null(strata)) {
    out <- .ard_strata_to_wire(out, joint = NULL, k = 1L, strata_info)
    out <- .ard_wire_strata_order(out)
  } else {
    out <- .ard_to_wire(out)
  }
  out
}
