#' Extract coefficients in fit order, retaining explicit missing rows for aliases.
#' @noRd
.ard_model_estimates <- function(model) {
  coef <- stats::coef(model)
  term <- names(coef)
  keep <- !is.na(coef)
  if (!any(keep)) {
    .ard_stop("`ard_model()` requires at least one estimable coefficient.")
  }
  if (length(term) != length(coef) || anyNA(term) || any(!nzchar(term)) ||
    anyDuplicated(term)) {
    .ard_stop("`ard_model()` requires unique, nonempty coefficient names.")
  }

  stat <- c("estimate", "std.error", "p.value")
  values <- stats::coef(summary(model))[term[keep], c(1L, 2L, 4L),
    drop = FALSE
  ]
  if (!all(is.finite(values))) {
    .ard_stop("`ard_model()` requires finite estimates, standard errors and p-values.")
  }
  result <- matrix(NA_real_, length(term), length(stat),
    dimnames = list(term, stat)
  )
  result[keep, ] <- values
  result
}

# A main-effect coefficient of a factor, character, or logical variable is
# named by pasting the variable and its level ("TRT01PPlacebo"); label it
# "TRT01P: Placebo". Other coefficients (intercept, numeric terms,
# interactions, transformed terms) keep their names.
#' Readable labels for coefficient names, from the fit's factor levels.
#' @noRd
.ard_model_labels <- function(model, terms) {
  labels <- terms
  assign <- model$assign
  glm <- identical(class(model), c("glm", "lm"))
  if (glm && is.null(assign)) {
    design <- model[["x"]]
    standard_contrasts <- c("contr.treatment", "contr.SAS", "contr.sum",
      "contr.helmert", "contr.poly")
    can_rebuild <- all(vapply(model$contrasts, function(x) {
      is.matrix(x) || (is.character(x) && length(x) == 1L &&
        !is.na(x) && x %in% standard_contrasts)
    }, logical(1)))
    if (is.null(design) && !is.null(model[["model"]]) && can_rebuild) {
      design <- stats::model.matrix(model)
    }
    if (identical(colnames(design), names(stats::coef(model)))) {
      assign <- attr(design, "assign")
    }
  }
  term_labels <- attr(stats::terms(model), "term.labels")
  classes <- attr(stats::terms(model), "dataClasses")
  levels <- model$xlevels
  if (is.null(assign) || length(assign) != length(stats::coef(model))) {
    return(labels)
  }
  source <- c("", term_labels)[assign + 1L][match(terms, names(stats::coef(model)))]
  for (i in seq_along(terms)) {
    variable <- source[[i]]
    if (is.na(variable) || !nzchar(variable)) next
    contrast <- model$contrasts[[variable]]
    if (glm && (!identical(make.names(variable), variable) ||
      (!identical(contrast, "contr.treatment") &&
        !identical(contrast, "contr.SAS")))) next
    choices <- levels[[variable]]
    if (identical(unname(classes[variable]), "logical")) {
      choices <- c("FALSE", "TRUE")
    }
    level <- substring(terms[[i]], nchar(variable) + 1L)
    if (startsWith(terms[[i]], variable) && level %in% choices) {
      labels[[i]] <- paste0(variable, ": ", level)
    }
  }
  labels
}

#' Record base-R fit statistics without backend likelihood reconstruction.
#' @noRd
.ard_model_gof <- function(model) {
  values <- c(
    nobs = stats::nobs(model), AIC = stats::AIC(model),
    BIC = stats::BIC(model), logLik = as.numeric(stats::logLik(model))
  )
  .ard_row(
    NA_character_, NA_character_, "model", "Model fit", "model:gof",
    names(values), c("Observations", "AIC", "BIC", "Log likelihood"), values,
    c("integer", rep("decimal", 3L))
  )
}

#' Extract numeric analysis results from one fitted model
#'
#' @param model One fitted univariate \code{stats::lm()} or converged,
#'   non-boundary \code{stats::glm()} with the binomial family, logit link,
#'   and unit prior weights. Grouped binomial counts with more than one trial
#'   per row, other links and families, subclasses (including \code{aov} and
#'   multivariate \code{lm}), and lists of models are not supported. The fit
#'   must have positive residual degrees of freedom and at least one
#'   estimable coefficient.
#' @param conf.level Confidence level, strictly between 0 and 1.
#' @details Uses base R only. Unformatted coefficients, standard errors and
#'   p-values come from \code{stats::coef(summary(model))}; non-finite
#'   results for estimable terms are errors. Goodness-of-fit statistics always come directly
#'   from \code{stats::nobs()}, \code{stats::AIC()}, \code{stats::BIC()},
#'   and \code{stats::logLik()} on the fitted object, not from a backend's
#'   reconstructed likelihood. The fit is not changed or refitted.
#'
#'   Coefficients and standard errors are on the response scale for
#'   linear models and the log-odds scale for logistic models. These are
#'   fitted regression coefficients, not odds ratios, marginal effects,
#'   contrasts, or adjusted means. Intervals use the fitted model's
#'   standard errors: Student t with residual degrees of freedom for
#'   \code{lm}, and normal Wald for logistic \code{glm}. In particular,
#'   logistic intervals are not profile-likelihood intervals.
#'
#' @returns A flat ARD data frame as in \code{\link{ard_continuous}},
#'   without group or stratum pairs. \code{variable} is the exact coefficient
#'   name (including the intercept, if fitted); \code{context} identifies
#'   scale and interval method as \code{"model:coefficient:response:student-t"}
#'   or \code{"model:coefficient:log-odds:wald-normal"}. Each term has
#'   unrounded \code{estimate}, \code{std.error}, \code{p.value},
#'   \code{conf.low}, \code{conf.high}, and \code{conf.level} rows. Aliased
#'   terms retain their rows with missing results except for the confidence
#'   level. \code{fmt_fn} is \code{"pvalue"} for \code{p.value} rows and
#'   \code{"decimal"} for the other coefficient rows. Fit-level \code{nobs}, \code{AIC}, \code{BIC}, and \code{logLik}
#'   rows use \code{variable = "model"} and \code{context = "model:gof"}.
#'   Layout rows with \code{context = "design:variable"} and
#'   \code{stat_name = "order"} give the display order (fit order) and
#'   label of each term, so \code{\link{tbl_model}()} lists terms without
#'   relying on row order. Labels (\code{variable_label} and the layout
#'   labels) name a factor, character, or logical main-effect level as
#'   \code{"variable: level"}, for example \code{"TRT01P: Xanomeline Low
#'   Dose"} for the coefficient \code{"TRT01PXanomeline Low Dose"}; other
#'   terms are labelled by their coefficient name.
#'   For logistic models, readable labels require named base-R treatment
#'   contrasts and a saved model matrix or model frame. Raw names are
#'   retained when the model uses a custom named contrast function and no
#'   model matrix was saved.
#'   The result key is local to this one fit; it does not identify fits
#'   across calls.
#' @examples
#' fit <- stats::lm(mpg ~ wt + am, data = datasets::mtcars)
#' results <- ard_model(fit, conf.level = 0.90)
#' subset(results, variable == "wt")
#' tbl_model(results)
#'
#' # Logistic regression on the shipped subject-level data.
#' adsl$OLDER <- adsl$AGE >= 75
#' tbl_model(ard_model(stats::glm(OLDER ~ SEX + BMIBL, family = binomial,
#'   data = adsl)))
#' @seealso \code{\link{tbl_model}} to display the results.
#' @export
ard_model <- function(model, conf.level = 0.95) {
  glm <- identical(class(model), c("glm", "lm"))
  if (!glm && !identical(class(model), "lm")) {
    .ard_stop("`model` must be a fitted `stats::lm()` or binomial-logit `stats::glm()`.")
  }
  if (glm) {
    family <- stats::family(model)
    if (!identical(family$family, "binomial") || !identical(family$link, "logit")) {
      .ard_stop("`ard_model()` only supports `glm` fits with the binomial family and logit link.")
    }
    if (!isTRUE(model$converged) || isTRUE(model$boundary)) {
      .ard_stop("`ard_model()` requires a converged, non-boundary `glm` fit.")
    }
    # Use the weights of the fitted rows, not the NA-padded accessor.
    w <- model$prior.weights
    if (!length(w) || !isTRUE(all(w == 1))) {
      .ard_stop("`ard_model()` requires unit prior weights for binomial fits.")
    }
  }
  df <- stats::df.residual(model)
  if (length(df) != 1L || !is.finite(df) || df <= 0) {
    .ard_stop("`ard_model()` requires positive residual degrees of freedom.")
  }
  if (!.tlg_numeric_vector(conf.level) || length(conf.level) != 1L ||
    !is.finite(conf.level) || conf.level <= 0 || conf.level >= 1) {
    .ard_stop("`conf.level` must be one number between 0 and 1.")
  }
  co <- .ard_model_estimates(model)
  alpha <- (1 - conf.level) / 2
  critical <- if (glm) -stats::qnorm(alpha) else -stats::qt(alpha, df)
  half <- critical * co[, "std.error"]
  values <- cbind(
    co,
    conf.low = co[, "estimate"] - half,
    conf.high = co[, "estimate"] + half,
    conf.level = conf.level
  )
  context <- if (glm) {
    "model:coefficient:log-odds:wald-normal"
  } else {
    "model:coefficient:response:student-t"
  }
  terms <- rownames(co)
  labels <- .ard_model_labels(model, terms)
  term <- rep(terms, each = ncol(values))
  rows <- .ard_row(
    NA_character_, NA_character_, term,
    rep(labels, each = ncol(values)), context, colnames(values),
    c("Estimate", "Standard error", "p-value", "CI lower limit",
      "CI upper limit", "Confidence level"),
    as.vector(t(values)),
    rep(ifelse(colnames(values) == "p.value", "pvalue", "decimal"), nrow(values))
  )
  .ard_to_wire(rbind(rows, .ard_model_gof(model),
    .ard_design_order(terms, terms, .ard_design_variable_context, labels)))
}
