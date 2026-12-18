# Hypothesis test registry: one entry per test ID.
#
# To add a test, append one entry below:
#   fun:    name of the exported stats function to call, or of an
#           internal tinyard function when `internal = TRUE`.
#   internal: optional; TRUE looks `fun` up in the tinyard namespace and
#           takes the user-settable options from its own formals.
#   design: a key of `.tlg_test_designs`; it builds the data arguments of
#           the call from the analysis population and fixes whether the
#           response is "continuous" or "categorical" (see
#           `.tlg_design_response`). A new design needs one function there,
#           its response type and any options it consumes itself
#           (`.tlg_design_options`, for example `strata`).
#   fixed:  options the ID pins (for example `var.equal`); users may not
#           override them.
# Users may set the other formals of the function (for a stats function, its
# default S3 method when one exists), except those the design supplies and
# `.tlg_test_reserved`; `seed` is added when `simulate.p.value` is a formal.
# Then document the ID in the roxygen help for ard_summary() (`test`) and add a test against
# base R in tests/tinytest/test-hypothesis.R.
.tlg_tests <- list(
  t.test = list(
    fun = "t.test", design = "two_sample",
    fixed = list(var.equal = FALSE)
  ),
  student = list(
    fun = "t.test", design = "two_sample",
    fixed = list(var.equal = TRUE)
  ),
  wilcox.test = list(
    fun = "wilcox.test", design = "two_sample",
    fixed = list()
  ),
  brunner.munzel = list(
    fun = ".tlg_brunner_munzel", design = "two_sample",
    fixed = list(), internal = TRUE
  ),
  kruskal.test = list(
    fun = "kruskal.test", design = "k_sample",
    fixed = list()
  ),
  oneway.test = list(
    fun = "oneway.test", design = "formula",
    fixed = list(var.equal = FALSE)
  ),
  mantelhaen.test = list(
    fun = "mantelhaen.test", design = "stratified",
    fixed = list()
  ),
  chisq.test = list(
    fun = "chisq.test", design = "contingency",
    fixed = list()
  ),
  fisher.test = list(
    fun = "fisher.test", design = "contingency",
    fixed = list()
  )
)

# Welch's t-test compares two arms; Welch's one-way ANOVA extends it to more.
.tlg_test_defaults <- c(
  continuous = "t.test", continuous_k = "oneway.test",
  categorical = "fisher.test"
)

# Formals that do not describe an arm comparison of the analysis population.
.tlg_test_reserved <- c(
  "x", "y", "z", "g", "...", "p", "rescale.p",
  "subset", "na.action"
)

.tlg_design_response <- c(
  two_sample = "continuous", k_sample = "continuous",
  formula = "continuous", contingency = "categorical",
  stratified = "categorical"
)

# Options a design consumes itself instead of passing to the stats call.
.tlg_design_options <- list(two_sample = "pair", stratified = "strata")

# Each design receives the eligible response, the arm factor with unused
# levels dropped and the matching rows of `data`, and returns the data
# arguments of the stats call. Paired designs receive missing responses so
# they can exclude an incomplete pair without losing its key validation.
.tlg_test_designs <- list(
  two_sample = function(value, group, options, fail, rows) {
    if (isTRUE(options[["paired"]])) {
      pair <- rows[[options[["pair"]]]]
      if (anyNA(pair)) {
        fail("Pair identifiers must be non-missing.")
      }
      if (nlevels(group) != 2L) {
        fail("A paired test requires exactly two arms.")
      }
      pair_id <- as.character(pair)
      arm_id <- as.character(group)
      pairs <- unique(pair_id)
      counts <- table(
        factor(pair_id, levels = pairs),
        factor(arm_id, levels = levels(group))
      )
      if (anyDuplicated(data.frame(pair_id, arm_id))) {
        fail("Each pair must have at most one observation per arm.")
      }
      if (any(counts != 1L)) {
        fail("Every pair must have exactly one observation in each arm.")
      }
      first <- match(pairs, pair_id[arm_id == levels(group)[[1L]]])
      second <- match(pairs, pair_id[arm_id == levels(group)[[2L]]])
      x <- value[arm_id == levels(group)[[1L]]][first]
      y <- value[arm_id == levels(group)[[2L]]][second]
      complete <- !is.na(x) & !is.na(y)
      if (!all(is.finite(x[complete])) || !all(is.finite(y[complete]))) {
        fail("The response must be finite.")
      }
      return(list(x = x[complete], y = y[complete]))
    }
    if (!is.null(options[["pair"]])) {
      fail("`pair` is only valid with `paired = TRUE`.")
    }
    if (nlevels(group) != 2L) {
      fail("Requires exactly two arms with complete observations.")
    }
    samples <- split(value, group)
    list(x = samples[[1L]], y = samples[[2L]])
  },
  k_sample = function(value, group, options, fail, rows) {
    if (nlevels(group) < 2L) {
      fail("Requires at least two arms with complete observations.")
    }
    list(x = unname(split(value, group)))
  },
  formula = function(value, group, options, fail, rows) {
    if (nlevels(group) < 2L) {
      fail("Requires at least two arms with complete observations.")
    }
    list(formula = value ~ group, data = data.frame(value, group))
  },
  contingency = function(value, group, options, fail, rows) {
    counts <- table(
      response = factor(value, levels = .ard_levels(value)),
      arm = group
    )
    if (any(dim(counts) < 2L)) {
      fail(
        "Requires at least two arms and two response levels with ",
        "complete observations."
      )
    }
    if (any(dim(counts) != 2L) &&
      any(c("alternative", "or") %in% names(options))) {
      fail("`alternative` and `or` apply only to a 2 x 2 table.")
    }
    list(x = counts)
  },
  stratified = function(value, group, options, fail, rows) {
    name <- options[["strata"]]
    if (!is.character(name) || length(name) != 1L || is.na(name) ||
      !name %in% names(rows)) {
      fail("Requires a `strata` option naming one column of `data`.")
    }
    strata <- factor(rows[[name]])
    keep <- !is.na(strata)
    counts <- table(
      response = factor(value[keep]),
      arm = droplevels(group[keep]),
      stratum = droplevels(strata[keep])
    )
    if (any(dim(counts) < 2L)) {
      fail(
        "Requires at least two arms, response levels and strata with ",
        "complete observations."
      )
    }
    if (any(dim(counts)[1:2] != 2L) &&
      any(c("alternative", "exact") %in% names(options))) {
      fail("`alternative` and `exact` apply only to 2 x 2 x K tables.")
    }
    list(x = counts)
  }
)

# Run one registered test of `variable` across the arms in `by`.
#
# `test` is a test ID or list(method = "<ID>", option = value, ...). Options
# are the running R's formals of the stats function, plus `seed`, which is
# required with simulate.p.value = TRUE and leaves the caller's RNG untouched.
# The "stratified" design also takes `strata`, a column name of `data`.
#
# Population: unpaired tests drop rows with a missing arm or response, then
# unused arms and response levels. Paired tests require a non-missing `pair`
# column with exactly one row per pair and arm; unmatched and duplicate
# pair-arm records fail. Pairs with a missing response are excluded as a
# complete pair. Two-sample tests compare the first observed arm (x) with the
# second (y) in factor order. K-sample tests take one sample per observed arm.
# Contingency tests use response rows by arm columns, as in
# stats::fisher.test(response, arm) and cardx; stratified tests add strata as
# the third dimension after dropping rows missing a stratum.
# Infinite continuous responses are rejected because wilcox.test() silently
# drops them.
#
# Returns the unrounded p-value, statistic and parameter (NA if none) with
# their base-R names; `parameter` keeps every element (for example the two
# degrees of freedom of oneway.test()), plus the base-R method and
# alternative strings.
#' Validate and run a registered test and normalize its result.
#' @noRd
.tlg_test <- function(data, by, variable, test = NULL,
                      continuous = is.numeric(data[[variable]])) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data.frame.", call. = FALSE)
  }
  column <- function(name, arg) {
    if (!is.character(name) || length(name) != 1L || is.na(name) ||
      !name %in% names(data)) {
      stop(sprintf("`%s` must name one column in `data`.", arg), call. = FALSE)
    }
    out <- data[[name]]
    if (!is.atomic(out) || !is.null(dim(out))) {
      stop(sprintf("Column `%s` must be a vector.", name), call. = FALSE)
    }
    out
  }
  group <- column(by, "by")
  value <- column(variable, "variable")
  if (!is.logical(continuous) || length(continuous) != 1L ||
    is.na(continuous)) {
    stop("`continuous` must be TRUE or FALSE.", call. = FALSE)
  }

  options <- list()
  if (is.null(test)) {
    arms <- length(unique(group[!is.na(group) & !is.na(value)]))
    type <- if (!continuous) {
      "categorical"
    } else if (arms > 2L) {
      "continuous_k"
    } else {
      "continuous"
    }
    test <- .tlg_test_defaults[[type]]
  } else if (is.list(test)) {
    keys <- names(test)
    if (is.null(keys) || anyNA(keys) || any(!nzchar(keys)) ||
      anyDuplicated(keys) || !"method" %in% keys) {
      stop("`test` must be a test ID or a uniquely named list with `method`.",
        call. = FALSE
      )
    }
    options <- test[keys != "method"]
    test <- test[["method"]]
  }
  ids <- names(.tlg_tests)
  if (!is.character(test) || length(test) != 1L || is.na(test) ||
    !test %in% ids) {
    stop(sprintf(
      "Unknown test ID. Use one of: %s.",
      paste(ids, collapse = ", ")
    ), call. = FALSE)
  }
  spec <- .tlg_tests[[test]]
  fail <- function(...) {
    stop(sprintf(
      "`%s` for `%s` by `%s`: %s", test, variable, by,
      paste0(...)
    ), call. = FALSE)
  }

  if (isTRUE(spec$internal)) {
    fun <- get(spec$fun, envir = asNamespace("tinyard"))
    formal_fun <- fun
  } else {
    fun <- getExportedValue("stats", spec$fun)
    formal_fun <- utils::getS3method(spec$fun, "default",
      optional = TRUE,
      envir = asNamespace("stats")
    )
    if (is.null(formal_fun)) formal_fun <- fun
  }
  for (name in names(spec$fixed)) {
    supplied <- options[[name]]
    if (!is.null(supplied) && !identical(supplied, spec$fixed[[name]])) {
      others <- ids[vapply(.tlg_tests, function(s) {
        s$fun == spec$fun && identical(s$fixed[[name]], supplied)
      }, logical(1))]
      fail(
        "`", name, "` conflicts with the test ID",
        if (length(others)) sprintf("; use `%s`", others[[1L]]), "."
      )
    }
    options[[name]] <- spec$fixed[[name]]
  }
  # factor() also turns explicit NA levels into missing values.
  group <- factor(group, levels = .ard_levels(group))
  if (!continuous) value <- factor(value, levels = .ard_levels(value))
  paired <- !is.null(options[["paired"]]) &&
    identical(options[["paired"]], TRUE)
  if (!is.null(options[["paired"]]) &&
    (!is.logical(options[["paired"]]) ||
      length(options[["paired"]]) != 1L || is.na(options[["paired"]]))) {
    fail("`paired` must be TRUE or FALSE.")
  }
  if (paired) {
    if (test == "student") {
      fail("The `student` ID does not define a paired test.")
    }
    if (!test %in% c("t.test", "wilcox.test") ||
      spec$design != "two_sample") {
      fail("Paired analyses are supported only by `t.test` and `wilcox.test`.")
    }
    pair_name <- options[["pair"]]
    if (!is.character(pair_name) || length(pair_name) != 1L ||
      is.na(pair_name) || !pair_name %in% names(data)) {
      fail("Requires a `pair` option naming a column of `data`.")
    }
    column(pair_name, "pair")
    keep <- !is.na(group)
    group <- droplevels(group[keep])
    value <- value[keep]
    if (!continuous) value <- droplevels(value)
    rows <- data[keep, , drop = FALSE]
  } else {
    if (!is.null(options[["pair"]])) {
      fail("`pair` requires `paired = TRUE`.")
    }
    keep <- !is.na(group) & !is.na(value)
    group <- droplevels(group[keep])
    value <- value[keep]
    if (!continuous) value <- droplevels(value)
    rows <- data[keep, , drop = FALSE]
  }
  if (.tlg_design_response[[spec$design]] == "continuous") {
    if (!is.numeric(value)) fail("The response must be numeric.")
    observed <- if (paired) value[!is.na(value)] else value
    if (!all(is.finite(observed))) fail("The response must be finite.")
  }
  args <- .tlg_test_designs[[spec$design]](value, group, options, fail, rows)
  formal <- names(formals(formal_fun))
  own <- .tlg_design_options[[spec$design]]
  allowed <- c(setdiff(formal, c(.tlg_test_reserved, names(args))), own)
  if ("simulate.p.value" %in% formal) allowed <- c(allowed, "seed")
  unknown <- setdiff(names(options), allowed)
  if (length(unknown)) {
    fail("Unsupported option(s): ", paste(unknown, collapse = ", "), ".")
  }
  seed <- options[["seed"]]
  options[c("seed", own)] <- NULL
  simulate <- isTRUE(options[["simulate.p.value"]])
  if (!simulate && !is.null(seed)) {
    fail("`seed` applies only with `simulate.p.value = TRUE`.")
  }
  if (!is.null(seed) && (!is.numeric(seed) || length(seed) != 1L ||
    !is.finite(seed) || seed != round(seed))) {
    fail("`seed` must be one whole number.")
  }
  # An optional seed is applied locally; the caller's RNG state is restored.
  if (!is.null(seed)) {
    global <- globalenv()
    saved <- get0(".Random.seed", envir = global, inherits = FALSE)
    on.exit(if (is.null(saved)) {
      rm(".Random.seed", envir = global)
    } else {
      assign(".Random.seed", saved, envir = global)
    })
    set.seed(seed)
  }
  # Warnings from stats (sparse chi-square, ties) propagate to the caller.
  result <- tryCatch(do.call(fun, c(args, options)), error = function(e) {
    hint <- if (grepl("FEXACT", conditionMessage(e), fixed = TRUE)) {
      paste(
        " Exact enumeration is infeasible for this table; supply a larger",
        "`workspace` or use `simulate.p.value = TRUE` with a `seed`."
      )
    }
    fail(conditionMessage(e), hint)
  })
  scalar <- function(x) if (is.null(x)) NA_real_ else unname(as.numeric(x))
  label <- function(x) {
    if (is.null(x)) NA_character_ else rep_len(c(names(x), NA), length(x))
  }
  out <- list(
    p.value = scalar(result$p.value),
    statistic = scalar(result$statistic),
    statistic_name = label(result$statistic),
    parameter = scalar(result$parameter),
    parameter_name = label(result$parameter),
    method = result$method,
    alternative = if (is.null(result$alternative)) {
      NA_character_
    } else {
      result$alternative
    }
  )
  if (!is.finite(out$p.value) ||
    (!is.null(result$statistic) && !is.finite(out$statistic))) {
    fail("No finite p-value and statistic; the data may be degenerate.")
  }
  out
}

#' Brunner-Munzel test for the nonparametric Behrens-Fisher problem
#'
#' Tests stochastic equality, \eqn{H_0: p = 1/2}, where
#' \eqn{p = P(X < Y) + P(X = Y)/2}, without assuming equal variances or
#' distribution shapes in the two arms. Matches
#' \code{brunnermunzel::brunnermunzel.test()}.
#'
#' With \eqn{R_{ik}} the midrank of observation \eqn{k} of arm \eqn{i} in
#' the pooled sample, \eqn{W_{ik}} its midrank within arm \eqn{i}, and
#' \eqn{\bar{R}_i} the mean pooled rank of arm \eqn{i}:
#' \itemize{
#'   \item Estimate: \eqn{\hat{p} = (\bar{R}_2 - (n_2 + 1)/2) / n_1}.
#'   \item Rank variances: \eqn{S_i^2 = \sum_k (R_{ik} - W_{ik} -
#'     \bar{R}_i + (n_i + 1)/2)^2 / (n_i - 1)}.
#'   \item Statistic: \eqn{W = n_1 n_2 (\bar{R}_2 - \bar{R}_1) /
#'     ((n_1 + n_2) \sqrt{n_1 S_1^2 + n_2 S_2^2})}.
#'   \item Welch-Satterthwaite degrees of freedom:
#'     \eqn{\nu = (n_1 S_1^2 + n_2 S_2^2)^2 / ((n_1 S_1^2)^2 / (n_1 - 1) +
#'     (n_2 S_2^2)^2 / (n_2 - 1))}.
#'   \item p-value: \eqn{W} is compared with a t distribution on
#'     \eqn{\nu} degrees of freedom.
#' }
#' \eqn{\hat{p} > 1/2} (positive \eqn{W}) means \code{y} tends to exceed
#' \code{x}. As in \code{wilcox.test()}, \code{"greater"} means \code{x}
#' tends to exceed \code{y} and \code{"less"} means \code{y} tends to
#' exceed \code{x}. Zero pooled rank variance (arms that do not overlap, or
#' are both constant) is an error. The t approximation can be unreliable
#' with fewer than about 10 observations per arm; Neubert and Brunner (2007)
#' give a studentized permutation version, which is not implemented.
#'
#' The estimate stays in the htest object; \code{.tlg_test()} stores only
#' the p-value, statistic and degrees of freedom in the ARD.
#'
#' @param x,y Finite numeric responses of the first and second arm, each
#'   with at least two observations.
#' @param alternative \code{"two.sided"}, \code{"less"} or
#'   \code{"greater"}.
#' @returns An \code{htest} object with \code{statistic} (t),
#'   \code{parameter} (df), \code{p.value}, \code{estimate},
#'   \code{alternative} and \code{method}.
#' @references
#' Brunner, E. and Munzel, U. (2000). The nonparametric Behrens-Fisher
#' problem: asymptotic theory and a small-sample approximation.
#' \emph{Biometrical Journal}, 42(1), 17--25.
#' \doi{10.1002/(SICI)1521-4036(200001)42:1<17::AID-BIMJ17>3.0.CO;2-U}
#'
#' Neubert, K. and Brunner, E. (2007). A studentized permutation test for
#' the non-parametric Behrens-Fisher problem. \emph{Computational
#' Statistics & Data Analysis}, 51(10), 5192--5204.
#' \doi{10.1016/j.csda.2006.05.024}
#' @noRd
.tlg_brunner_munzel <- function(x, y,
                                alternative = c("two.sided", "less", "greater")) {
  alternative <- match.arg(alternative)
  n1 <- length(x)
  n2 <- length(y)
  if (n1 < 2L || n2 < 2L) stop("Each arm needs at least two observations.")
  r <- rank(c(x, y))
  r1 <- r[seq_len(n1)]
  r2 <- r[n1 + seq_len(n2)]
  m1 <- mean(r1)
  m2 <- mean(r2)
  v1 <- sum((r1 - rank(x) - m1 + (n1 + 1) / 2)^2) / (n1 - 1)
  v2 <- sum((r2 - rank(y) - m2 + (n2 + 1) / 2)^2) / (n2 - 1)
  se <- sqrt(n1 * v1 + n2 * v2)
  if (!(se > 0)) {
    stop("Brunner-Munzel variance is zero; the arms do not overlap or are ",
      "constant.",
      call. = FALSE
    )
  }
  statistic <- n1 * n2 * (m2 - m1) / (n1 + n2) / se
  df <- se^4 / ((n1 * v1)^2 / (n1 - 1) + (n2 * v2)^2 / (n2 - 1))
  p <- switch(alternative,
    two.sided = 2 * stats::pt(-abs(statistic), df),
    less = stats::pt(statistic, df, lower.tail = FALSE),
    greater = stats::pt(statistic, df)
  )
  structure(list(
    statistic = c(t = statistic), parameter = c(df = df), p.value = p,
    estimate = c("P(X<Y)+.5*P(X=Y)" = (m2 - (n2 + 1) / 2) / n1),
    alternative = alternative, method = "Brunner-Munzel test"
  ), class = "htest")
}
