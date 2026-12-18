.tlg_diff_stats <- c("estimate", "conf.low", "conf.high")

.tlg_diff_methods <- c(
  continuous = "Welch mean difference",
  categorical = "Wald risk difference (percentage points)",
  newcombe = "Newcombe hybrid score risk difference (percentage points)"
)

#' Identify the contrast context without interpreting literal category text.
#' @noRd
.tlg_diff_context <- function(targets) {
  ifelse(targets$continuous, "difference", paste0("difference:", targets$context))
}

#' Identify the methods used by the selected rows, in display order.
#' @noRd
.tlg_diff_method <- function(targets) {
  ifelse(targets$continuous, "continuous", "categorical")
}

#' Calculate the mean contrast and Welch confidence limits.
#' @noRd
.tlg_diff_mean <- function(x, y, conf.level) {
  x <- x[!is.na(x)]
  y <- y[!is.na(y)]
  if (any(!is.finite(x)) || any(!is.finite(y))) {
    stop("non-finite observed values are not allowed.", call. = FALSE)
  }
  nx <- length(x)
  ny <- length(y)
  mx <- if (nx) mean(x) else NA_real_
  my <- if (ny) mean(y) else NA_real_
  est <- mx - my
  if (nx && ny && !is.finite(est)) {
    stop("the mean difference is not finite.", call. = FALSE)
  }
  if (nx < 2L || ny < 2L) {
    return(c(est, NA_real_, NA_real_))
  }
  se_x <- sqrt(stats::var(x) / nx)
  se_y <- sqrt(stats::var(y) / ny)
  stderr <- sqrt(se_x^2 + se_y^2)
  if (!is.finite(stderr)) {
    stop("the Welch standard error is not finite.", call. = FALSE)
  }
  # Match t.test()'s relative threshold and also handle zero SE at zero means.
  if (stderr == 0 ||
    stderr < 10 * .Machine$double.eps * max(abs(mx), abs(my))) {
    return(c(est, NA_real_, NA_real_))
  }
  ci <- stats::t.test(x, y, conf.level = conf.level)$conf.int
  if (!all(is.finite(ci))) {
    stop("the Welch confidence limits are not finite.", call. = FALSE)
  }
  c(est, as.vector(ci))
}

# Wald interval in percentage points; an arm with no denominator gives NA.
#' Calculate the risk difference and unpooled Wald limits.
#' @noRd
.tlg_diff_risk <- function(n1, N1, n0, N0, z) {
  p1 <- n1 / replace(N1, N1 <= 0, NA_real_)
  p0 <- n0 / replace(N0, N0 <= 0, NA_real_)
  half <- z * sqrt(p1 * (1 - p1) / N1 + p0 * (1 - p0) / N0)
  100 * cbind(p1 - p0, p1 - p0 - half, p1 - p0 + half)
}

# Newcombe's hybrid-score interval combines the two Wilson score intervals.
#' @noRd
.tlg_diff_risk_newcombe <- function(n1, N1, n0, N0, z) {
  wilson <- function(n, N) {
    p <- n / N
    z2 <- z^2
    denom <- 1 + z2 / N
    center <- (p + z2 / (2 * N)) / denom
    half <- z * sqrt(p * (1 - p) / N + z2 / (4 * N^2)) / denom
    cbind(p = p, low = pmax(0, center - half),
      high = pmin(1, center + half))
  }
  valid1 <- is.finite(n1) & is.finite(N1) & N1 > 0
  valid0 <- is.finite(n0) & is.finite(N0) & N0 > 0
  result <- matrix(NA_real_, nrow = length(n1), ncol = 3L)
  valid <- valid1 & valid0
  if (any(valid)) {
    one <- wilson(n1[valid], N1[valid])
    zero <- wilson(n0[valid], N0[valid])
    delta <- one[, "p"] - zero[, "p"]
    result[valid, ] <- 100 * cbind(
      delta,
      delta - sqrt((one[, "p"] - one[, "low"])^2 +
        (zero[, "high"] - zero[, "p"])^2),
      delta + sqrt((one[, "high"] - one[, "p"])^2 +
        (zero[, "p"] - zero[, "low"])^2)
    )
  }
  result
}

# Display rows that show a difference, each with its ARD source context.
#' Identify display rows and ARD contexts eligible for contrasts.
#' @noRd
.tlg_diff_targets <- function(x, ae, state = x@state) {
  body <- x@table_body
  if (ae) {
    n <- x@ard[x@ard$stat_name == "n", , drop = FALSE]
    context <- unique(n$context)
    # tbl_ae() rows keep no context; its ARD lists one per row, in row order.
    if (length(context) != nrow(body)) {
      stop("The adverse-event rows do not match their ARD.", call. = FALSE)
    }
    first <- match(context, n$context)
    return(data.frame(
      row = seq_along(context), variable = n$variable[first],
      variable_label = n$variable_label[first],
      context = context, continuous = FALSE,
      stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, lapply(state$include, function(v) {
    continuous <- state$continuous[[v]]
    row <- which(body$variable == v &
      body$row_type == if (continuous) "label" else "level")
    k <- length(row)
    data.frame(
      row = row, variable = rep(v, k),
      variable_label = rep(state$labels[[v]], k),
      context = if (continuous) {
        rep("variable", k)
      } else {
        body$label[row]
      },
      continuous = rep(continuous, k), stringsAsFactors = FALSE
    )
  }))
}

#' Add treatment differences with confidence intervals
#'
#' Add one column per treatment group comparing it with a reference group:
#' the mean difference for continuous variables and the risk difference for
#' categorical levels and adverse-event rows, each with a confidence
#' interval.
#'
#' @param x A \code{\linkS4class{tinyard}} object from a grouped
#'   \code{\link{tbl_summary}()} or from \code{\link{tbl_ae}()} with
#'   \code{by}. A table rendered from a grouped \code{\link{analyze_ae}()}
#'   result is also supported: AE differences use only aggregate counts.
#' @param reference The reference treatment group, one of the group levels.
#'   Defaults to the first group.
#' @param conf.level Confidence level of the intervals, strictly between 0
#'   and 1.
#' @param method Categorical interval method: \code{"wald"} (the default,
#'   unpooled Wald interval) or \code{"newcombe"} (Newcombe hybrid-score
#'   interval based on two Wilson score intervals). Continuous variables
#'   always use the Welch interval.
#' @param digits Decimal places for display: one nonnegative whole number,
#'   or a vector named by \code{estimate}, \code{conf.low}, and
#'   \code{conf.high}. Defaults to one decimal place.
#' @details Each group other than \code{reference} gets a display column
#' \code{diff_j}, where \code{stat_j} is that group's column, headed
#' \code{"Difference (95\% CI)"} above \code{"<group> vs <reference>"} and
#' appended after the existing columns. Cells read
#' \code{"estimate (conf.low, conf.high)"}.
#'
#' For a continuous variable, shown on its label row, the estimate is
#' \code{mean(group) - mean(reference)} over non-missing values and the
#' interval is the Welch interval of \code{stats::t.test(group, reference,
#' conf.level = conf.level)}. The interval is \code{NA} when either group has
#' fewer than two values or the standard error is zero or below the Welch
#' test's numerical threshold. Non-missing values must be finite; numerical
#' overflow is an error.
#'
#' For a categorical level, and for every \code{tbl_ae()} row, the estimate
#' is \eqn{100(p_1 - p_0)} percentage points, with \eqn{p = n / N} from the
#' counts and denominators in \code{x$ard}, so the denominators are those the
#' table shows. By default, the Wald interval is \eqn{100[(p_1 - p_0) \pm z
#' \sqrt{p_1(1 - p_1)/N_1 + p_0(1 - p_0)/N_0}]}, with
#' \eqn{z} = \code{qnorm(1 - (1 - conf.level) / 2)}. It is not truncated and
#' has zero width when both proportions are 0 or 1. With
#' \code{method = "newcombe"}, the interval is Newcombe's hybrid-score
#' interval: combine the two independent Wilson score intervals at the same
#' two-sided confidence level, then multiply the difference and limits by
#' 100. The point estimate remains \eqn{100(p_1-p_0)}.
#'
#' A comparison involving a group with no values or a zero denominator is
#' not estimable: its ARD values are \code{NA} and the cell shows
#' \code{"NE"}. Plain footnotes name the methods used; they carry no
#' \code{add_p()} marker.
#'
#' ARD rows have \code{group_level} \code{"<group> vs <reference>"},
#' \code{context} \code{"difference"} for a continuous variable or
#' \code{"difference:<context>"} for a level or adverse-event row (its
#' source context), and \code{stat_name} \code{estimate}, \code{conf.low},
#' \code{conf.high}, and \code{conf.level}. Values are unrounded and the
#' \code{stat_label} of \code{estimate} names the method.
#'
#' Stacked tables, ungrouped summaries, and laboratory shift tables are not
#' supported. \code{add_difference()} does not accept
#' \code{\link{tbl_from_analysis}} results: compute differences with
#' \code{analyze_summary(difference = TRUE)} (with \code{reference},
#' \code{conf.level}, and \code{method}) and show or hide them with the \code{difference} and
#' \code{difference_digits} arguments of \code{tbl_from_analysis()}. Call \code{add_difference()} once per table; a second call
#' stops because the columns already exist.
#' @returns A validated \code{\linkS4class{tinyard}} object.
#' @examples
#' saf <- adsl[adsl$SAFFL == "Y", ] # safety population, three arms
#' tab <- tbl_summary(saf, by = "TRT01A", include = c("AGE", "SEX")) |>
#'   add_difference(reference = "Placebo")
#' tab$table_body[c("label", "diff_2", "diff_3")]
#'
#' ## Unrounded High Dose vs Placebo results match base R
#' d <- subset(tab$ard, group_level == "Xanomeline High Dose vs Placebo")
#' ci <- function(ctx) d$stat_value[d$context == ctx][1:3] # est, low, high
#' s <- split(saf, saf$TRT01A)
#' hi <- s[["Xanomeline High Dose"]]
#' pl <- s[["Placebo"]]
#' welch <- t.test(hi$AGE, pl$AGE)
#' p1 <- mean(hi$SEX == "F")
#' p0 <- mean(pl$SEX == "F")
#' se <- sqrt(p1 * (1 - p1) / nrow(hi) + p0 * (1 - p0) / nrow(pl))
#' wald <- 100 * (p1 - p0 + c(0, -1, 1) * qnorm(0.975) * se)
#' stopifnot(
#'   abs(ci("difference") - c(diff(rev(welch$estimate)), welch$conf.int))
#'   < 1e-10,
#'   abs(ci("difference:F") - wald) < 1e-10
#' )
#' @export
add_difference <- function(x, reference = NULL, conf.level = 0.95,
                           digits = NULL, method = c("wald", "newcombe")) {
  method <- match.arg(method)
  computed <- .tlg_compute_difference(x, reference, conf.level, method)
  .tlg_render_difference(x, computed, digits)
}

#' Compute unrounded contrasts and their display-independent key mappings.
#' @noRd
.tlg_compute_difference <- function(x, reference = NULL, conf.level = 0.95,
                                    method = "wald") {
  .tlg_assert(x)
  state <- x@state
  if (identical(state$kind, "custom")) {
    .ard_stop("`add_difference()` is not supported on `tbl_from_ard()` results.")
  }
  if (identical(state$kind, "analysis_summary")) {
    stop("`add_difference()` is not supported on `tbl_from_analysis()` results.",
      call. = FALSE
    )
  }
  ae <- identical(state$kind, "ae")
  if (!ae && !(identical(state$kind, "summary") && !is.null(state$by))) {
    stop(paste(
      "`add_difference()` requires a grouped `tbl_summary()` or a",
      "`tbl_ae()` result."
    ), call. = FALSE)
  }
  ard <- x@ard
  by <- if (ae) ard$group_var[[1L]] else state$by
  groups <- if (ae) {
    list(levels = unique(ard$group_level[ard$stat_name == "n"]))
  } else {
    .tlg_groups(state$data, by)
  }
  .tlg_difference_ard(ard, .tlg_diff_targets(x, ae), by, groups,
    state$data, reference, conf.level, method)
}

#' Calculate contrasts from target descriptors, counts, and continuous observations.
#' @noRd
.tlg_difference_ard <- function(ard, targets, by, groups, data, reference,
                                conf.level, method = "wald") {
  if (!.tlg_numeric_vector(conf.level) || length(conf.level) != 1L ||
    !is.finite(conf.level) || conf.level <= 0 || conf.level >= 1) {
    stop("`conf.level` must be one number between 0 and 1.", call. = FALSE)
  }
  arms <- groups$levels
  if (is.na(by) || length(arms) < 2L) {
    stop("`add_difference()` requires at least two treatment groups.",
      call. = FALSE
    )
  }
  if (is.null(reference)) reference <- arms[[1L]]
  if (!.tlg_scalar_text(reference) || !reference %in% arms) {
    stop(sprintf(
      "`reference` must be one of the treatment groups: %s.",
      paste(arms, collapse = ", ")
    ), call. = FALSE)
  }
  if (!NROW(targets)) {
    stop("The table has no rows to compare.", call. = FALSE)
  }

  ref <- match(reference, arms)
  z <- stats::qnorm(1 - (1 - conf.level) / 2)
  key <- function(d) {
    paste0(
      .ard_key_part(d$variable),
      .ard_key_part(d$context)
    )
  }
  counts <- ard[ard$group_var %in% by, , drop = FALSE]
  count <- function(j, stat) {
    use <- counts[counts$group_level == arms[[j]] & counts$stat_name == stat, ,
      drop = FALSE
    ]
    use$stat_value[match(key(targets), key(use))]
  }
  values <- function(j, v) data[[v]][groups$index %in% j]
  method_ids <- .tlg_diff_method(targets)
  method_labels <- .tlg_diff_methods[method_ids]
  if (method == "newcombe") {
    method_labels[method_ids == "categorical"] <-
      .tlg_diff_methods[["newcombe"]]
  }
  context <- .tlg_diff_context(targets)
  level <- sprintf("%s%%", format(100 * conf.level))

  methods_used <- unique(method_ids)
  footnotes <- stats::setNames(sprintf(
    "Difference: %s with %s CI.",
    ifelse(methods_used == "categorical" & method == "newcombe",
      .tlg_diff_methods[["newcombe"]], .tlg_diff_methods[methods_used]),
    level
  ), methods_used)
  js <- setdiff(seq_along(arms), ref)
  columns <- stats::setNames(vector("list", length(js)), paste0("diff_", js))
  pieces <- vector("list", length(js))
  for (k in seq_along(js)) {
    j <- js[[k]]
    comparison <- sprintf("%s vs %s", arms[[j]], reference)
    risk <- if (method == "newcombe") .tlg_diff_risk_newcombe else .tlg_diff_risk
    est <- risk(count(j, "n"), count(j, "N"), count(ref, "n"),
      count(ref, "N"), z)
    for (i in which(targets$continuous)) {
      v <- targets$variable[[i]]
      est[i, ] <- tryCatch(
        .tlg_diff_mean(values(j, v), values(ref, v), conf.level),
        error = function(e) stop(sprintf(
          "`add_difference()` for `%s` (%s): %s",
          v, comparison, conditionMessage(e)
        ), call. = FALSE)
      )
    }
    each <- function(v) rep(v, each = 4L)
    rows <- .ard_row(
      by, comparison, each(targets$variable), each(targets$variable_label),
      each(context), c(.tlg_diff_stats, "conf.level"),
      as.vector(rbind(
        method_labels, sprintf("%s CI lower limit", level),
        sprintf("%s CI upper limit", level),
        "Confidence level"
      )),
      as.vector(rbind(t(est), conf.level)), "decimal"
    )
    pieces[[k]] <- rows
    columns[[k]] <- list(
      group_var = by, comparison = comparison, conf.level = conf.level,
      method = method
    )
  }
  list(ard = do.call(rbind, pieces), columns = columns, footnotes = footnotes)
}

#' Render contrasts from numeric ARD, matching the current view by full key.
#' @noRd
.tlg_render_difference <- function(x, computed, digits = NULL, state = x@state) {
  .tlg_assert(x)
  .tlg_check_digits(digits)
  .tlg_check_stats(names(digits), .tlg_diff_stats, "`digits`")
  targets <- .tlg_diff_targets(x, identical(state$kind, "ae"), state)
  n <- NROW(targets)
  stat_names <- c(.tlg_diff_stats, "conf.level")
  each <- function(v) rep(v, each = length(stat_names))
  context <- if (n) each(.tlg_diff_context(targets))
  ard <- computed$ard
  if (anyDuplicated(ard[.ard_key_columns])) {
    .ard_stop("Difference ARD result keys must be unique.")
  }
  columns <- computed$columns
  if (!is.list(columns) || !length(columns) || !.tlg_valid_names(columns)) {
    .ard_stop("Invalid difference column metadata.")
  }
  meta <- x@meta
  if (n) {
    footnotes <- computed$footnotes[unique(.tlg_diff_method(targets))]
    meta$footnotes <- unique(c(meta$footnotes, unname(footnotes)))
  }
  for (id in names(columns)) {
    column <- columns[[id]]
    if (!is.list(column)) {
      .ard_stop("Invalid metadata for difference column `%s`.", id)
    }
    conf <- column$conf.level
    interval_method <- column$method
    # Older saved artifacts did not record the interval method.
    if (is.null(interval_method)) interval_method <- "wald"
    if (!.tlg_scalar_text(column$group_var) ||
      !.tlg_scalar_text(column$comparison) ||
      !.tlg_numeric_vector(conf) || length(conf) != 1L ||
      !is.finite(conf) || conf <= 0 || conf >= 1 ||
      !.tlg_scalar_text(interval_method) ||
      !interval_method %in% c("wald", "newcombe")) {
      .ard_stop("Invalid metadata for difference column `%s`.", id)
    }
    # Comparison text can itself be a treatment label. Never use it alone
    # to select ARD rows, and do not parse category text out of a context.
    rows <- .ard_schema()
    if (n) {
      keys <- .tlg_analysis_keys(column$group_var, column$comparison,
        each(targets$variable), context, rep(stat_names, n))
      rows <- .tlg_analysis_rows(ard, keys)
      levels <- rows$stat_value[rows$stat_name == "conf.level"]
      if (anyNA(levels) || any(levels != conf)) {
        .ard_stop("Difference confidence levels do not match column `%s`.", id)
      }
    }
    cells <- character(nrow(x@table_body))
    values <- matrix(rows$stat_value, nrow = length(stat_names))
    cells[targets$row] <- vapply(seq_len(n), function(i) {
      est <- values[seq_along(.tlg_diff_stats), i]
      if (is.na(est[[1L]])) {
        return("NE")
      }
      .tlg_render_template(
        "{estimate} ({conf.low}, {conf.high})",
        stats::setNames(est, .tlg_diff_stats),
        rep("decimal", 3L), digits
      )
    }, character(1))
    level <- sprintf("%s%%", format(100 * conf))
    heading <- sprintf("Difference (%s CI)\n%s", level, column$comparison)
    x <- .tlg_add_column(x, id, cells, heading, "c",
      after = length(meta$headers), rows, meta
    )
    meta <- x@meta
  }
  x
}
