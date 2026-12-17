#' Calculate Wilson or exact binomial proportion intervals
#'
#' Compute a binomial proportion and its two-sided confidence interval for
#' one or more success/trial counts. The denominator is exactly the supplied
#' number of Bernoulli trials; it is not inferred from another treatment arm
#' and this function does not calculate a treatment risk difference.
#'
#' @param successes Number of observed successes, a nonnegative whole number
#'   no greater than \code{trials}.
#' @param trials Number of eligible Bernoulli trials and the proportion
#'   denominator. It must be a nonnegative whole number.
#' @param conf.level Two-sided confidence level, strictly between 0 and 1.
#' @param method Interval method: \code{"wilson"} (score interval without
#'   continuity correction) or \code{"exact"} (two-sided Clopper-Pearson
#'   interval from \code{stats::binom.test()}).
#' @details Inputs are paired elementwise and must have equal lengths.
#'   Missing counts yield missing estimate and limits for that row. A zero
#'   denominator is allowed only with zero successes and yields \code{NA}
#'   for the estimate and limits because no proportion is estimable. Counts
#'   must otherwise be finite integers with \code{0 <= successes <= trials}.
#'   The returned values are unrounded proportions on the 0 to 1 scale.
#' @returns A data frame with \code{successes}, \code{trials},
#'   \code{estimate}, \code{conf.low}, \code{conf.high}, \code{conf.level},
#'   and \code{method}; one row per supplied count pair.
#' @examples
#' binom_interval(c(0, 5, 10), c(10, 10, 10), method = "wilson")
#' binom_interval(5, 10, conf.level = 0.90, method = "exact")
#' @export
binom_interval <- function(successes, trials, conf.level = 0.95,
                           method = c("wilson", "exact")) {
  if (!is.numeric(conf.level) || length(conf.level) != 1L ||
    is.na(conf.level) || !is.finite(conf.level) ||
    conf.level <= 0 || conf.level >= 1) {
    stop("`conf.level` must be one finite number between 0 and 1.",
      call. = FALSE
    )
  }
  method <- tryCatch(match.arg(method, c("wilson", "exact")),
    error = function(e) {
      stop("`method` must be either \"wilson\" or \"exact\".",
        call. = FALSE
      )
    }
  )
  check_counts <- function(x, arg) {
    if (!is.numeric(x) || !is.null(dim(x))) {
      stop(sprintf("`%s` must be a numeric vector.", arg), call. = FALSE)
    }
    if (any(!is.na(x) & (!is.finite(x) | x < 0 | x != floor(x)))) {
      stop(sprintf("`%s` must contain nonnegative whole numbers or NA.",
        arg
      ), call. = FALSE)
    }
    x
  }
  successes <- check_counts(successes, "successes")
  trials <- check_counts(trials, "trials")
  if (length(successes) != length(trials)) {
    stop("`successes` and `trials` must have equal lengths.", call. = FALSE)
  }
  observed <- !is.na(successes) & !is.na(trials)
  if (any(successes[observed] > trials[observed])) {
    stop("`successes` must not exceed `trials`.", call. = FALSE)
  }

  n <- length(successes)
  estimate <- lower <- upper <- rep(NA_real_, n)
  usable <- observed & trials > 0
  estimate[usable] <- successes[usable] / trials[usable]
  if (method == "wilson" && any(usable)) {
    z <- stats::qnorm(1 - (1 - conf.level) / 2)
    nn <- trials[usable]
    p <- estimate[usable]
    denom <- 1 + z^2 / nn
    center <- (p + z^2 / (2 * nn)) / denom
    half <- z * sqrt(p * (1 - p) / nn + z^2 / (4 * nn^2)) / denom
    # Exact endpoints at 0 and N; floating error can leave tiny residues.
    lower[usable] <- ifelse(p == 0, 0, pmax(0, center - half))
    upper[usable] <- ifelse(p == 1, 1, pmin(1, center + half))
  } else if (method == "exact" && any(usable)) {
    indices <- which(usable)
    intervals <- lapply(indices, function(i) {
      stats::binom.test(successes[[i]], trials[[i]],
        conf.level = conf.level
      )$conf.int
    })
    lower[indices] <- vapply(intervals, `[[`, numeric(1), 1L)
    upper[indices] <- vapply(intervals, `[[`, numeric(1), 2L)
  }
  data.frame(
    successes = successes,
    trials = trials,
    estimate = estimate,
    conf.low = lower,
    conf.high = upper,
    conf.level = rep(conf.level, n),
    method = rep(method, n),
    stringsAsFactors = FALSE
  )
}
