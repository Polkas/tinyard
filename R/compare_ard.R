#' Validate the columns needed for ARD QC, without requiring display metadata.
#' @noRd
.ard_qc_data <- function(data, arg) {
  .ard_check_data(data, arg)
  data <- as.data.frame(data)
  columns <- c(.ard_key_columns, "stat_value")
  missing <- setdiff(columns, names(data))
  if (length(missing)) {
    .ard_stop("`%s` is missing required columns: %s.",
      arg, paste(missing, collapse = ", ")
    )
  }
  if (!all(vapply(data[.ard_key_columns], .tlg_text_vector,
    logical(1), allow_na = TRUE
  )) || !.tlg_numeric_vector(data$stat_value)) {
    .ard_stop("`%s` must have character keys and a numeric stat_value vector.",
      arg
    )
  }
  problem <- .ard_key_problem(data)
  if (!is.null(problem)) .ard_stop("Invalid `%s`: %s", arg, problem)
  data[columns]
}

#' Compare numeric analysis results by key
#'
#' Compare production ARD to independently calculated results, regardless
#' of row order or display metadata.
#'
#' @param actual,expected Data frames containing the seven character key
#'   columns (\code{group_var}, \code{group_level}, \code{strata_var},
#'   \code{strata_level}, \code{variable}, \code{context}, and
#'   \code{stat_name}) and numeric \code{stat_value}. Keys must be unique.
#'   \code{strata_var} and \code{strata_level} are both missing for
#'   unstratified results; \code{strata_level} may be missing for an
#'   observed missing stratum when \code{strata_var} is present.
#'   \code{variable}, \code{context}, and \code{stat_name} cannot be missing.
#'   Extra columns are ignored.
#' @param tolerance Nonnegative finite absolute tolerance for differences
#'   between finite values. Defaults to \code{1e-10}.
#' @details Missing key components are distinct from literal strings such as
#'   \code{"NA"}. For values, \code{NA} matches only \code{NA}, \code{NaN}
#'   matches only \code{NaN}, and infinities match only with the same sign.
#' @returns A list of three data frames: \code{missing} contains expected
#'   results absent from \code{actual}; \code{extra} contains actual results
#'   absent from \code{expected}; \code{changed} contains keys present in
#'   both, with differing values in the \code{actual} and \code{expected}
#'   columns. Missing rows follow expected order; the others follow actual
#'   order. All three are empty when there are no discrepancies.
#' @examples
#' expected <- ard_continuous(adsl, by = "TRT01A", variables = "AGE")
#' actual <- expected[-1L, ]
#' actual$stat_value[1L] <- actual$stat_value[1L] + 1
#' compare_ard(actual, expected)
#' @export
compare_ard <- function(actual, expected, tolerance = 1e-10) {
  if (!.tlg_numeric_vector(tolerance) || length(tolerance) != 1L ||
    !is.finite(tolerance) || tolerance < 0) {
    .ard_stop("`tolerance` must be one finite nonnegative number.")
  }
  actual <- .ard_qc_data(actual, "actual")
  expected <- .ard_qc_data(expected, "expected")
  actual_keys <- .ard_keys(actual)
  expected_keys <- .ard_keys(expected)
  matched <- match(actual_keys, expected_keys)
  present <- which(!is.na(matched))
  a <- actual$stat_value[present]
  e <- expected$stat_value[matched[present]]
  same <- (!is.na(a) & !is.na(e) & a == e) |
    (is.na(a) & is.na(e) & is.nan(a) == is.nan(e))
  finite <- is.finite(a) & is.finite(e)
  same[finite] <- abs(as.double(a[finite]) - e[finite]) <= tolerance
  changed <- actual[present[!same], .ard_key_columns, drop = FALSE]
  changed$actual <- a[!same]
  changed$expected <- e[!same]
  result <- list(
    missing = expected[!expected_keys %in% actual_keys, , drop = FALSE],
    extra = actual[is.na(matched), , drop = FALSE],
    changed = changed
  )
  lapply(result, `rownames<-`, NULL)
}
