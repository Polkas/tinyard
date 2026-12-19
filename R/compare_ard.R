#' Validate the columns needed for ARD QC, without requiring display metadata.
#' @noRd
.ard_qc_data <- function(data, arg) {
  if (methods::is(data, "tinyard")) {
    .ard_stop(paste(
      "`%s` is a tinyard table, not an ARD; pass `x$ard` (its results",
      "without layout rows) or the full ARD from the producer."
    ), arg)
  }
  if (!is.data.frame(data) || anyDuplicated(names(data))) {
    .ard_stop("`%s` must be a data.frame with unique column names.", arg)
  }
  if (any(names(data) %in% .ard_legacy_selectors)) {
    .ard_stop("`%s` has legacy ARD selectors; regenerate the ARD before comparing.",
      arg)
  }
  data <- .ard_wire_restore(data)
  required <- c("variable", "context", "stat_name", "stat_value")
  missing <- setdiff(required, names(data))
  if (length(missing)) {
    .ard_stop("`%s` is missing required columns: %s.",
      arg, paste(missing, collapse = ", ")
    )
  }
  key <- .ard_wire_key_columns(data)
  text <- vapply(data[key], .tlg_text_vector,
    logical(1), allow_na = TRUE
  )
  if (!all(text)) {
    .ard_stop("`%s` key columns must be character vectors; not character: %s.",
      arg, paste(key[!text], collapse = ", ")
    )
  }
  if (is.logical(data$stat_value) && is.null(dim(data$stat_value)) &&
    all(is.na(data$stat_value))) {
    data$stat_value <- as.numeric(data$stat_value)
  }
  if (!.tlg_numeric_vector(data$stat_value)) {
    .ard_stop("`%s` must have a numeric stat_value vector, not %s.",
      arg, class(data$stat_value)[[1L]]
    )
  }
  # Validate the projection as a wire ARD, ignoring supplied display fields.
  # Keep even malformed indexed columns here so a partial pair cannot
  # silently compare as if the selector had never been supplied.
  pairs <- grep("^(group|strata)[0-9]+(_level)?$", names(data), value = TRUE)
  depth <- .ard_wire_depths(list(data))
  schema <- names(.ard_wire_schema(depth[["group"]], depth[["strata"]]))
  display <- setdiff(names(.ard_wire_schema()), required)
  check <- data[c(pairs, required)]
  for (col in display) check[[col]] <- rep(NA_character_, nrow(check))
  check <- check[c(intersect(schema, names(check)), setdiff(names(check), schema))]
  problem <- .ard_wire_problem(check)
  if (!is.null(problem)) .ard_stop("Invalid `%s`: %s", arg, problem)
  data[c(key, "stat_value")]
}

#' Compare numeric analysis results by key
#'
#' Compare production ARD to independently calculated results, regardless
#' of row order or display metadata.
#'
#' @param actual,expected Data frames containing the character key columns
#'   (numbered group and stratum name/level pairs, \code{variable},
#'   \code{context}, and \code{stat_name}) and numeric \code{stat_value}.
#'   Keys must be unique. Shorter group and stratum tuples are padded with
#'   missing pairs. A supplied selector name may have a missing level;
#'   this is distinct from an absent selector.
#'   \code{variable}, \code{context}, and \code{stat_name} cannot be missing.
#'   Key columns that are entirely missing logical vectors, as CSV readers
#'   return for empty text columns, are treated as missing character keys.
#'   Extra columns are ignored. Pass a data frame, not a
#'   \code{\linkS4class{tinyard}} table: use its \code{$ard}.
#' @param tolerance Nonnegative finite tolerance for differences between
#'   finite values. Defaults to \code{1e-10}.
#' @param relative If \code{FALSE} (the default), finite values match when
#'   \code{abs(actual - expected) <= tolerance}. If \code{TRUE}, they match
#'   when \code{abs(actual - expected) <= tolerance * abs(expected)}, so an
#'   expected zero must be matched exactly.
#' @details Missing key components are distinct from literal strings such as
#'   \code{"NA"}. For values, \code{NA} matches only \code{NA}, \code{NaN}
#'   matches only \code{NaN}, and infinities match only with the same sign.
#'
#'   Compare like with like. The full ARD returned by a producer such as
#'   \code{\link{ard_summary}()} or \code{\link{ard_ae}()} includes layout
#'   (design) rows, while a table's \code{$ard} holds only its results.
#'   Comparing one with the other reports the layout rows as \code{missing}
#'   or \code{extra}; compare two full ARDs or two \code{$ard} slots, or
#'   drop the layout rows first: rows with \code{variable} \code{"design"}
#'   and ungrouped rows (no populated group pairs)
#'   with \code{stat_name} \code{"order"} or \code{"continuous"}. A
#'   base-R reference usually covers only some results, so subset the
#'   production ARD to those results.
#'   For contrasts, retain the design rows identifying the reference group
#'   or verify the reference separately. The result key identifies only the
#'   comparison group; results-only comparisons cannot verify the reference.
#'
#'   Only \code{stat_value} is compared. \code{stat_label} and \code{fmt_fn}
#'   are display hints: for example \code{fmt_fn = "percent"} means "format
#'   as a percentage", not that the value lies between 0 and 100 (a
#'   coefficient of variation can exceed 100).
#' @returns A list with three data frames and a flag: \code{missing}
#'   contains expected results absent from \code{actual}; \code{extra}
#'   contains actual results absent from \code{expected}; \code{changed}
#'   contains keys present in both, with differing values in the
#'   \code{actual}, \code{expected}, and \code{difference}
#'   (\code{actual - expected}) columns; \code{ok} is \code{TRUE} when all
#'   three data frames are empty. Missing rows follow expected order; the
#'   others follow actual order.
#' @examples
#' expected <- ard_continuous(adsl, by = "TRT01A", variables = "AGE")
#' actual <- expected[-1L, ]
#' actual$stat_value[1L] <- actual$stat_value[1L] + 1
#' qc <- compare_ard(actual, expected)
#' qc$ok
#' qc$changed
#'
#' # Relative tolerance for large values
#' compare_ard(transform(expected, stat_value = stat_value * (1 + 1e-12)),
#'   expected, tolerance = 1e-10, relative = TRUE)$ok
#' @export
compare_ard <- function(actual, expected, tolerance = 1e-10,
                        relative = FALSE) {
  if (!.tlg_numeric_vector(tolerance) || length(tolerance) != 1L ||
    !is.finite(tolerance) || tolerance < 0) {
    .ard_stop("`tolerance` must be one finite nonnegative number.")
  }
  .tlg_flag(relative, "relative")
  actual <- .ard_qc_data(actual, "actual")
  expected <- .ard_qc_data(expected, "expected")
  depth <- .ard_wire_depths(list(actual, expected))
  actual <- .ard_wire_pad(actual, depth[["group"]], depth[["strata"]])
  expected <- .ard_wire_pad(expected, depth[["group"]], depth[["strata"]])
  columns <- .ard_wire_key_columns(actual)
  actual_keys <- .ard_wire_keys(actual)
  expected_keys <- .ard_wire_keys(expected)
  matched <- match(actual_keys, expected_keys)
  present <- which(!is.na(matched))
  a <- as.double(actual$stat_value[present])
  e <- as.double(expected$stat_value[matched[present]])
  same <- (!is.na(a) & !is.na(e) & a == e) |
    (is.na(a) & is.na(e) & is.nan(a) == is.nan(e))
  finite <- is.finite(a) & is.finite(e)
  limit <- if (relative) tolerance * abs(e[finite]) else tolerance
  same[finite] <- abs(a[finite] - e[finite]) <= limit
  changed <- actual[present[!same], columns, drop = FALSE]
  changed$actual <- a[!same]
  changed$expected <- e[!same]
  changed$difference <- a[!same] - e[!same]
  result <- list(
    missing = expected[!expected_keys %in% actual_keys, , drop = FALSE],
    extra = actual[is.na(matched), , drop = FALSE],
    changed = changed
  )
  result <- lapply(result, `rownames<-`, NULL)
  result$ok <- !any(vapply(result, nrow, integer(1)))
  result
}
