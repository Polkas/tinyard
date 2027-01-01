#' Display a raw-data listing
#'
#' Display input records in their original row and column order without
#' computing or storing analysis results.
#'
#' @param data A data frame with at least one column. Columns must have unique,
#'   non-empty names and contain one atomic value per row (for example,
#'   character, numeric, factor, or Date values).
#' @param group_by Optional character vector of key column names, ordered
#'   from outermost to innermost. Key columns are moved to the left, in this
#'   order. \code{NULL} displays every value in input column order.
#' @param sort If \code{TRUE}, sort records by the \code{group_by} columns
#'   (factor levels or ascending values, missing values last; ties keep input
#'   order) so each key combination is shown once. The default keeps input
#'   row order.
#' @param na_str Single string displayed for missing values.
#' @param digits Optional named numeric vector of decimal places for numeric
#'   columns, for example \code{c(AVAL = 2)}. Values must be whole numbers
#'   from 0 to 15. Unspecified columns retain their existing conversion.
#' @details Default column headers are the \code{"label"} attribute of each
#'   column (as set on ADaM datasets), or the column name. Each grouping
#'   column is blanked when its value and all preceding
#'   grouping values match the previous row. Nonconsecutive duplicates are
#'   not suppressed (use \code{sort = TRUE} to bring them together), and
#'   non-grouping columns are never suppressed. Missing values display as
#'   \code{na_str} and compare equal to other missing values for grouping;
#'   suppressed repeats are always blank. Other values are displayed as
#'   character text. Character sorting uses the C locale.
#' Date-times are displayed to whole seconds in the column's time zone.
#' Preformat the column as character for a different display.
#' Durations include their units.
#' Numeric values may appear in scientific notation unless \code{digits}
#' is supplied. Specified columns use fixed-decimal formatting. With
#' \code{options(tinyard.round_type = "round5")} or \code{"even"}, they use
#' the selected rounding; when unset, they retain base R formatting.
#' Preformat numeric columns as character for other display formats.
#'
#' Use input column names as display column IDs in \code{\link{modify_header}()}
#' and \code{\link{modify_spanning_header}()}. Add titles and footnotes with
#' \code{\link{add_title}()} and \code{\link{add_footnote}()}, and render with
#' \code{\link{as_tinytable}()}, \code{\link{as_rtf}()}, or
#' \code{flextable::as_flextable()}.
#' Console and Markdown output replace line breaks and tabs in cells with
#' spaces to keep each record on one row. Other formats may preserve line
#' breaks, depending on the renderer. Tinytable's Word export may trim
#' leading and trailing spaces from cells; use flextable when those spaces
#' are significant.
#' @returns A \code{\linkS4class{tinyard}} display object with no analysis
#'   results: \code{$ard} is an empty data frame and \code{$table_body}
#'   contains only the displayed columns.
#' @examples
#' records <- data.frame(Visit = c(2, 1, 1), Subject = c("01", "02", "01"))
#' attr(records$Subject, "label") <- "Subject ID"
#' listing <- tbl_listing(records, group_by = "Subject", sort = TRUE) |>
#'   add_title("Subject visits")
#' as_tinytable(listing)
#' @export
tbl_listing <- function(data, group_by = NULL, sort = FALSE, na_str = "",
                        digits = NULL) {
  if (!is.data.frame(data) || !length(data) || !.tlg_valid_names(data)) {
    stop("`data` must be a data frame with uniquely named columns.",
      call. = FALSE)
  }
  scalar_columns <- vapply(data, function(x) {
    is.atomic(x) && is.null(dim(x))
  }, logical(1))
  if (!all(scalar_columns)) {
    stop(sprintf("Listing columns must be atomic vectors: %s.",
      paste(shQuote(names(data)[!scalar_columns]), collapse = ", ")),
      call. = FALSE)
  }
  if (!is.null(group_by) &&
    (!.tlg_text_vector(group_by) || anyDuplicated(group_by) ||
      !all(group_by %in% names(data)))) {
    stop("`group_by` must name distinct columns in `data`.", call. = FALSE)
  }
  .tlg_flag(sort, "sort")
  if (!.tlg_scalar_text(na_str)) {
    stop("`na_str` must be a single non-missing string.", call. = FALSE)
  }
  if (!is.null(digits) &&
    (!is.numeric(digits) || is.object(digits) || !length(digits) ||
      is.null(names(digits)) || anyNA(names(digits)) ||
      any(!nzchar(names(digits))) || anyDuplicated(names(digits)) ||
      !all(names(digits) %in% names(data)) ||
      any(!is.finite(digits) | digits < 0 | digits > 15 |
        digits != trunc(digits)))) {
    stop("`digits` must be a named numeric vector of decimal places from 0 to 15 for listing columns.",
      call. = FALSE)
  }
  if (length(digits) && !all(vapply(data[names(digits)], function(x) {
    is.numeric(x) && !is.object(x)
  }, logical(1)))) {
    stop("`digits` columns must contain unclassed numeric values.", call. = FALSE)
  }
  labels <- vapply(data, function(x) {
    label <- attr(x, "label", exact = TRUE)
    if (.tlg_scalar_text(label) && nzchar(label)) label else NA_character_
  }, character(1))
  if (length(group_by)) {
    keep <- c(group_by, setdiff(names(data), group_by))
    if (sort && nrow(data) > 1L) {
      rows <- do.call(order, c(unname(as.list(data[group_by])),
        list(na.last = TRUE, method = "radix")))
      data <- data[rows, , drop = FALSE]
    }
    data <- data[keep]
    labels <- labels[keep]
  }

  body <- as.data.frame(lapply(names(data), function(id) {
    x <- data[[id]]
    text <- if (inherits(x, "POSIXct")) {
      format(x, "%Y-%m-%d %H:%M:%S", usetz = TRUE)
    } else if (inherits(x, "difftime")) {
      paste(as.character(as.numeric(x)), attr(x, "units"))
    } else if (id %in% names(digits)) {
      if (is.null(getOption("tinyard.round_type"))) {
        formatC(x, format = "f", digits = digits[[id]])
      } else {
        .tlg_format_fixed(x, digits[[id]], missing = na_str)
      }
    } else {
      as.character(x)
    }
    text[is.na(x) | is.na(text)] <- na_str
    text
  }), optional = TRUE, stringsAsFactors = FALSE)
  names(body) <- names(data)
  keys <- body[group_by]
  n <- nrow(body)
  if (n > 1L) {
    # Compare adjacent raw keys, not their (potentially identical) display text.
    same <- rep(TRUE, n - 1L)
    for (id in group_by) {
      x <- data[[id]]
      if (is.factor(x)) x <- as.character(x)
      key <- match(x, x)
      key[is.na(x)] <- 0L
      same <- same & key[-1L] == key[-n]
      body[[id]][c(FALSE, same)] <- ""
    }
  }
  ids <- names(body)
  align <- ifelse(vapply(data, is.numeric, logical(1)), "r", "l")
  meta <- list(
    headers = stats::setNames(ifelse(is.na(labels), ids, labels), ids),
    alignments = align,
    spanners = list(), footnotes = character(), Ns = numeric()
  )
  .new_tinyard(body, data.frame(), meta, list(kind = "listing", keys = keys))
}

