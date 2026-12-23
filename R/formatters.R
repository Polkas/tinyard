# Clinical rounding: half away from zero on the decimal
# value, so 2.675 -> "2.68"; sprintf() alone rounds the binary value and
# gives "2.67". signif() drops the representation error first.
#' Format fixed decimals using clinical half-away-from-zero rounding.
#' @noRd
.tlg_format_fixed <- function(values, digits) {
  digits <- rep_len(digits, length(values))
  text <- rep(.tlg_missing(), length(values))
  ok <- !is.na(values)
  scale <- 10^digits[ok]
  x <- values[ok]
  rounded <- sign(x) * floor(signif(abs(x) * scale, 15L) + 0.5) / scale
  rounded[rounded == 0] <- 0
  text[ok] <- sprintf("%.*f", digits[ok], rounded)
  text
}

# Every table builder displays a missing (not estimable) result as
# getOption("tinyard.missing", "NE"). The default avoids "-", which would
# read as a minus sign inside an interval such as "(-, -2.3)".
#' Display text for a missing (not estimable) result.
#' @noRd
.tlg_missing <- function() {
  label <- getOption("tinyard.missing", "NE")
  if (!.tlg_scalar_text(label)) {
    stop("`options(tinyard.missing)` must be a single non-missing string.",
      call. = FALSE)
  }
  label
}

# Default decimal places by ARD fmt_fn.
.tlg_digits <- c(integer = 0, percent = 1, decimal = 1)

#' Reject displayed results whose `fmt_fn` no table builder can format.
#' @noRd
.tlg_check_fmt_fn <- function(ard) {
  unknown <- !ard$fmt_fn %in% c(names(.tlg_digits), "pvalue")
  if (any(unknown)) {
    k <- which(unknown)[[1L]]
    .ard_stop("Unsupported `fmt_fn` `%s` for statistic `%s`.",
      ard$fmt_fn[k], ard$stat_name[k])
  }
  invisible(ard)
}

.tlg_stat_id_pattern <- "[A-Za-z_][A-Za-z0-9_.]*"

#' Parse statistic placeholders and literal brace escapes.
#' @noRd
.tlg_parse_template <- function(template, arg = "`template`") {
  if (!is.character(template) || length(template) != 1L ||
    !is.null(dim(template)) || is.na(template)) {
    stop(sprintf("%s must be one non-missing string.", arg), call. = FALSE)
  }
  pattern <- paste0("[{]{2}|[}]{2}|[{]", .tlg_stat_id_pattern, "[}]|[{}]")
  matches <- gregexpr(pattern, template)
  tokens <- regmatches(template, matches)[[1L]]
  if (any(tokens %in% c("{", "}"))) {
    stop(
      sprintf(paste(
        "Malformed statistic placeholder in %s;",
        "write {{ or }} for a literal brace."
      ), arg),
      call. = FALSE
    )
  }
  keys <- substring(tokens, 2L, nchar(tokens) - 1L)
  keys[tokens %in% c("{{", "}}")] <- NA_character_
  list(
    template = template, matches = matches, keys = keys,
    literal = substr(tokens, 1L, 1L)
  )
}

#' Substitute formatted values into a parsed display template.
#' @noRd
.tlg_fill_template <- function(parsed, text) {
  out <- parsed$literal
  out[!is.na(parsed$keys)] <- text
  template <- parsed$template
  regmatches(template, parsed$matches) <- list(out)
  template
}

#' Reject statistic IDs that are not valid in the current context.
#' @noRd
.tlg_check_stats <- function(stats, available, arg) {
  unknown <- setdiff(stats, available)
  if (length(unknown)) {
    stop(sprintf(
      "%s uses unknown statistic(s): %s. Available: %s.", arg,
      paste(unknown, collapse = ", "),
      paste(available, collapse = ", ")
    ), call. = FALSE)
  }
}

#' Validate common or statistic-specific decimal precision.
#' @noRd
.tlg_check_digits <- function(digits, arg = "`digits`") {
  if (is.null(digits)) {
    return(invisible())
  }
  named <- !is.null(names(digits))
  if (!is.numeric(digits) || !is.null(dim(digits)) || !length(digits) ||
    (!named && length(digits) != 1L) ||
    (named && !.tlg_valid_names(digits)) ||
    any(!is.finite(digits) | digits < 0 | digits != trunc(digits))) {
    stop(
      sprintf(paste(
        "%s must be one nonnegative whole number or a",
        "vector of them uniquely named by statistic."
      ), arg),
      call. = FALSE
    )
  }
  invisible()
}

# A scalar `digits` sets non-integer statistics; names override any one.
#' Resolve precision overrides against formatter defaults.
#' @noRd
.tlg_stat_digits <- function(keys, formats, digits) {
  out <- unname(.tlg_digits[formats])
  if (is.null(names(digits))) {
    if (length(digits)) out[formats != "integer"] <- digits
  } else {
    use <- keys %in% names(digits)
    out[use] <- digits[keys[use]]
  }
  out
}

#' Format numeric statistics and insert them into a template.
#' @noRd
.tlg_render_template <- function(template, values, formats, digits = NULL) {
  parsed <- .tlg_parse_template(template)
  if (!is.numeric(values) || !is.null(dim(values)) ||
    length(names(values)) != length(values) || !.tlg_valid_names(values)) {
    stop("`values` must be a numeric vector with unique, nonempty names.",
      call. = FALSE
    )
  }
  supported <- c(names(.tlg_digits), "pvalue")
  bad <- if (is.character(formats) && length(formats) == length(values)) {
    which(!formats %in% supported)
  } else {
    seq_along(values)
  }
  if (length(bad)) {
    stop(sprintf(
      "Unsupported `fmt_fn` for statistic(s) %s: %s. Supported formats: %s.",
      paste(names(values)[bad], collapse = ", "),
      paste(if (is.character(formats)) formats[bad] else "(not text)",
        collapse = ", "),
      paste(supported, collapse = ", ")
    ), call. = FALSE)
  }
  .tlg_check_digits(digits)
  keys <- parsed$keys[!is.na(parsed$keys)]
  i <- match(keys, names(values))
  if (anyNA(i)) {
    stop("Unknown statistic placeholder(s): ",
      paste0("{", unique(keys[is.na(i)]), "}", collapse = ", "), ".",
      call. = FALSE
    )
  }
  used <- formats[i]
  p <- used == "pvalue"
  used[p] <- "decimal"
  places <- .tlg_stat_digits(keys, used, digits)
  text <- .tlg_format_fixed(values[i], places)
  # p-values use display bounds (<0.001), with 3 decimals unless a
  # statistic-specific precision is given.
  for (k in which(p & !is.na(values[i]))) {
    named <- !is.null(names(digits)) && keys[[k]] %in% names(digits)
    text[[k]] <- .tlg_pvalue(values[i][[k]], if (named) places[[k]] else 3)
  }
  .tlg_fill_template(parsed, text)
}
