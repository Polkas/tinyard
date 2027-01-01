#' Validate one ARD argument and restore CSV-reader column types.
#' @noRd
.ard_validated <- function(ard, arg) {
  if (methods::is(ard, "tinyard")) {
    .ard_stop(paste(
      "%s is a tinyard table; pass the full ARD returned by the producer",
      "(a table's `$ard` has no layout rows)."
    ), arg)
  }
  if (!is.data.frame(ard)) .ard_stop("%s must be an ARD data frame.", arg)
  ard <- .ard_wire_restore(ard)
  problem <- .ard_wire_problem(ard)
  if (!is.null(problem)) .ard_stop("Invalid %s: %s", arg, problem)
  rownames(ard) <- NULL
  ard
}

#' Find the maximum number of group and stratum pairs across ARDs.
#' @noRd
.ard_wire_depths <- function(ards) {
  vapply(c("group", "strata"), function(stem) {
    max(vapply(ards, function(ard) {
      length(.ard_wire_pairs(names(ard), stem)) %/% 2L
    }, integer(1)))
  }, integer(1))
}

.ard_legacy_selectors <- c("group_var", "group_level", "strata_var", "strata_level")

#' Combine analysis results data from several producers
#'
#' Stack ARDs, for example from \code{\link{ard_ae}()} and
#' \code{\link{ard_lab_shift}()} on the same safety population, into one
#' data frame that can be saved and reloaded as a single file.
#'
#' @param ... One or more ARD data frames, as returned by the \code{ard_*}
#'   producers or \code{\link{read_ard_csv}()}. Pipe the first in, or bind a
#'   list with \code{do.call(bind_ard, ards)}.
#' @details Each input is validated against the ARD schema. Shorter group
#'   and stratum tuples are padded with missing pairs. Rows are stacked in
#'   input order and exact duplicate rows are dropped, keeping the first.
#'   This lets producers that share layout rows combine: two analyses of the
#'   same population grouped by the same column both store identical group
#'   design rows (display order and group \code{N}), which appear once in
#'   the result.
#'
#'   A result key (all numbered group and stratum name/level pairs,
#'   \code{variable}, \code{context}, and \code{stat_name})
#'   that occurs in two inputs with a different \code{stat_value},
#'   \code{variable_label}, \code{stat_label}, or \code{fmt_fn} is an error
#'   naming the key, the inputs, and the differing columns. Distinct
#'   joint-group tuples remain distinct even when their display labels
#'   coincide. A typical cause of a conflict is two analyses on different
#'   populations: their group \code{N} design
#'   rows disagree. Keep such analyses as separate ARDs, and record the
#'   population, filters, and program of each in a manifest kept alongside
#'   them; the ARD has no column for provenance, so stacking results of
#'   different populations would make them indistinguishable.
#'
#'   Display builders select their own rows, so \code{\link{tbl_ae}()} and
#'   \code{\link{tbl_lab_shift}()} rebuild their tables from a combined
#'   ARD. \code{\link{tbl_summary}()} accounts for every row of its input,
#'   so pass it the ARD of a single \code{\link{ard_summary}()} call.
#' @returns A data frame with the ARD columns and unique result keys.
#' @seealso \code{\link{ard_continuous}}, \code{\link{write_ard_csv}()},
#'   \code{\link{compare_ard}()}
#' @examples
#' saf <- subset(adsl, SAFFL == "Y")
#' ae <- ard_ae(adae, by = "TRT01A", subject = "USUBJID",
#'   soc = "AEBODSYS", pt = "AEDECOD", population = saf)
#' lab <- ard_lab_shift(subset(adlb, AVISITN > 0), saf, by = "TRT01A",
#'   subject = "USUBJID", parameter = "PARAMCD", baseline = "BNRIND",
#'   post_baseline = "ANRIND", categories = c("LOW", "NORMAL", "HIGH"),
#'   post_rule = "max")
#' safety <- bind_ard(ae, lab)
#' nrow(safety) < nrow(ae) + nrow(lab) # shared group rows appear once
#' tbl_ae(safety)
#' tbl_lab_shift(safety)
#' @export
bind_ard <- function(...) {
  ards <- list(...)
  if (!length(ards)) .ard_stop("`...` must contain one or more ARDs.")
  ards <- Map(.ard_validated, ards, sprintf("ARD %d", seq_along(ards)))
  depth <- .ard_wire_depths(ards)
  ards <- lapply(ards, .ard_wire_pad, k = depth[["group"]],
    m = depth[["strata"]])
  source <- rep(seq_along(ards), vapply(ards, nrow, integer(1)))
  ard <- do.call(rbind, unname(ards))
  keep <- !duplicated(ard)
  ard <- ard[keep, , drop = FALSE]
  source <- source[keep]
  keys <- .ard_wire_keys(ard)
  dup <- duplicated(keys)
  if (any(dup)) {
    conflicts <- unique(keys[dup])
    shown <- utils::head(conflicts, 3L)
    detail <- vapply(shown, function(key) {
      i <- which(keys == key)
      differ <- c("variable_label", "stat_label", "stat_value", "fmt_fn")
      differ <- differ[vapply(differ, function(col) {
        length(unique(ard[[col]][i])) > 1L
      }, logical(1))]
      sprintf("%s in ARDs %s (differs in %s)",
        .ard_wire_format_key(ard[i[[1L]], , drop = FALSE]),
        paste(unique(source[i]), collapse = " and "),
        paste(differ, collapse = ", "))
    }, character(1))
    .ard_stop(paste(
      "ARDs give different rows for %d result key(s): %s. Analyses on",
      "different populations or with different settings must be kept as",
      "separate ARDs."
    ), length(conflicts), paste(detail, collapse = "; "))
  }
  rownames(ard) <- NULL
  ard
}

#' Encode ARD text values for CSV: quoted text, empty for missing.
#' @noRd
.ard_csv_text <- function(x) {
  x <- enc2utf8(x)
  out <- paste0("\"", gsub("\"", "\"\"", x, fixed = TRUE), "\"")
  out[is.na(x)] <- ""
  out
}

# R's decimal reader is not correctly rounded for every 17-digit string, so
# use the shortest of 15, 16 or 17 significant digits that R reads back
# exactly, falling back to exact hexadecimal ("%a", e.g. "0x1.8p+1").
#' Encode doubles as text that as.numeric() reads back identically.
#' @noRd
.ard_csv_number <- function(x) {
  x <- as.double(x)
  read <- function(text) suppressWarnings(as.numeric(text))
  out <- sprintf("%.15g", x)
  for (fmt in c("%.16g", "%.17g", "%a")) {
    bad <- is.finite(x) & read(out) != x
    if (!any(bad)) break
    out[bad] <- sprintf(fmt, x[bad])
  }
  if (any(is.finite(x) & read(out) != x)) {
    .ard_stop("Some stat_value numbers cannot be written exactly.")
  }
  out
}

#' Save or read analysis results data as lossless CSV
#'
#' Write an ARD to a CSV file and read it back with the same column types,
#' missing values, and numbers, so the reloaded ARD is
#' \code{\link{identical}} to the original and rebuilds the same tables.
#'
#' @param ard An ARD data frame, as returned by an \code{ard_*} producer or
#'   \code{\link{bind_ard}()}.
#' @param file Path of the CSV file.
#' @details The file is UTF-8 CSV with a header row of the ARD
#'   columns, in schema order, and \code{"\n"} line endings. Text values are
#'   always enclosed in double quotes, with embedded quotes doubled; a
#'   missing text value is an empty, unquoted field. So a missing
#'   \code{group1_level} (\code{,,}) is distinct from an empty string
#'   (\code{,"",}) and from a treatment group named \code{"NA"}
#'   (\code{,"NA",}). \code{stat_value} is unquoted and written with the
#'   fewest of 15, 16, or 17 significant digits (\code{sprintf("\%.17g")})
#'   that \code{\link{as.numeric}()} reads back as exactly the same double;
#'   the rare value that R's decimal reader cannot reproduce is written in
#'   exact hexadecimal notation (\code{sprintf("\%a")}, such as
#'   \code{0x1.8p+1}). Non-finite values are written as \code{NA},
#'   \code{NaN}, \code{Inf}, and \code{-Inf}.
#'
#'   \code{read_ard_csv()} parses this format without type guessing. It
#'   also accepts unquoted text written by other tools, where an empty field
#'   or \code{NA} means missing, and \code{\link[utils]{write.csv}()} output
#'   of an ARD written without row names (which may round numbers). The result is
#'   validated as an ARD: columns, types, and unique result keys. Files
#'   using the old scalar group/stratum header must be regenerated.
#'
#'   Results are written at full precision, never rounded. The file holds
#'   aggregate results only, but small counts can still disclose information
#'   about individuals; review files before sharing.
#' @returns \code{write_ard_csv()} returns \code{file} invisibly.
#'   \code{read_ard_csv()} returns the ARD data frame.
#' @seealso \code{\link{ard_continuous}}, \code{\link{bind_ard}()},
#'   \code{\link{compare_ard}()}
#' @examples
#' ard <- ard_summary(adsl, by = "TRT01A", variables = c("AGE", "SEX"))
#' path <- tempfile(fileext = ".csv")
#' write_ard_csv(ard, path)
#' saved <- read_ard_csv(path)
#' identical(saved, ard)
#' tbl_summary(saved)
#' unlink(path)
#' @export
write_ard_csv <- function(ard, file) {
  ard <- .ard_validated(ard, "`ard`")
  if (!.tlg_scalar_text(file) || !nzchar(file)) {
    .ard_stop("`file` must be one file path.")
  }
  schema <- names(ard)
  columns <- lapply(schema, function(col) {
    x <- ard[[col]]
    if (col == "stat_value") .ard_csv_number(x) else
      .ard_csv_text(x)
  })
  lines <- c(
    paste(.ard_csv_text(schema), collapse = ","),
    if (nrow(ard)) do.call(paste, c(columns, sep = ","))
  )
  text <- paste0(paste(lines, collapse = "\n"), "\n")
  con <- file(file, open = "wb")
  on.exit(close(con))
  writeBin(charToRaw(enc2utf8(text)), con)
  invisible(file)
}

#' @rdname write_ard_csv
#' @export
read_ard_csv <- function(file) {
  if (!.tlg_scalar_text(file) || !file.exists(file)) {
    .ard_stop("`file` must be the path of an existing CSV file.")
  }
  size <- file.info(file)$size
  text <- rawToChar(readBin(file, "raw", size))
  Encoding(text) <- "UTF-8"
  if (!validUTF8(text)) .ard_stop("`file` is not UTF-8 encoded text.")
  text <- sub("^\ufeff", "", text)
  if (!nzchar(text)) .ard_stop("`file` is empty; expected an ARD header row.")
  if (!grepl("\n$", text)) text <- paste0(text, "\n")
  # Each field is quoted text (embedded quotes doubled) or unquoted text,
  # followed by a comma or a line end; \G anchors matches end to end.
  pattern <- "\\G(\"(?:[^\"]|\"\")*+\"|[^,\"\r\n]*)(,|\r?\n)"
  match <- gregexpr(pattern, text, perl = TRUE)[[1L]]
  lengths <- attr(match, "match.length")
  if (match[[1L]] != 1L || sum(lengths) != nchar(text)) {
    parsed <- if (match[[1L]] == 1L) sum(lengths) else 0L
    line <- lengths(regmatches(substr(text, 1L, parsed),
      gregexpr("\n", substr(text, 1L, parsed)))) + 1L
    .ard_stop("`file` is not valid CSV near line %d (check quoting).", line)
  }
  tokens <- regmatches(text, list(match))[[1L]]
  end <- grepl("\n$", tokens)
  field <- sub(",$|\r?\n$", "", tokens)
  quoted <- startsWith(field, "\"")
  value <- field
  value[quoted] <- gsub("\"\"", "\"",
    substr(field[quoted], 2L, nchar(field[quoted]) - 1L), fixed = TRUE)
  value[!quoted & field %in% c("", "NA")] <- NA_character_
  row <- c(1L, utils::head(cumsum(end), -1L) + 1L)
  width <- tabulate(row)
  header <- value[row == 1L]
  if (any(header %in% .ard_legacy_selectors)) {
    .ard_stop(paste(
      "`file` has a legacy ARD header; regenerate the ARD with the current",
      "producer and write it again with `write_ard_csv()`."
    ))
  }
  # Check an empty, typed header first so a malformed schema cannot be
  # mistaken for a row width or conversion problem.
  proto <- as.data.frame(lapply(header, function(col) {
    if (identical(col, "stat_value")) numeric() else character()
  }))
  names(proto) <- header
  problem <- .ard_wire_problem(proto)
  if (!is.null(problem)) .ard_stop("`file` header is not an ARD: %s", problem)
  if (any(width != length(header))) {
    .ard_stop("Row %d of `file` (the header is row 1) has %d fields; expected %d.",
      which(width != length(header))[[1L]],
      width[width != length(header)][[1L]], length(header))
  }
  cells <- matrix(value[row > 1L], ncol = length(header), byrow = TRUE)
  ard <- as.data.frame(cells, stringsAsFactors = FALSE)
  names(ard) <- header
  number <- ard$stat_value
  ard$stat_value <- suppressWarnings(as.numeric(number))
  bad <- !is.na(number) & is.na(ard$stat_value) & number != "NaN"
  if (any(bad)) {
    .ard_stop("`file` stat_value is not numeric in row %d: \"%s\".",
      which(bad)[[1L]] + 1L, number[bad][[1L]])
  }
  .ard_validated(ard, "`file`")
}
