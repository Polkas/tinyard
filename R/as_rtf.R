# Twips (1/1440 inch): US Letter, 0.75 inch margins, level indent, and a
# 0.5 pt rule.
.rtf_twips_per_inch <- 1440
.rtf_letter <- c(short = 12240, long = 15840)
.rtf_margin <- 1080
.rtf_cell_gap <- 108
.rtf_indent <- 180
.rtf_rule <- "\\brdrs\\brdrw10"
# Decimal alignment and default widths estimate text width from Arial's
# digit advance (0.556 em); a point is 20 twips.
.rtf_twips_per_point <- 20
.rtf_digit_em <- 0.556
# A cell is numeric if it starts with a number, optionally after < or >.
# The aligned part is the first number's sign and integer digits.
.rtf_numeric <- "^[<>]?[-+]?[.]?[0-9]"
.rtf_integer <- "^[<>]?[-+]?[0-9]*"
# The label column takes 25% to 40% of the usable width by default.
.rtf_label_share <- c(0.25, 0.40)

#' Escape text as RTF, using signed UTF-16 units for non-ASCII text.
#' @noRd
.rtf_escape <- function(x) {
  if (length(x) != 1L || is.na(x)) {
    return("")
  }
  text <- enc2utf8(as.character(x))
  if (!validUTF8(text)) {
    stop("RTF text must be valid UTF-8.", call. = FALSE)
  }
  # CRLF is one logical break; a lone CR is still a line break.
  codepoints <- utf8ToInt(gsub("\r\n", "\n", text, fixed = TRUE))
  escaped <- intToUtf8(codepoints, multiple = TRUE)
  special <- match(codepoints, c(9L, 10L, 13L, 92L, 123L, 125L), nomatch = 0L)
  escaped[special > 0L] <- c(
    "\\tab ", "\\line ", "\\line ",
    "\\\\", "\\{", "\\}"
  )[special]
  unicode <- special == 0L & (codepoints < 32L | codepoints > 126L)
  escaped[unicode] <- vapply(codepoints[unicode], function(code) {
    if (code > 0xFFFFL) {
      value <- code - 0x10000L
      code <- c(
        0xD800L + bitwShiftR(value, 10L),
        0xDC00L + bitwAnd(value, 0x3FFL)
      )
    }
    # RTF takes signed UTF-16 code units, including both halves of a pair.
    paste0(sprintf("\\u%d?", (code + 32768L) %% 65536L - 32768L),
      collapse = ""
    )
  }, character(1L))
  paste0(escaped, collapse = "")
}

#' Serialize a cell edge as a rule or an explicitly absent border.
#' @noRd
.rtf_border <- function(side, rule) {
  paste0("\\clbrdr", side, ifelse(rule, .rtf_rule, "\\brdrnil"))
}

# `top`, `bottom`, `bold`, `indent`, `merge`, and `tabs` are recycled
# across cells. \trkeep keeps this row on one page; \trkeepfollow and
# \keepn ask readers to keep it with the next row, which is what holds a
# block. `merge` is "" for a plain cell, "first" to start a horizontal
# merge (\clmgf), or "merged" to continue it (\clmrg).
#' Serialize a row with per-cell styles and pagination controls.
#' @noRd
.rtf_row <- function(values, ends, align, font, top = FALSE, bottom = FALSE,
                     bold = FALSE, indent = FALSE, header = FALSE,
                     keep_next = FALSE, tabs = NA, merge = "") {
  row <- paste0(
    "\\trowd\\trleft0\\trgaph", .rtf_cell_gap, "\\trkeep",
    if (keep_next) "\\trkeepfollow",
    if (header) "\\trhdr"
  )
  merge <- rep_len(merge, length(ends))
  # Rules sit on cell edges: some readers drop row-level borders when
  # the cell borders are explicitly nil.
  cells <- paste0(
    c("", "\\clmgf", "\\clmrg")[match(merge, c("", "first", "merged"))],
    if (header) "\\clvertalb" else "\\clvertalt",
    .rtf_border("t", top), .rtf_border("l", FALSE),
    .rtf_border("b", bottom), .rtf_border("r", FALSE),
    "\\cellx", as.integer(ends)
  )
  values <- vapply(values, .rtf_escape, character(1L))
  # Aligned cells right-align the first number's integer part on a right
  # tab, then continue from a left tab just after it.
  tabs <- rep_len(tabs, length(values))
  aligned <- !is.na(tabs)
  lead <- regmatches(values, regexpr(.rtf_integer, values))
  values[aligned] <- paste0(
    "\\tab ", lead[aligned], "\\tab ",
    substring(values[aligned], nchar(lead[aligned]) + 1L)
  )
  text <- paste0(
    "\\pard\\plain\\intbl", font,
    ifelse(aligned, paste0("\\ql\\tqr\\tx", tabs, "\\tx", tabs + 1L),
      paste0("\\q", align)
    ),
    if (keep_next) "\\keepn",
    ifelse(indent, paste0("\\li", .rtf_indent), ""),
    ifelse(bold, "\\b", ""),
    ifelse(aligned, "", " "),
    values, "\\cell"
  )
  paste(c(row, cells, text, "\\row"), collapse = "\n")
}

# Indent depth of each row: leading spaces or no-break spaces in the label,
# plus one level for nested rows.
#' Row indent depths for keep-with-next chaining.
#' @noRd
.rtf_depth <- function(label, nested) {
  if (is.null(label)) return(4L * nested)
  label <- as.character(label)
  label[is.na(label)] <- ""
  nchar(label) - nchar(sub("^[ \u00a0]+", "", label)) + 4L * nested
}

# The label column gets its share of the longest text (label, header line,
# or other cell), bounded to 25% to 40% of the width; the other columns
# share the rest equally.
#' Default column shares of the usable width.
#' @noRd
.rtf_shares <- function(body, headers, nested, stub) {
  count <- length(body)
  if (count == 1L) {
    return(rep(1 / count, count))
  }
  if (is.null(stub)) {
    chars <- vapply(seq_len(count), function(j) {
      text <- c(strsplit(headers[[j]], "\r\n?|\n")[[1L]],
        unlist(strsplit(body[[j]], "\r\n?|\n"), use.names = FALSE))
      max(1L, nchar(text, type = "width"))
    }, numeric(1L))
    chars <- pmax(8, pmin(32, chars))
    return(chars / sum(chars))
  }
  label <- match(stub, names(body))
  chars <- vapply(seq_len(count), function(j) {
    text <- c(strsplit(headers[[j]], "\r\n?|\n")[[1L]],
      paste0(if (j == label) ifelse(nested, "    ", ""), body[[j]]))
    max(1L, nchar(text, type = "width"))
  }, numeric(1L))
  share <- min(max(chars[[label]] / sum(chars), .rtf_label_share[[1L]]),
    .rtf_label_share[[2L]])
  out <- rep((1 - share) / (count - 1L), count)
  out[[label]] <- share
  out
}

#' Allocate cumulative cell boundaries within the page width.
#' @noRd
.rtf_positions <- function(col_widths, shares, count, usable, listing) {
  if (is.null(col_widths)) {
    widths <- shares * usable
  } else {
    if (!is.numeric(col_widths) || length(col_widths) != count ||
      any(!is.finite(col_widths)) || any(col_widths <= 0)) {
      stop("`col_widths` must contain one positive finite width in inches ",
        "per column (", count, " columns).",
        call. = FALSE
      )
    }
    if (sum(col_widths) > usable / .rtf_twips_per_inch) {
      # Normalize before multiplying or summing to avoid overflow.
      widths <- col_widths / max(col_widths)
      widths <- widths * (usable / sum(widths))
    } else {
      widths <- col_widths * .rtf_twips_per_inch
    }
  }
  # A cell narrower than its padding has no room for text.
  padding <- 2 * .rtf_cell_gap
  ends <- pmin(as.integer(round(cumsum(widths))), as.integer(usable))
  if (any(widths <= padding) || (listing && any(diff(c(0L, ends)) <= padding))) {
    stop(sprintf(paste(
      "Each column must be wider than its %.2f inch cell padding after",
      "fitting the %.2f inch usable width; use fewer or narrower columns,",
      "landscape orientation, or larger `col_widths` for narrow columns."),
      padding / .rtf_twips_per_inch, usable / .rtf_twips_per_inch),
      call. = FALSE)
  }
  ends
}

# The spanner tier uses the full column grid: each spanner merges its
# columns (\clmgf then \clmrg) so every reader places it over the same
# cell boundaries as the column headers. Merged cells are underlined;
# other cells stay blank.
#' Serialize the repeating spanning-header tier on the column grid.
#' @noRd
.rtf_spanner_row <- function(spanners, columns, ends, font) {
  values <- character(length(columns))
  merge <- character(length(columns))
  for (i in seq_along(spanners)) {
    span <- which(columns %in% spanners[[i]])
    values[span[[1L]]] <- names(spanners)[[i]]
    merge[span] <- "merged"
    merge[span[[1L]]] <- "first"
  }
  .rtf_row(values, ends, "c", font,
    top = TRUE,
    bottom = nzchar(merge), bold = TRUE, header = TRUE,
    keep_next = TRUE, merge = merge
  )
}

# One alignment tab per column, from the cell's left text edge. Each
# numeric cell right-aligns its first number's integer part (with any
# leading <, >, or sign) on the tab, so units digits line up whatever
# follows: "12 (13.9%)", "40.5 (10.6)", "52.0, 89.0", and "<0.001" align
# on "12", "40", "52", and "<0". The tab leaves room for the longest
# integer part and centres the widest aligned block in the cell. Cells
# that do not start with a number (labels, blanks, dashes, "NE") keep
# their column alignment (NA).
#' Estimate alignment tab positions for numeric display cells.
#' @noRd
.rtf_decimal_tabs <- function(body, eligible, ends, font_size, listing) {
  inner <- diff(c(0, ends)) - 2 * .rtf_cell_gap
  char <- font_size * .rtf_twips_per_point * .rtf_digit_em
  tabs <- lapply(seq_along(body), function(j) {
    text <- as.character(body[[j]])
    numeric <- !is.na(text) & grepl(.rtf_numeric, text)
    if (listing) numeric <- numeric & !grepl("[eE][+-]?[0-9]+$", text)
    if (!eligible[j] || (listing && inner[j] < 2L) || !any(numeric)) {
      return(rep(NA_integer_, length(text)))
    }
    width <- nchar(text[numeric], type = "width")
    before <- attr(regexpr(.rtf_integer, text[numeric]), "match.length")
    lead <- max(before) * char
    block <- lead + max(width - before) * char
    tab <- min(inner[j] - 1, lead + max(0, (inner[j] - block) / 2))
    ifelse(numeric, as.integer(round(max(1, tab))), NA_integer_)
  })
  matrix(unlist(tabs), ncol = length(body))
}

#' Set Letter page dimensions and return the usable width in twips.
#' @noRd
.rtf_page <- function(landscape, margin = .rtf_margin) {
  size <- if (landscape) rev(.rtf_letter) else .rtf_letter
  width <- size[[1L]]
  height <- size[[2L]]
  setup <- paste0(
    "\\paperw", width, "\\paperh", height,
    if (landscape) "\\landscape",
    "\\margl", margin, "\\margr", margin,
    "\\margt", margin, "\\margb", margin
  )
  list(setup = setup, usable = width - 2 * margin)
}

#' Serialize escaped text as one RTF paragraph per entry.
#' @noRd
.rtf_paragraphs <- function(text, font, controls) {
  if (!length(text)) {
    return(character())
  }
  paste0(
    "\\pard\\plain", controls, font, " ",
    vapply(text, .rtf_escape, character(1L)), "\\par"
  )
}

# Titles repeat on every page in the header; none emits no header group.
#' Place table titles in the repeating page header.
#' @noRd
.rtf_page_header <- function(titles, font) {
  if (!length(titles)) {
    return(character())
  }
  paste0(
    "{\\header\n",
    paste(.rtf_paragraphs(titles, font, "\\qc"), collapse = "\n"), "}"
  )
}

# Readers that do not update fields show the stored results, so they
# show "Page ? of ?" rather than a misleading page count.
#' Write page footnotes, if any, and the page-number fields in the footer.
#' @noRd
.rtf_page_footer <- function(font, footnotes = character()) {
  field <- function(name) {
    paste0("{\\field{\\*\\fldinst ", name, "}{\\fldrslt ?}}")
  }
  paste0(
    "{\\footer\n",
    paste0(.rtf_paragraphs(footnotes, font, "\\ql"), "\n", collapse = ""),
    "\\pard\\plain\\qr", font,
    if (length(footnotes)) "\\sb120", " Page ", field("PAGE"),
    " of ", field("NUMPAGES"), "\\par}"
  )
}

#' @rdname render
#' @order 2
#' @export
as_rtf <- function(x, file = NULL,
                   orientation = c("landscape", "portrait"),
                   font_size = 9, col_widths = NULL, decimal = TRUE,
                   footnotes = c("page", "table"), repeat_keys = FALSE) {
  orientation <- match.arg(orientation)
  placement <- match.arg(footnotes)
  if (!is.numeric(font_size) || length(font_size) != 1L ||
    !is.finite(font_size) || font_size < 0.5 || font_size > 72) {
    stop("`font_size` must be a finite number between 0.5 and 72 points.",
      call. = FALSE
    )
  }
  if (!is.null(file) && (!is.character(file) || length(file) != 1L ||
    is.na(file) || !nzchar(file))) {
    stop("`file` must be NULL or a non-empty path.", call. = FALSE)
  }
  if (!isTRUE(decimal) && !isFALSE(decimal)) {
    stop("`decimal` must be TRUE or FALSE.", call. = FALSE)
  }
  .tlg_flag(repeat_keys, "repeat_keys")
  display <- .tlg_display(x)
  body <- display$body
  if (repeat_keys) {
    if (!.tlg_is_listing(x)) {
      stop("`repeat_keys = TRUE` requires a listing.", call. = FALSE)
    }
    keys <- x@state[["keys"]]
    if (is.null(keys)) {
      stop("This listing does not retain grouping values; rebuild it with `tbl_listing()` before using `repeat_keys = TRUE`.",
        call. = FALSE)
    }
    if (length(keys)) body[names(keys)] <- keys
  }
  columns <- names(body)
  if (!length(columns)) {
    stop("`x` must have at least one display column.", call. = FALSE)
  }
  row_type <- display$row_type
  stub <- display$stub
  # An empty table shows one "No data" row.
  if (!nrow(body)) {
    body <- .tlg_empty_body(body, stub)
    row_type <- "term"
  }
  n <- nrow(body)
  font <- paste0("\\f0\\fs", round(2 * font_size))
  page <- .rtf_page(orientation == "landscape")
  nested <- row_type %in% c("level", "missing")
  ends <- .rtf_positions(col_widths,
    .rtf_shares(body, display$headers, nested, stub),
    length(columns), page$usable, is.null(stub))
  align <- display$alignments
  spanners <- display$spanners
  footnotes <- display$footnotes
  in_table <- placement == "table" && length(footnotes) > 0L
  titles <- as.character(display$titles)

  heading <- .rtf_row(display$headers, ends, align, font,
    top = !length(spanners), bottom = TRUE, bold = TRUE,
    header = TRUE, keep_next = TRUE
  )
  is_label <- columns %in% stub
  # Chain each variable's label to its level and missing rows, any heading
  # to a more indented next row (system organ class to preferred term, a
  # term to its grade rows, a stratum heading to its block), and the last
  # block to footnotes after the table, but never one block to the next.
  variable <- display$variable
  same_variable <- if (is.null(stub)) rep(FALSE, n - 1L) else
    variable[-1L] == variable[-n]
  depth <- .rtf_depth(if (!is.null(stub)) body[[stub]], nested)
  deeper <- depth[-1L] > depth[-n]
  keep_next <- c((nested[-1L] & same_variable) | deeper, in_table)
  eligible <- if (is.null(stub)) align == "r" else !is_label
  tabs <- if (decimal) {
    .rtf_decimal_tabs(body, eligible, ends, font_size, is.null(stub))
  }
  rows <- vapply(seq_len(n), function(i) {
    .rtf_row(lapply(body, `[[`, i), ends, align, font,
      bottom = i == n,
      bold = is_label & row_type[i] == "label",
      indent = is_label & nested[i], keep_next = keep_next[i],
      tabs = if (decimal) tabs[i, ] else NA
    )
  }, character(1L))
  # Footnotes after the table chain to each other; the last one ends the
  # keep chain.
  notes <- if (in_table) {
    .rtf_paragraphs(footnotes, font, paste0(
      "\\keep",
      ifelse(seq_along(footnotes) < length(footnotes), "\\keepn", ""),
      "\\sb120"
    ))
  }

  result <- paste(c(
    "{\\rtf1\\ansi\\deff0\\uc1",
    "{\\fonttbl{\\f0\\fswiss Arial;}}",
    page$setup,
    .rtf_page_header(titles, font),
    .rtf_page_footer(font, if (!in_table) footnotes),
    if (length(spanners)) .rtf_spanner_row(spanners, columns, ends, font),
    heading,
    rows,
    notes,
    "}"
  ), collapse = "\n")
  if (is.null(file)) {
    return(result)
  }
  writeLines(result, con = file, useBytes = TRUE)
  invisible(file)
}
