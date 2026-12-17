# Twips (1/1440 inch): US Letter, 0.75 inch margins, level indent, and a
# 0.5 pt rule.
.rtf_twips_per_inch <- 1440
.rtf_letter <- c(short = 12240, long = 15840)
.rtf_margin <- 1080
.rtf_cell_gap <- 108
.rtf_indent <- 180
.rtf_rule <- "\\brdrs\\brdrw10"
# Decimal alignment estimates text width from Arial's digit advance
# (0.556 em); a point is 20 twips.
.rtf_twips_per_point <- 20
.rtf_digit_em <- 0.556
# A cell is numeric if it starts with a number, optionally after < or >.
.rtf_numeric <- "^[<>]?[-+]?[.]?[0-9]"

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

# `top`, `bottom`, `bold`, and `indent` are recycled across cells.
# \trkeep keeps this row on one page; \trkeepfollow and \keepn ask
# readers to keep it with the next row, which is what holds a block.
#' Serialize a row with per-cell styles and pagination controls.
#' @noRd
.rtf_row <- function(values, ends, align, font, top = FALSE, bottom = FALSE,
                     bold = FALSE, indent = FALSE, header = FALSE,
                     keep_next = FALSE, tabs = NA) {
  row <- paste0(
    "\\trowd\\trleft0\\trgaph", .rtf_cell_gap, "\\trkeep",
    if (keep_next) "\\trkeepfollow",
    if (header) "\\trhdr"
  )
  # Rules sit on cell edges: some readers drop row-level borders when
  # the cell borders are explicitly nil.
  cells <- paste0(
    if (header) "\\clvertalb" else "\\clvertalt",
    .rtf_border("t", top), .rtf_border("l", FALSE),
    .rtf_border("b", bottom), .rtf_border("r", FALSE),
    "\\cellx", as.integer(ends)
  )
  decimal <- !is.na(rep_len(tabs, length(values)))
  text <- paste0(
    "\\pard\\plain\\intbl", font,
    ifelse(decimal, paste0("\\ql\\tqdec\\tx", tabs),
      paste0("\\q", align)
    ),
    if (keep_next) "\\keepn",
    ifelse(indent, paste0("\\li", .rtf_indent), ""),
    ifelse(bold, "\\b", ""),
    ifelse(decimal, "\\tab ", " "),
    vapply(values, .rtf_escape, character(1L)), "\\cell"
  )
  paste(c(row, cells, text, "\\row"), collapse = "\n")
}

#' Allocate cumulative cell boundaries within the page width.
#' @noRd
.rtf_positions <- function(col_widths, count, usable) {
  if (count > usable) {
    stop("Too many display columns to fit on the page.", call. = FALSE)
  }
  if (is.null(col_widths)) {
    return(round(seq_len(count) * usable / count))
  }
  if (!is.numeric(col_widths) || length(col_widths) != count ||
    any(!is.finite(col_widths)) || any(col_widths <= 0)) {
    stop("`col_widths` must contain one positive finite width in inches ",
      "per column.",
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
  positions <- round(cumsum(widths))
  previous <- 0
  for (i in seq_len(count)) {
    # Every remaining cell must have at least one twip.
    previous <- max(previous + 1, min(positions[i], usable - count + i))
    positions[i] <- previous
  }
  positions
}

# One cell per contiguous run: a spanner ends at its last column's boundary.
# Uncovered runs stay blank; labelled cells are underlined.
#' Serialize a repeating header tier from contiguous column runs.
#' @noRd
.rtf_spanner_row <- function(spanners, columns, ends, font) {
  groups <- integer(length(columns))
  for (i in seq_along(spanners)) {
    groups[columns %in% spanners[[i]]] <- i
  }
  runs <- rle(groups)
  .rtf_row(c("", names(spanners))[runs$values + 1L],
    ends[cumsum(runs$lengths)], "c", font,
    top = TRUE,
    bottom = runs$values > 0L, bold = TRUE, header = TRUE,
    keep_next = TRUE
  )
}

# One decimal tab per column, from the cell's left text edge: readers
# align each cell's first "." (or its end if none) on the tab. The tab
# leaves room for the longest part before the point and centres the
# widest aligned block in the cell. Cells that do not start with a number
# (labels, blanks, dashes) keep their alignment (NA).
#' Estimate decimal tab positions for numeric display cells.
#' @noRd
.rtf_decimal_tabs <- function(body, columns, ends, font_size) {
  inner <- diff(c(0, ends)) - 2 * .rtf_cell_gap
  char <- font_size * .rtf_twips_per_point * .rtf_digit_em
  tabs <- lapply(seq_along(columns), function(j) {
    text <- as.character(body[[j]])
    numeric <- !is.na(text) & grepl(.rtf_numeric, text)
    if (columns[j] == "label" || !any(numeric)) {
      return(rep(NA_integer_, length(text)))
    }
    point <- regexpr(".", text[numeric], fixed = TRUE)
    width <- nchar(text[numeric])
    before <- ifelse(point > 0L, point - 1L, width)
    lead <- max(before) * char
    block <- lead + max(width - before) * char
    tab <- min(inner[j], lead + max(0, (inner[j] - block) / 2))
    ifelse(numeric, as.integer(round(tab)), NA_integer_)
  })
  matrix(unlist(tabs), ncol = length(columns))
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

#' Write the page-number and total-page fields in the footer.
#' @noRd
.rtf_page_footer <- function(font) {
  field <- function(name) {
    paste0("{\\field{\\*\\fldinst ", name, "}{\\fldrslt 1}}")
  }
  paste0(
    "{\\footer\\pard\\plain\\qr", font, " Page ", field("PAGE"),
    " of ", field("NUMPAGES"), "\\par}"
  )
}

#' @rdname render
#' @order 2
#' @export
as_rtf <- function(x, file = NULL,
                   orientation = c("landscape", "portrait"),
                   font_size = 9, col_widths = NULL, decimal = TRUE) {
  orientation <- match.arg(orientation)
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
  display <- .tlg_display(x)
  body <- display$body
  columns <- names(body)
  if (!length(columns)) {
    stop("`x` must have at least one display column.", call. = FALSE)
  }
  n <- nrow(body)
  font <- paste0("\\f0\\fs", round(2 * font_size))
  page <- .rtf_page(orientation == "landscape")
  ends <- .rtf_positions(col_widths, length(columns), page$usable)
  align <- display$alignments
  spanners <- display$spanners
  footnotes <- display$footnotes
  titles <- as.character(display$titles)

  heading <- .rtf_row(display$headers, ends, align, font,
    top = !length(spanners), bottom = TRUE, bold = TRUE,
    header = TRUE,
    keep_next = n > 0L || length(footnotes) > 0L
  )
  row_type <- display$row_type
  nested <- row_type %in% c("level", "missing")
  is_label <- columns == "label"
  # Chain each variable's label to its level and missing rows, and the
  # last block to the footnotes, but never one block to the next.
  keep_next <- c(nested[-1L], length(footnotes) > 0L)
  tabs <- if (decimal) .rtf_decimal_tabs(body, columns, ends, font_size)
  rows <- vapply(seq_len(n), function(i) {
    .rtf_row(lapply(body, `[[`, i), ends, align, font,
      bottom = i == n,
      bold = is_label & row_type[i] == "label",
      indent = is_label & nested[i], keep_next = keep_next[i],
      tabs = if (decimal) tabs[i, ] else NA
    )
  }, character(1L))
  # Footnotes chain to each other; the last one ends the keep chain.
  notes <- .rtf_paragraphs(footnotes, font, paste0(
    "\\keep", ifelse(seq_along(footnotes) < length(footnotes), "\\keepn", ""),
    "\\sb120"
  ))

  result <- paste(c(
    "{\\rtf1\\ansi\\deff0\\uc1",
    "{\\fonttbl{\\f0\\fswiss Arial;}}",
    page$setup,
    .rtf_page_header(titles, font),
    .rtf_page_footer(font),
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
