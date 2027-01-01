# A method for flextable::as_flextable(), registered lazily in NAMESPACE so
# that 'flextable' stays optional: R binds it only once flextable is loaded.
#' @rdname render
#' @usage \method{as_flextable}{tinyard}(x, ...)
#' @order 3
#' @exportS3Method flextable::as_flextable
as_flextable.tinyard <- function(x, ...) {
  if (...length()) {
    stop("`as_flextable()` takes no further arguments; style the result ",
      "with flextable functions.",
      call. = FALSE
    )
  }
  display <- .tlg_display(x)
  body <- display$body
  columns <- names(body)
  if (is.null(display$stub) && !nrow(body)) {
    body <- .tlg_empty_body(body, display$stub)
  }
  if (is.null(display$stub) && ".row_id" %in% columns) {
    # flextable adds this column internally when rendering HTML.
    at <- match(".row_id", columns)
    names(body)[at] <- utils::tail(make.unique(c(columns[-at], ".tinyard_row_id")), 1L)
  }
  label <- match(display$stub, columns)
  labels <- which(display$row_type == "label")
  nested <- which(display$row_type %in% c("level", "missing"))
  align <- c(l = "left", c = "center", r = "right")[display$alignments]

  out <- flextable::flextable(body)
  out <- flextable::set_header_labels(
    out,
    values = stats::setNames(as.list(display$headers), names(body))
  )
  if (length(display$spanners)) {
    owner <- character(length(columns))
    for (spanner in names(display$spanners)) {
      owner[match(display$spanners[[spanner]], columns)] <- spanner
    }
    runs <- rle(owner)
    out <- flextable::add_header_row(out,
      values = runs$values,
      colwidths = runs$lengths
    )
    # Underline only the spanned columns, not the whole header row.
    out <- flextable::border_inner_h(
      out, flextable::fp_border_default(width = 0),
      part = "header"
    )
    out <- flextable::hline(out,
      i = 1L, j = which(nzchar(owner)),
      border = flextable::fp_border_default(),
      part = "header"
    )
  }
  for (j in seq_along(columns)) {
    out <- flextable::align(out, j = j, align = align[[j]], part = "all")
  }
  out <- flextable::bold(out, part = "header")
  if (length(labels)) {
    out <- flextable::bold(out, i = labels, j = label)
  }
  if (length(nested)) {
    out <- flextable::padding(out, i = nested, j = label, padding.left = 15)
  }
  if (length(display$titles)) {
    out <- flextable::set_caption(out, paste(display$titles, collapse = "\n"))
  }
  if (length(display$footnotes)) {
    out <- flextable::add_footer_lines(out, unname(display$footnotes))
  }
  flextable::autofit(out)
}
