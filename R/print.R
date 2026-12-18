#' @importFrom methods show
#' @rdname tinyard-class
#' @export
methods::setMethod("show", "tinyard", function(object) {
  print(as_tinytable(object))
  invisible(NULL)
})

# show() prints to the console; in knitr documents delegate to tinytable's
# knit_print() so HTML, LaTeX and Typst output are embedded, not echoed.
#' @exportS3Method knitr::knit_print
knit_print.tinyard <- function(x, ...) {
  knitr::knit_print(as_tinytable(x), ...)
}
