#' @importFrom methods show
#' @rdname tinyard-class
#' @export
methods::setMethod("show", "tinyard", function(object) {
  print(as_tinytable(object))
  invisible(NULL)
})
