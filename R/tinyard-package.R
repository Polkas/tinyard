#' tinyard: Clinical Trial Tables with Auditable Analysis Results
#'
#' Build clinical trial summary tables from ADaM-style data while keeping
#' every statistic, hypothesis test, and treatment difference as unrounded,
#' flat numeric Analysis Results Data (ARD) for independent quality control.
#' ARD values marked \code{fmt_fn = "percent"} are stored on the 0 to 100
#' scale: use \code{25} for 25\%, not \code{0.25}. P-values are not
#' percentages and remain on the 0 to 1 scale.
#'
#' A summary table is built in two steps. An \code{ard_*()} function computes the ARD as a
#' plain data frame, and the matching \code{tbl_*()} function formats it for
#' display without recomputing anything:
#' \itemize{
#'   \item Compute: \code{\link{ard_summary}()}, \code{\link{ard_ae}()},
#'     \code{\link{ard_lab_shift}()}, \code{\link{ard_ancova}()},
#'     \code{\link{ard_model}()}, \code{\link{ard_person_time}()}, and the
#'     building blocks \code{\link{ard_continuous}()} and
#'     \code{\link{ard_categorical}()}.
#'   \item Display: \code{\link{tbl_summary}()}, \code{\link{tbl_ae}()},
#'     \code{\link{tbl_lab_shift}()}, \code{\link{tbl_ancova}()},
#'     \code{\link{tbl_model}()}, \code{\link{tbl_person_time}()}, and
#'     \code{\link{tbl_from_ard}()} for results computed elsewhere.
#'   \item Modify and combine: \code{\link{add_title}()},
#'     \code{\link{add_footnote}()}, \code{\link{modify_header}()},
#'     \code{\link{modify_spanning_header}()}, and \code{\link{tbl_stack}()}.
#'   \item Render: \code{\link{as_tinytable}()} for HTML, LaTeX, Typst, and
#'     Word through 'tinytable', and \code{\link{as_rtf}()} for native Rich
#'     Text Format.
#'   \item Quality control: \code{\link{compare_ard}()} reconciles an ARD
#'     against an independent calculation.
#' }
#'
#' Use \code{\link{tbl_listing}()} to display raw records without computing
#' an ARD. Its \code{na_str} argument controls missing values in listings
#' independently of the \code{tinyard.missing} option.
#'
#' The synthetic example datasets are documented in \code{\link{adam}}, and
#' the table object in \code{\link{tinyard-class}}. Start with
#' \code{vignette("clinical-tables", package = "tinyard")}; list all guides
#' with \code{vignette(package = "tinyard")}.
#'
#' @section Options:
#' \describe{
#'   \item{\code{tinyard.missing}}{Text displayed for a result that is
#'     missing (not estimable) in the ARD, for example the mean of a group
#'     with no observed values. Default \code{"NE"}. The option is read when
#'     a table is built; the ARD always keeps numeric \code{NA}. For example,
#'     \code{options(tinyard.missing = "n/a")}.}
#'   \item{\code{tinyard.round_type}}{Rounding used for table cells and
#'     listings with \code{digits}. Unset (default) keeps the legacy summary
#'     calculation and base R listing formatting; \code{"round5"} uses
#'     SAS-style round half away from zero (see \code{\link{round5}()});
#'     \code{"even"} uses base \code{round()}. The ARD is never rounded.}
#' }
#'
#' @keywords internal
"_PACKAGE"
