#' tinyard: Clinical Trial Tables with Auditable Analysis Results
#'
#' Build clinical trial summary tables from ADaM-style data while keeping
#' every statistic, hypothesis test, and treatment difference as unrounded,
#' flat numeric Analysis Results Data (ARD) for independent quality control.
#'
#' Every table is two steps. An \code{ard_*()} function computes the ARD as a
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
#' The synthetic example datasets are documented in \code{\link{adam}}, and
#' the table object in \code{\link{tinyard-class}}. Start with
#' \code{vignette("clinical-tables", package = "tinyard")}; list all guides
#' with \code{vignette(package = "tinyard")}.
#'
#' @keywords internal
"_PACKAGE"
