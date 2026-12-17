#' Synthetic ADaM example datasets
#'
#' Small synthetic CDISC ADaM-style datasets for examples: a subject-level
#' analysis dataset (\code{adsl}), treatment-emergent adverse events
#' (\code{adae}), liver laboratory results (\code{adlb}), vital signs
#' (\code{advs}), cognitive scores (\code{adqs}), and treatment exposure
#' (\code{adex}). These simplified examples follow ADaM variable names and
#' carry SAS-style \code{label} attributes. They describe no real subjects;
#' \file{data-raw/adam.R} in the source repository regenerates them.
#'
#' @format
#' \describe{
#'   \item{\code{adsl}}{90 subjects, one row each, randomized to
#'     \code{"Placebo"}, \code{"Xanomeline Low Dose"}, and
#'     \code{"Xanomeline High Dose"}. Variables include \code{USUBJID},
#'     \code{SITEID} (three sites), \code{TRT01P}, \code{TRT01A},
#'     \code{TRTSDT} (a date), \code{AGE},
#'     \code{AGEGR1}, \code{SEX}, \code{RACE}, \code{WEIGHTBL},
#'     \code{HEIGHTBL}, \code{BMIBL}, \code{SAFFL}, and \code{ITTFL}. Two
#'     subjects are outside the safety population (\code{SAFFL = "N"}).}
#'   \item{\code{adae}}{One row per treatment-emergent adverse event of a
#'     safety subject, with \code{USUBJID}, \code{TRT01A}, \code{AESEQ},
#'     \code{AEBODSYS}, \code{AEDECOD}, \code{AESEV}, \code{AETOXGR},
#'     \code{AESER}, \code{TRTEMFL}, and \code{SAFFL}.}
#'   \item{\code{adlb}}{ALT and AST results for every safety subject at
#'     baseline and weeks 2, 4, and 8, with \code{PARAMCD}, \code{PARAM},
#'     \code{AVISIT}, \code{AVISITN}, \code{AVAL}, \code{BASE}, \code{CHG},
#'     \code{ANRLO}, \code{ANRHI}, \code{ANRIND}, \code{BNRIND},
#'     \code{ABLFL}, and \code{SAFFL}. Missing week 8 indicators are blank
#'     strings, as in SAS transport files.}
#'   \item{\code{advs}}{Systolic and diastolic blood pressure (mmHg) at
#'     baseline and week 8 for every safety subject, keyed by
#'     \code{USUBJID}, \code{PARAMCD}, and \code{AVISITN}. Includes
#'     \code{TRT01A}, \code{SAFFL}, \code{PARAM}, \code{AVISIT}, \code{AVAL},
#'     \code{BASE}, \code{CHG}, and \code{ABLFL}.}
#'   \item{\code{adqs}}{ADAS-Cog 11 total scores at baseline and week 8 for
#'     every ITT subject, with \code{TRT01P}, \code{ITTFL}, and the same
#'     parameter, visit, and analysis-value columns as \code{advs}. Missing
#'     week 8 outcomes are kept as records with missing \code{AVAL} and
#'     \code{CHG}.}
#'   \item{\code{adex}}{One treatment-duration record per safety subject,
#'     with \code{TRT01A}, \code{SAFFL}, \code{PARAMCD = "TRTDUR"},
#'     \code{PARAM}, \code{ASTDT}, \code{AENDT}, and \code{AVAL} in days
#'     (inclusive of both dates).}
#' }
#' @examples
#' saf <- adsl[adsl$SAFFL == "Y", ]
#' tbl_ae(adae,
#'   by = "TRT01A", subject = "USUBJID", soc = "AEBODSYS",
#'   pt = "AEDECOD", population = saf
#' )
#' @name adam
#' @keywords datasets
"adsl"

#' @rdname adam
#' @format NULL
"adae"

#' @rdname adam
#' @format NULL
"adlb"

#' @rdname adam
#' @format NULL
"advs"

#' @rdname adam
#' @format NULL
"adqs"

#' @rdname adam
#' @format NULL
"adex"
