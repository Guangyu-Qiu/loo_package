#' Patient-level seizure counts from an epilepsy trial
#'
#' The trial recorded seizures for eight weeks before treatment and during
#' four two-week follow-up periods after assignment to progabide or placebo.
#' The four follow-up counts were added for each patient, so one row can be
#' held out per patient in leave-one-out validation.
#'
#' @format A data frame with 59 rows and 5 columns:
#' \describe{
#'   \item{subject}{Patient identifier.}
#'   \item{trt}{Treatment group: placebo or progabide.}
#'   \item{base}{Number of seizures during the eight-week baseline period.}
#'   \item{age}{Age in years.}
#'   \item{y}{Total number of seizures during the eight-week follow-up.}
#' }
#' @source Aggregated from `epil` in MASS 7.3-65,
#'   \url{https://stat.ethz.ch/R-manual/R-devel/library/MASS/html/epil.html}.
#'   Thall, P. F. and Vail, S. C. (1990). Some covariance models for
#'   longitudinal count data with over-dispersion. Biometrics 46, 657--671.
#'   MASS is distributed under GPL-2 or GPL-3.
"epil"
