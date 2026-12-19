#' Risk factors associated with low infant birth weight
#'
#' Birth weight and maternal characteristics for 189 observations collected
#' at Baystate Medical Center in 1986. There are no missing values.
#'
#' @format A data frame with 189 rows and 10 columns:
#' \describe{
#'   \item{low}{Indicator of birth weight below 2.5 kg.}
#'   \item{age}{Mother's age in years.}
#'   \item{lwt}{Mother's weight in pounds at the last menstrual period.}
#'   \item{race}{Mother's race: 1 = white, 2 = black, 3 = other.}
#'   \item{smoke}{Indicator of smoking during pregnancy.}
#'   \item{ptl}{Number of previous premature labours.}
#'   \item{ht}{Indicator of a history of hypertension.}
#'   \item{ui}{Indicator of uterine irritability.}
#'   \item{ftv}{Number of physician visits during the first trimester.}
#'   \item{bwt}{Birth weight in grams.}
#' }
#' @source `birthwt` in MASS, \url{https://stat.ethz.ch/R-manual/R-devel/library/MASS/html/birthwt.html}.
#'   Hosmer, D. W. and Lemeshow, S. (1989), Applied Logistic Regression.
#'   MASS is distributed under GPL-2 or GPL-3.
"birthwt"
