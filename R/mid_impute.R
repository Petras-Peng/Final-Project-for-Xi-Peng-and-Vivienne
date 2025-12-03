#' Multiple Imputation with Outcome Tracking
#'
#' This function performs multiple imputation using the \pkg{mice} package,
#' while also storing which outcome values were originally missing.
#' This information is required for the MID (multiple-imputation-then-deletion)
#' workflow.
#'
#' @param data A data frame.
#' @param outcome A string naming the outcome variable.
#' @param m Number of imputations to generate.
#' @param seed Random seed passed to \code{mice}.
#'
#' @return A list containing:
#'   \describe{
#'     \item{imp}{A \code{mids} object returned by \code{mice()}}
#'     \item{missing_index}{The row indices where the outcome was originally missing}
#'     \item{outcome}{Outcome variable name}
#'   }
#'
#' @examples
#' \dontrun{
#' mid_obj <- mid_impute(data, outcome = "y", m = 5)
#' }
#'
#' @export
library(dplyr)
library(tibble)
usethis::use_mit_license()
mid_impute <- function(data, outcome, m = 5, seed = 123) {

  stopifnot(outcome %in% names(data))

  imp <- mice::mice(data, m = m, seed = seed, print = FALSE)

  list(
    imp = imp,
    missing_index = which(is.na(data[[outcome]])),
    outcome = outcome
  )
}

