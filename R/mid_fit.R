#' Fit a model to each MID-completed dataset
#'
#' This function applies a regression model (default: \code{lm}) to each
#' of the datasets produced by \code{mid_delete()}. Each dataset represents
#' one completed imputation with the outcome-imputed rows removed (the MID step).
#'
#' The function returns a list of fitted model objects, which can be pooled
#' using \code{mid_pool()}.
#'
#' @param data_list A list of datasets created by \code{mid_delete()}.
#' @param formula A model formula such as \code{y ~ x1 + x2}.
#' @param fit_fun A model-fitting function (default: \code{stats::lm}).
#' @param ... Additional arguments passed to \code{fit_fun}.
#'
#' @return A list of fitted model objects, one for each imputed dataset.
#'
#' @examples
#' \dontrun{
#' mid_obj  <- mid_impute(data, "y", m = 5)
#' cleaned  <- mid_delete(mid_obj)
#'
#' # Fit linear model across datasets
#' fits_mid <- mid_fit(cleaned, y ~ x1 + x2)
#'
#' # Fit logistic regression instead
#' fits_mid_glm <- mid_fit(cleaned, y ~ x1 + x2,
#'                         fit_fun = glm, family = binomial())
#' }
#'
#' @export
mid_fit <- function(data_list, formula,
                    fit_fun = stats::lm, ...) {

  fits <- lapply(data_list, function(d) {
    fit_fun(formula, data = d, ...)
  })

  fits
}
