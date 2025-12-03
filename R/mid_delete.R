#' Delete imputed outcome values (MID step)
#'
#' Given the object returned by [mid_impute()], this function implements
#' the "deletion" part of multiple-imputation-then-deletion (MID) by
#' removing all rows where the outcome was originally missing.
#'
#' @param mid_object An object returned by [mid_impute()].
#'
#' @return A list of length \code{m}, where each element is a completed
#'   dataset with the rows of imputed outcomes removed.
#'
#' @examples
#' \dontrun{
#' mid_obj <- mid_impute(data, outcome = "y", m = 5)
#' completed_mid <- mid_delete(mid_obj)
#' }
#'
#' @export
mid_delete <- function(mid_object) {
  imp <- mid_object$imp
  delete_index <- mid_object$missing_index

  completed <- lapply(seq_len(imp$m), function(i) {
    d <- mice::complete(imp, i)
    d[-delete_index, , drop = FALSE]
  })

  completed
}
