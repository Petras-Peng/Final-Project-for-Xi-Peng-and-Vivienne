#' Plot comparison of CC, MI, and MID estimates
#'
#' This function creates a coefficient plot comparing complete-case (CC),
#' standard multiple imputation (MI), and multiple-imputation-then-deletion
#' (MID) estimates for the same model terms. It assumes:
#' \itemize{
#'   \item \code{cc_fit} is a model fitted to complete cases (e.g., \code{lm} or \code{glm}).
#'   \item \code{mi_summary} is the summary table from \code{summary(mice::pool(fits))}.
#'   \item \code{mid_summary} is the summary table returned by \code{mid_pool()}.
#' }
#'
#' @param cc_fit A fitted model object for the complete-case analysis.
#' @param mi_summary A data frame from \code{summary(mice::pool(...))} for standard MI.
#' @param mid_summary A data frame returned by \code{mid_pool()} for MID.
#' @param terms Optional character vector of coefficient names to display.
#'   If \code{NULL}, all common terms are plotted.
#'
#' @return A \code{ggplot2} object showing point estimates and 95\% CIs.
#'
#' @examples
#' \dontrun{
#' # Complete-case fit
#' cc_fit <- lm(y ~ x1 + x2, data = na.omit(data))
#'
#' # Standard MI
#' imp      <- mice::mice(data, m = 5, printFlag = FALSE)
#' fits_mi  <- with(imp, lm(y ~ x1 + x2))
#' mi_sum   <- summary(mice::pool(fits_mi))
#'
#' # MID
#' mid_obj   <- mid_impute(data, "y", m = 5)
#' mid_data  <- mid_delete(mid_obj)
#' fits_mid  <- mid_fit(mid_data, y ~ x1 + x2)
#' mid_sum   <- mid_pool(mid_obj, fits_mid)
#'
#' # Plot comparison
#' mid_plot(cc_fit, mi_sum, mid_sum)
#' }
#'
#' @export
mid_plot <- function(cc_fit, mi_summary, mid_summary, terms = NULL) {

  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required for mid_plot().")
  }
  if (!requireNamespace("tibble", quietly = TRUE)) {
    stop("Package 'tibble' is required for mid_plot().")
  }
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("Package 'dplyr' is required for mid_plot().")
  }

  # 1) Extract CC estimates and SEs
  cc_coef <- summary(cc_fit)$coef
  df_cc <- tibble::tibble(
    term     = rownames(cc_coef),
    estimate = cc_coef[, "Estimate"],
    se       = cc_coef[, "Std. Error"],
    method   = "CC"
  )

  # 2) Extract MI summary (assumes columns: estimate, std.error)
  df_mi <- tibble::tibble(
    term     = rownames(mi_summary),
    estimate = mi_summary$estimate,
    se       = mi_summary$std.error,
    method   = "MI"
  )

  # 3) Extract MID summary (from mid_pool)
  df_mid <- tibble::tibble(
    term     = rownames(mid_summary),
    estimate = mid_summary$estimate,
    se       = mid_summary$std.error,
    method   = "MID"
  )

  # Combine
  df_all <- dplyr::bind_rows(df_cc, df_mi, df_mid)

  # Keep only requested terms (if provided)
  if (!is.null(terms)) {
    df_all <- df_all[df_all$term %in% terms, , drop = FALSE]
  }

  # Compute 95% CI
  df_all <- df_all |>
    dplyr::mutate(
      lower = estimate - 1.96 * se,
      upper = estimate + 1.96 * se
    )

  # Plot
  ggplot2::ggplot(df_all, ggplot2::aes(x = term, y = estimate,
                                       color = method)) +
    ggplot2::geom_point(position = ggplot2::position_dodge(width = 0.4)) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = lower, ymax = upper),
                           width = 0.1,
                           position = ggplot2::position_dodge(width = 0.4)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed") +
    ggplot2::labs(
      title = "Comparison of CC, MI, and MID estimates",
      x = "Term",
      y = "Estimate"
    ) +
    ggplot2::theme_minimal()
}

