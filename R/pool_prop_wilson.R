#' Calculates the pooled single proportion confidence intervals according
#'  to Wilson across multiply imputed datasets.
#'
#' \code{pool_prop_wilson} Calculates the pooled single proportion and
#'  confidence intervals according to Wald across multiply imputed datasets.
#'
#' @param object An object of class 'mistats' ('Multiply Imputed
#'  Statistical Analysis').
#' @param conf.level Confidence level of the confidence intervals.
#' @param df_small A logical value indicating if the small-sample correction
#'   for Rubin's Rules should be applied. Default is \code{TRUE}.
#'
#' @return The proportion and the 95% Confidence interval according to Wilson.
#'
#' @references Anne Lott & Jerome P. Reiter (2020) Wilson Confidence Intervals
#'  for Binomial Proportions With Multiple Imputation for Missing Data,
#'  The American Statistician, 74:2, 109-115, DOI: 10.1080/00031305.2018.1473796.
#'
#' @author Martijn Heymans, 2026
#'
#' @seealso \code{\link{with.milist}}, \code{\link{prop_wald}}
#'
#' @examples
#'
#' library(magrittr)
#' lbpmilr %>%
#'   df2milist(impvar="Impnr") %>%
#'     with(expr=prop_wald(Radiation ~ 1)) %>%
#'       pool_prop_wilson()
#'
#' # Same as
#' imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#' ra <- with(imp_dat, expr=prop_wald(Radiation ~ 1))
#' res <- pool_prop_wilson(ra)
#'
#' @export
pool_prop_wilson <- function(object,
                             conf.level = 0.95,
                             df_small   = TRUE) {

  if (!inherits(object, "mistats"))
    stop("'object' must be of class 'mistats'")
  if (!is.list(object$statistics))
    stop("'object$statistics' must be a list")

  # extract imputation results
  est   <-
    vapply(object$statistics, `[[`, numeric(1), "estimate")
  se    <-
    vapply(object$statistics, `[[`, numeric(1), "se")
  n_vec <-
    vapply(object$statistics, `[[`, numeric(1), "df")

  dfcom <- n_vec[[1L]]

  # Rubin's Rules
  pooled_res <- pool_scalar_RR(
    est      = est,
    se       = se,
    dfcom    = dfcom,
    df_small = df_small
  )

  # Wilson CI
  mean_est <- pooled_res$pool_est
  t        <- stats::qt(1 - (1 - conf.level) / 2, df = pooled_res$df)
  n        <- dfcom + 1L
  r        <- pooled_res$riv

  lower <- ((((2 * mean_est) + ((t^2) / n) + (((t^2) * r) / n)) /
               (2 * (1 + ((t^2) / n) + (((t^2) * r) / n)))) -
              sqrt(((((2 * mean_est) + ((t^2) / n) + (((t^2) * r) / n))^2) /
                      (4 * (1 + ((t^2) / n) + (((t^2) * r) / n))^2)) -
                     ((mean_est^2) / (1 + ((t^2) / n) + (((t^2) * r) / n)))))

  upper <- ((((2 * mean_est) + ((t^2) / n) + (((t^2) * r) / n)) /
               (2 * (1 + ((t^2) / n) + (((t^2) * r) / n)))) +
              sqrt(((((2 * mean_est) + ((t^2) / n) + (((t^2) * r) / n))^2) /
                      (4 * (1 + ((t^2) / n) + (((t^2) * r) / n))^2)) -
                     ((mean_est^2) / (1 + ((t^2) / n) + (((t^2) * r) / n)))))

  lower <- max(lower, 0)
  upper <- min(upper, 1)

  # output matrix
  ci_names <- c(
    paste0(conf.level * 100, "% CI low"),
    paste0(conf.level * 100, "% CI high")
  )

  output <- matrix(
    c(mean_est, lower, upper),
    nrow = 1L, ncol = 3L
  )
  colnames(output) <- c("Prop", ci_names)

  class(output) <- "mipool"
  return(output)
}
