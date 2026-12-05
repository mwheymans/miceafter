#' Calculates the pooled difference between proportions and standard error
#'  according to Agresti-Caffo across multiply imputed datasets.
#'
#' \code{pool_propdiff_ac} Calculates the pooled difference between proportions
#'  and standard error according to Agresti-Caffo across multiply imputed datasets.
#'
#' @param object An object of class 'mistats' ('Multiply Imputed
#'  Statistical Analysis').
#' @param conf.level Confidence level of the confidence intervals.
#' @param dfcom Complete data degrees of freedom. Default
#'  number is taken from function \code{propdiff_ac}
#' @param df_small A logical value indicating if the small-sample correction
#'   for Rubin's Rules should be applied. Default is \code{TRUE}.
#'
#' @details For the pooled difference between proportions the difference
#'  between proportions according to Wald are used. The Agresti-Caffo
#'  difference is used to derive the Agresti-Caffo confidence intervals.
#'
#' @return The pooled proportion, pooled standard error, t-value and
#'  confidence intervals.
#'
#' @references Agresti, A. and Caffo, B. Simple and Effective Confidence
#'  Intervals for Proportions and Differences of Proportions Result from
#'  Adding Two Successes and Two Failures. The American Statistician.
#'  2000;54:280-288.
#' @references Fagerland MW, Lydersen S, Laake P. Recommended confidence
#'  intervals for two independent binomial proportions. Stat Methods Med Res.
#'  2015 Apr;24(2):224-54.
#'
#' @author Martijn Heymans, 2026
#'
#' @seealso \code{\link{with.milist}}, \code{\link{propdiff_ac}}
#'
#' @examples
#'
#' imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#' ra <- with(imp_dat, expr=propdiff_ac(Chronic ~ Radiation))
#' res <- pool_propdiff_ac(ra)
#' res
#'
#' @export
pool_propdiff_ac <- function(object,
                             conf.level = 0.95,
                             dfcom      = NULL,
                             df_small   = TRUE) {

  if (!inherits(object, "mistats"))
    stop("'object' must be of class 'mistats'")
  if (!is.list(object$statistics))
    stop("'object$statistics' must be a list")

  # each imputation
  est <-
    vapply(object$statistics, `[[`, numeric(1), "estimate")
  se  <-
    vapply(object$statistics, `[[`, numeric(1), "se")
  df_vec  <-
    vapply(object$statistics, `[[`, numeric(1), "df")

  if (is.null(dfcom)) {
    dfcom <- df_vec[[1L]]
  }

  # Rubin's Rules
  pooled_res <- pool_scalar_RR(
    est      = est,
    se       = se,
    dfcom    = dfcom,
    df_small = df_small
  )

  alpha <-
    1 - (1 - conf.level) / 2
  crit.value <-
    stats::qt(alpha, df = pooled_res$df)
  low <-
    pooled_res$pool_est - crit.value * pooled_res$pool_se
  high <-
    pooled_res$pool_est + crit.value * pooled_res$pool_se

  ci_names <- c(
    paste0(conf.level * 100, "% CI low"),
    paste0(conf.level * 100, "% CI high")
  )

  output <- matrix(
    c(pooled_res$pool_est, pooled_res$pool_se,
      crit.value, low, high),
    nrow = 1L, ncol = 5L
  )
  colnames(output) <-
    c("Prop diff AC", "SE", "t", ci_names)

  class(output) <- "mipool"
  return(output)
}
