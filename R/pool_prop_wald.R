#' Calculates the pooled proportion and standard error according
#'  to Wald across multiply imputed datasets.
#'
#' \code{pool_prop_wald} Calculates the pooled proportion and
#'  standard error according to Wald across multiply imputed datasets
#'  and using Rubin's Rules.
#'
#' @param object An object of class 'mistats' (repeated statistical
#'  analysis across multiply imputed datasets).
#' @param conf.level Confidence level of the confidence intervals.
#' @param dfcom Complete data degrees of freedom. Default
#'  number is taken from function \code{prop_wald}
#' @param df_small A logical value indicating if the small-sample correction
#'   for Rubin's Rules should be applied. Default is \code{TRUE}.
#'
#' @details Before pooling, the proportions will be logit transformed
#'  and the pooled estimates back transformed to the original scale.
#'
#' @return The proportion, the Confidence intervals, the standard error
#'  and the statistic.
#'
#' @author Martijn Heymans, 2021
#'
#' @seealso \code{\link{with.milist}}, \code{\link{prop_wald}}
#'
#' @examples
#'
#' imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#' ra <- with(imp_dat, expr=prop_wald(Radiation ~ 1))
#' res <- pool_prop_wald(ra)
#' res
#'
#' @export
pool_prop_wald <- function(object,
                           conf.level = 0.95,
                           dfcom      = NULL,
                           df_small   = TRUE) {

  if (!inherits(object, "mistats"))
    stop("'object' must be of class 'mistats'")
  if (!is.list(object$statistics))
    stop("'object$statistics' must be a list")

  est <-
    vapply(object$statistics, `[[`, numeric(1), "estimate")
  se  <-
    vapply(object$statistics, `[[`, numeric(1), "se")
  df_vec  <-
    vapply(object$statistics, `[[`, numeric(1), "df")

  if (is.null(dfcom)) {
    dfcom <- df_vec[[1L]]
  }

  # Logit transformation
  logit_res <- logit_trans(est = est,
                           se = se)
  est_logit <- logit_res[, 1L]
  se_logit  <- logit_res[, 2L]

  pooled_res <- pool_scalar_RR(
    est      = est_logit,
    se       = se_logit,
    df_small = df_small,
    dfcom    = dfcom
  )

  alpha      <- 1 - (1 - conf.level) / 2
  crit.value <- stats::qt(alpha, df = pooled_res$df)

  # Back-transformation
  prop        <- invlogit(pooled_res$pool_est)
  ci_low      <- invlogit(pooled_res$pool_est - crit.value * pooled_res$pool_se)
  ci_high     <- invlogit(pooled_res$pool_est + crit.value * pooled_res$pool_se)

  # define CI
  ci_low  <- max(ci_low,  0)
  ci_high <- min(ci_high, 1)

  ci_names <- c(
    paste0(conf.level * 100, "% CI low"),
    paste0(conf.level * 100, "% CI high")
  )

  output <- matrix(
    c(prop, ci_low, ci_high),
    nrow = 1L, ncol = 3L
  )
  colnames(output) <- c("Proportion", ci_names)

  class(output) <- "mipool"
  return(output)
}
