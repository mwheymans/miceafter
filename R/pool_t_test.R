#' Calculates the pooled t-test and Confidence intervals
#'
#' \code{pool_t_test} Calculates the pooled t-test, confidence intervals
#'  and p-value.
#'
#' @param object An object of class 'mistats' ('Multiply Imputed
#'  Statistical Analysis'.)
#' @param conf.level conf.level Confidence level of the confidence intervals.
#' @param dfcom Number of completed-data analysis degrees of freedom.
#'  Default number is taken from function \code{cindex}.
#' @param df_small A logical value indicating if the small-sample correction
#'   for Rubin's Rules should be applied. Default is \code{TRUE}.
#' @param statistic if TRUE (default) the test statistic and p-value are
#'  provided, if FALSE these are not shown.
#'
#'@return An object of class \code{mipool} from which the following objects
#' can be extracted:
#'  \itemize{
#'  \item  \code{Mean diff} Difference between means
#'  \item  \code{SE} standard error
#'  \item  \code{t} t-value (for confidence interval)
#'  \item  \code{low_r} lower limit of confidence interval
#'  \item  \code{high_r} upper limit of confidence interval
#'  \item  \code{statistic} test statistic
#'  \item  \code{pval} p-value
#' }
#' @author Martijn Heymans, 2022
#'
#' @seealso \code{\link{with.milist}}, \code{\link{t_test}}
#'
#' @examples
#'
#'  imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#'  res_stats <- with(data=imp_dat,
#'   expr = t_test(Pain ~ Gender, var_equal=TRUE, paired=FALSE))
#'  res <- pool_t_test(res_stats)
#'  res
#'
#' @export
pool_t_test <- function(object,
                        conf.level = 0.95,
                        dfcom      = NULL,
                        df_small   = TRUE,
                        statistic  = FALSE) {

  if (!inherits(object, "mistats"))
    stop("'object' must be of class 'mistats'")
  if (!is.list(object$statistics))
    stop("'object$statistics' must be a list")

  # Extract results from each imputation
  est  <-
    vapply(object$statistics, `[[`, numeric(1), "estimate")
  se <-
    vapply(object$statistics, `[[`, numeric(1), "se")
  df_vec   <-
    vapply(object$statistics, `[[`, numeric(1), "df")
  groups   <-
    object$statistics[[1L]]$groups

  # Degrees of freedom
  if (is.null(dfcom)) {
    dfcom <- df_vec[[1L]]
  }

  # Pool with Rubin's Rules
  pool_est <- pool_scalar_RR(
    est        = est,
    se         = se,
    df_small   = df_small,
    statistic  = statistic,
    dfcom      = dfcom
  )

  alpha  <-
    1 - (1 - conf.level) / 2
  crit.value <-
    stats::qt(alpha, df = pool_est$df)

  low_ci  <-
    pool_est$pool_est - crit.value * pool_est$pool_se
  high_ci <-
    pool_est$pool_est + crit.value * pool_est$pool_se

  ci_names <- c(
    paste0(conf.level * 100, "% CI low"),
    paste0(conf.level * 100, "% CI high")
  )

  if (statistic) {
    output <- matrix(
      c(pool_est$pool_est, pool_est$pool_se, crit.value,
        low_ci, high_ci, pool_est$statistic, pool_est$pval),
      nrow = 1L, ncol = 7L
    )
    colnames(output) <- c("Mean diff", "SE", "t", ci_names, "statistic", "pval")
  } else {
    output <- matrix(
      c(pool_est$pool_est, pool_est$pool_se, crit.value,
        low_ci, high_ci),
      nrow = 1L, ncol = 5L
    )
    colnames(output) <- c("Mean diff", "SE", "t", ci_names)
  }

  rownames(output) <- paste(groups[1L], "vs", groups[2L])
  class(output)    <- "mipool"
  return(output)
}
