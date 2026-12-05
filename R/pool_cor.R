#' Calculates the pooled correlation coefficient and Confidence intervals
#'
#' \code{pool_cor} Calculates the pooled correlation coefficient and
#'  Confidence intervals.
#'
#' @param object An object of class 'mistats' ('Multiply Imputed
#'  Statistical Analysis'.).
#' @param conf.level conf.level Confidence level of the confidence intervals.
#' @param dfcom Number of completed-data analysis degrees of freedom.
#'  Default number is taken from function \code{cor_est}
#' @param statistic if TRUE (default) the test statistic and p-value are
#'  provided, if FALSE these are not shown. See details.
#' @param df_small if TRUE (default) the (Barnard & Rubin) small sample
#'  correction for the degrees of freedom is applied, if FALSE the old
#'  number of degrees of freedom is calculated.
#'
#' @details Rubin's Rules are used for pooling. The correlation coefficient is
#'  first transformed using Fisher z transformation (function \code{cor2fz}) before
#'  pooling and finally back transformed (function \code{fz2cor}). The test
#'  statistic and p-values are obtained using the Fisher z transformation.
#'
#'@return An object of class \code{mipool} from which the following objects
#' can be extracted:
#'  \itemize{
#'  \item  \code{cor} correlation coefficient
#'  \item  \code{SE} standard error
#'  \item  \code{t} t-value (for confidence interval)
#'  \item  \code{low_r} lower limit of confidence interval
#'  \item  \code{high_r} upper limit of confidence interval
#'  \item  \code{statistic} test statistic
#'  \item  \code{pval} p-value
#' }
#' @author Martijn Heymans, 2022
#'
#' @seealso \code{\link{with.milist}}, \code{\link{cor_est}}
#'
#' @examples
#'
#'  imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#'  res_stats <- with(data=imp_dat,
#'   expr = cor_est(y=BMI, x=Age))
#'  res <- pool_cor(res_stats)
#'  res
#'
#' @export
pool_cor <- function(object,
                     conf.level = 0.95,
                     dfcom=NULL,
                     statistic=FALSE,
                     df_small=TRUE)
{

  #if(data$call$expr$method=="kendall")
  #  statistic=FALSE
  if(inherits(object, 'mistats')){
    ra <- data.frame(do.call("rbind", object$statistics))
    colnames(ra) <- c("est", "se", "dfcom")
  } else {
    if (!is.data.frame(object) && !is.matrix(object))
      stop("Data should be a data frame or matrix")
    ra <- as.data.frame(object)
    if (ncol(ra) < 2)
      stop("Data should contain the estimates (column 1) and standard errors (column 2)")
    colnames(ra)[1:2] <- c("est", "se")
    if(is_empty(dfcom))
      stop("Include number of complete data degrees of freedom
           (number of observations minus number of (model) parameters")
  }

  if(is_empty(dfcom)){
    dfcom <- ra$dfcom[1]-1
  } else {
    dfcom <- dfcom
  }

  # Fisher z transformation
  est_tr <- cor2fz(ra[,1])

  # Pooling Fisher z values
  pool_est <- pool_scalar_RR(est=est_tr,
                             se=ra$se,
                             statistic = statistic,
                             dfcom=dfcom,
                             df_small=df_small)

  alpha  <-
    1 - (1 - conf.level) / 2
  t_crit <-
    stats::qt(alpha, df = pool_est$df)

  low_z <-
    pool_est$pool_est - (t_crit * pool_est$pool_se)
  high_z <-
    pool_est$pool_est + (t_crit * pool_est$pool_se)

  # Back transform
  rval <-
    fz2cor(pool_est$pool_est)
  low_r <-
    fz2cor(low_z)
  high_r <-
    fz2cor(high_z)

  output <- matrix(c(rval, pool_est$pool_se,
                     t_crit, low_r, high_r), 1, 5)
  colnames(output) <- c("Cor", "SE", "t",
                        paste(conf.level * 100, "CI low"),
                        paste(conf.level * 100, "CI high"))

  if (statistic) {
    output <- cbind(output,
                    statistic = pool_est$statistic,
                    pval      = pool_est$pval)
  }

  class(output) <- 'mipool'
  return(output)
}
