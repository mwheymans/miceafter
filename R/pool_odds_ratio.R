#' Calculates the pooled odds ratio (OR) and related confidence interval.
#'
#' \code{pool_odds_ratio} Calculates the pooled odds ratio and
#'  confidence interval.
#'
#' @param object An object of class 'mistats' ('Multiply Imputed
#'  Statistical Analysis')
#' @param conf.level Confidence level of the confidence intervals.
#' @param dfcom Complete data degrees of freedom. Default
#'  number is taken from function \code{odds_ratio}
#' @param df_small A logical value indicating if the small-sample correction
#'   for Rubin's Rules should be applied. Default is \code{TRUE}.
#'
#' @return The pooled OR and confidence intervals.
#'
#' @author Martijn Heymans, 2021
#'
#' @seealso \code{\link{with.milist}}, \code{\link{odds_ratio}}
#'
#' @examples
#'
#' library(magrittr)
#' lbpmilr %>%
#'    df2milist(impvar="Impnr") %>%
#'      with(expr=odds_ratio(Chronic ~ Radiation)) %>%
#'        pool_odds_ratio()
#'
#' # Same as
#' imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#' ra <- with(imp_dat, expr=odds_ratio(Chronic ~ Radiation))
#' res <- pool_odds_ratio(ra)
#'
#' @export
pool_odds_ratio <- function(object,
                            conf.level = 0.95,
                            dfcom=NULL,
                            df_small=TRUE)
{

  if(all(class(object)!="mistats"))
    stop("object must be of class 'mistats'")
  if(!is.list(object$statistics))
    stop("object must be a list")
  if (conf.level <= 0 || conf.level >= 1)
    stop("conf.level must be between 0 and 1.")

  ra_or <-
    data.frame(do.call("rbind", lapply(object$statistics,
                                       function(x) x)))
  ra_or[,1] <- log(ra_or[, 1])
  colnames(ra_or) <- c("est",
                       "se",
                       "dfcom")

  if(is_empty(dfcom)){
    dfcom <- ra_or[1, 3]
  } else {
    dfcom <- dfcom
  }

  pool_est <-
    pool_scalar_RR(est=ra_or$est,
                   se=ra_or$se,
                   dfcom = dfcom,
                   df_small = df_small,
                   statistic=FALSE)

  alpha  <-
    1 - (1 - conf.level) / 2
  t_crit <-
    stats::qt(alpha, df = pool_est$df)

  low <-
    exp(pool_est$pool_est - t_crit * pool_est$pool_se)
  high <-
    exp(pool_est$pool_est + t_crit * pool_est$pool_se)
  output <-
    matrix(c(exp(pool_est$pool_est), low, high), 1, 3)
  colnames(output) <-
    c("pooled OR", c(paste(conf.level*100, "CI low"),
                     paste(conf.level*100, "CI high")))

  class(output) <- 'mipool'
  return(output)
}
