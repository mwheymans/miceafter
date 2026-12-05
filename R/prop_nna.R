#' Calculate the posterior mean and variance of a proportion (Jeffreys prior)
#'
#' \code{prop_nna} calculates a point estimate and variance for a
#'  single proportion using a Bayesian approach with a noninformative
#'  (Jeffreys) prior. Unlike the standard sample proportion \eqn{x/n}, this
#'  estimate and its variance remain well-behaved even when the observed
#'  proportion is at or near 0 or 1 (e.g., rare events), and are designed
#'  for pooling across multiply imputed datasets with \code{pool_prop_nna}.
#'
#' @param x name of the binary (0/1) variable to calculate the proportion for.
#' @param data An object of class \code{milist}, created by
#'  \code{df2milist}, \code{list2milist} or \code{mids2milist}.
#'
#' @return A numeric vector of length 3:
#'  \item{e}{the posterior mean of the proportion}
#'  \item{u}{the posterior variance of the proportion}
#'  \item{dfcom}{the complete-data degrees of freedom (\eqn{n-1})}
#'  These values are passed to \code{pool_prop_nna} for pooling
#'  across imputations.
#'
#' @references Raghunathan, T. (2016). Missing Data Analysis in Practice.
#'  Boca Raton, FL: Chapman and Hall/CRC. (paragr 4.6.2)
#'
#' @author Martijn Heymans, 2021
#'
#' @seealso \code{\link{with.milist}}, \code{\link{pool_prop_nna}}
#'
#' @examples
#'  imp_dat <- df2milist(lbpmilr, impvar='Impnr')
#'  ra <- with(imp_dat, expr=prop_nna(Radiation))
#'
#' @export
prop_nna <- function(x,
                     data){

  call <- match.call()

 eval_prop <- eval(call[[1]], parent.frame())
  if(!all(x==1 | x==0))
    stop("x variable should be a 0 - 1 variable")

  p <-
    sum(x)
  n <-
    length(x)

  # Proportion
  e <-
    (p + 1/2) / (n + 1)
  u <-
    (e*(1-e))/(n + 2)

  obj <- c(e, u)
  return(obj)
}
