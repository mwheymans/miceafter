#' Calculates the pooled Levene test.
#'
#' \code{pool_levenetest} Calculates the pooled F-statistic
#'  of the Levenene test.
#'
#' @param object An object of class 'mistats' ('Multiply Imputed
#'  Statistical Analysis').
#' @param method A character vector to choose the pooling method,
#'  'D1' (default) or 'D2'.
#'
#' @return The (combined) F-statistic, p-value and degrees of freedom.
#'
#' @references Eekhout I, van de Wiel MA, Heymans MW. Methods for significance testing of categorical
#'   covariates in logistic regression models after multiple imputation: power and applicability
#'   analysis. BMC Med Res Methodol. 2017;17(1):129.
#' @references Enders CK (2010). Applied missing data analysis. New York: The Guilford Press.
#' @references Van Buuren S. (2018). Flexible Imputation of Missing Data. 2nd Edition. Chapman & Hall/CRC
#'   Interdisciplinary Statistics. Boca Raton.
#'
#' @author Martijn Heymans, 2021
#'
#' @section Vignettes:
#'   https://mwheymans.github.io/miceafter/articles/levene_test.html
#'
#' @seealso \code{\link{with.milist}}, \code{\link{levene_test}}
#'
#' @examples
#' library(magrittr)
#' lbpmilr %>%
#'    df2milist(impvar="Impnr") %>%
#'       with(expr=levene_test(Pain ~ factor(Carrying))) %>%
#'         pool_levenetest(method="D1")
#'
#' # Same as
#' imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#' ra <- with(imp_dat, expr=levene_test(Pain ~ factor(Carrying)))
#' res <- pool_levenetest(ra, method="D1")
#'
#' @export
pool_levenetest <- function(object,
                            method="D1"){

  if(all(class(object)!="mistats"))
    stop("object must be of class 'mistats'")
  if(!is.list(object$statistics))
    stop("object must be a list")

  m <- length(object$statistics)

  if(method=="D1"){
    # pool_D1 is called with all coefficients
    # The intercept is removed by name.
    ra_qhat <- lapply(object$statistics, function(x) x$qhat)
    ra_vcov <- lapply(object$statistics, function(x) x$vcov)
    dfcom <- object$statistics[[1]]$dfcom

    output <- pool_D1(ra_qhat = ra_qhat,
                      ra_vcov = ra_vcov,
                      dfcom = dfcom,
                      reiter = !is.null(dfcom))
  }
  if(method=="D2"){
    est_f <- sapply(object$statistics,
                    function(x) x$fstats["value"])


    est_chi <- f2chi(est_f,
                     object$statistics[[1]]$fstats[2])

    output <-
      pool_D2(dw=est_chi,
              v = object$statistics[[1]]$fstats["numdf"]
      )
  }
  class(output) <- "mipool"
  return(output)
}
