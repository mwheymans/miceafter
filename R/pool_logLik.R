#' Pools Log Likelihood values of a Regression model
#'
#' \code{pool_logLik} Pools Log Likelihood values of a regression model obtained
#'  after Multiple Imputation
#'
#' @param fit A model fit object of class 'mistats' ('Multiply Imputed
#'  Statistical Analyses').
#'
#' @author Martijn Heymans, 2022
#'
#' @examples
#'
#'  dat_list <- df2milist(lbpmilr, impvar="Impnr")
#'  fit <- with(data=dat_list,
#'   expr = glm(Chronic ~ factor(Carrying) + Radiation + Age),
#'   family = binomial)
#'  pool_logLik(fit)
#'
#' @export
pool_logLik <- function(fit){

  call <- match.call()

  if(!inherits(fit, 'mistats'))
    stop("fit must be of class 'mistats'")

  fit <- fit$statistics

  m <-
    length(fit)

  est <-
    sapply(fit, function(x) coef(x))
  if(is.vector(est)) {
    qbar <-
      mean(est)
    names(qbar) <-
      tidy(fit[[1]], effects = "fixed")$term
  } else {
    qbar <-
      rowMeans(sapply(fit, function(x) coef(x)))
  }

  k <-
    length(qbar)

  LL_completed <-
    model_LL_fixed(fit, coef_fixed = qbar)

  obj <- list(LL_completed = LL_completed,
              LL_pooled = mean(LL_completed))
  return(obj)
}
