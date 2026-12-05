#' Calculates the R-squared and F value of a Multiple linear regression model.
#'
#' \code{Rsquared_est} the R-squared and F value of a Multiple linear regression model.
#'
#' @param formula A formula object to specify the model as normally used by glm.
#' @param data A data frame. When used within \code{with} on an object of class
#'  \code{milist} (created by \code{df2milist}, \code{list2milist} or
#'  \code{mids2milist}), each imputed dataset is passed to this argument.
#'
#'@return An object containing:
#'  \itemize{
#'  \item \code{R2stats} R squared value
#'  \item \code{Fvalue} F value
#'  \item \code{df_num} Numerator degrees of freedom.
#'  \item \code{df_denom} Denominator degrees of freedom.
#'  \item \code{dfcom} Sample size n of the completed dataset (not degrees of freedom).
#'}
#'
#' @author Martijn Heymans, 2024
#'
#' @seealso \code{\link{with.milist}}
#'
#' @examples
#'
#' imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#' ra <- with(imp_dat, expr=Rsquared_est(Pain ~ Gender + Function))
#'
#' @export
Rsquared_est <- function(formula,
                         data){

  if(missing(formula) || is_empty(formula))
    stop("Define regression formula")
  if(missing(data))
    stop("data must be provided")

  fit <-
    lm(formula, data = data)
  fsum <-
    summary(fit)

  objr <-
    matrix(c(fsum$r.squared,
             fsum$fstatistic[1],
             fsum$fstatistic[2],
             fsum$fstatistic[3],
             stats::nobs(fit)), 1, 5)
  dimnames(objr) <- list(NULL, c("R2stats",
                                 "Fvalue",
                                 "df_num",
                                 "df_denom",
                                 "dfcom"))
  # for Method D1
  obj <-
    list(stats=objr, qhat=coef(fit), vcov=vcov(fit))

  return(obj)
}
