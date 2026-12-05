#' Calculates the Brown-Forsythe test.
#'
#' \code{bf_test} Calculates the Brown-Forsythe test for homogeneity
#'  of variance across groups, coefficients, variance-covariance matrix,
#'  and degrees of freedom.
#'
#' @param y numeric response variable.
#' @param x categorical variable.
#' @param formula A formula object to specify the model as normally
#'  used by glm. Use 'factor' to define the grouping variable.
#' @param data A data frame.
#'
#' @details The Levene's test centers around means to calculate
#'  outcome residuals, the Brown-Forsythe test around the median.
#'
#'@return An object containing:
#'  \itemize{
#'  \item \code{fstats} F-test value, including numerator and
#'   denominator degrees of freedom.
#'  \item \code{qhat} pooled coefficients from fit.
#'  \item \code{vcov} variance-covariance matrix.
#'  \item \code{dfcom} degrees of freedom obtained from \code{df.residual}.
#'}
#'
#' @author Martijn Heymans, 2021
#'
#' @seealso \code{\link{with.milist}}
#'
#' @examples
#'
#' imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#' ra <- with(imp_dat, expr=bf_test(Pain ~ factor(Carrying)))
#'
#' @export
bf_test <- function(formula,
                    data) {

  if (!inherits(formula, "formula"))
    stop("'formula' must be a formula, e.g. outcome ~ group")
  if (is.null(data))
    stop("'data' must be provided")

  fit    <-
    lm(formula, data = data, y = TRUE, x = TRUE)
  nr_var <-
    attr(fit$terms, "term.labels")

  if (length(nr_var) != 1L)
    stop("Formula must contain exactly one categorical grouping variable")

  df <-
    fit$model
  names(df)  <-
    c("y", "x")
  df$x <-
    factor(df$x)

  # Brown-Forsythe
  grp_list <- lapply(split(df, df$x), function(grp) {
    grp$resd <- abs(grp$y - median(grp$y))
    grp[, c("x", "resd")]
  })
  df_new <- do.call(rbind, grp_list)

  # residuals
  fit_new <- lm(resd ~ x, data = df_new)

  output <- list(
    fstats = summary(fit_new)$fstatistic,
    qhat   = coef(fit_new),
    vcov   = vcov(fit_new),
    dfcom  = df.residual(fit_new)
  )
  return(output)
}
