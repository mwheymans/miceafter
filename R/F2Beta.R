#' Beta transformation of F value
#'
#' \code{F2Beta} Beta transformation of F value
#'
#' @param F_value The F values.
#' @param df_num Numerator degrees of freedom.
#' @param df_denom Denominator degrees of freedom.
#'
#' @return A list object containing the Beta value and
#'  shape parameters a and b of the Beta distribution.
#'
#' @author Martijn Heymans, 2024
#'
#' @examples
#'  F2Beta(F_value=6.856, df_num=2, df_denom=156)
#'
#' @export
F2Beta <- function(F_value, df_num, df_denom){
  B <- (df_num*F_value) / (df_denom + (df_num*F_value))
  a <- df_num/2
  b <- df_denom/2
  obj <- list(B_value=B, a=a, b=b)
  return(obj)
}
