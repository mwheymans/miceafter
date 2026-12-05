#' Calculates the risk ratio (RR) and standard error.
#'
#' \code{risk_ratio} Calculates the risk ratio and standard error.
#'
#' @param formula A formula object to specify the model as
#'  normally used by glm.
#' @param data An objects of class \code{milist}, created by
#'  \code{df2milist}, \code{list2milist} or \code{mids2milist}.
#'
#' @details Note that the standard error of the RR is in fact the
#'  standard error of the (natural) risk ratio.
#'
#' @return The risk ratio, related standard error and
#'  complete data degrees of freedom (dfcom) as n-2.
#'
#' @author Martijn Heymans, 2021
#'
#' @seealso \code{\link{with.milist}}
#'
#' @examples
#'
#' imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#' ra <- with(imp_dat, expr=risk_ratio(Chronic ~ Radiation))
#'
#' @export
risk_ratio <- function(formula,
                       data) {

  if (!inherits(formula, "formula"))
    stop("'formula' must be a formula, e.g. outcome ~ exposure")
  if (is.null(data))
    stop("'data' must be provided")

  # model frame
  mf      <- model.frame(formula, data = data)
  nr_var  <- attr(terms(formula), "term.labels")

  if (length(nr_var) != 1L)
    stop("Formula must contain exactly one binary exposure variable")

  colnames(mf) <- c("y", "x")

  # binary outcome check
  if (!all(mf$y == 1L | mf$y == 0L))
    stop("Outcome variable 'y' must be binary (0/1 only)")

  gr <- sort(unique(mf$x))
  if (length(gr) != 2L)
    stop("Exposure variable 'x' must have exactly two groups")

  sub1 <-
    mf[mf$x == gr[2L], ]   # exposed group
  sub0 <-
    mf[mf$x == gr[1L], ]   # reference group
  n1   <-
    nrow(sub1)
  n0   <-
    nrow(sub0)
  x1   <-
    sum(sub1$y)
  x0   <-
    sum(sub0$y)

  if (x1 == 0L || x0 == 0L)
    stop("One or both groups have zero events; risk ratio is undefined")

  # risk ratio on log scale
  p1hat  <- x1 / n1
  p0hat  <- x0 / n0
  log_rr <- log(p1hat / p0hat)
  se_log_rr <- sqrt(1/x1 - 1/n1 + 1/x0 - 1/n0)
  dfcom  <- n1 + n0 - 2L

  output <- list(
    estimate = log_rr,
    se       = se_log_rr,
    df       = dfcom,
    groups   = gr
  )
  return(output)
}
