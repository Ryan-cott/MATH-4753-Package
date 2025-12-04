#' A normal curve with the tail end shaded
#'
#' @param mu  # The average
#' @param sigma # Standard Deviation
#' @param a # Value to shade to and calculate area of
#' @returns # A plot of Y~N(mu,sigma) with tail end shaded to a and the area of shaded area calculated
#' @import graphics
#' @importFrom grDevices rainbow
#' @importFrom stats dnorm pnorm
#' @export
#'
#' @examples
#' myncurve(2,8,5)
myncurve = function(mu, sigma,a){
  curve(dnorm(x,mean=mu,sd=sigma), xlim = c(mu-3*sigma, mu + 3*sigma))
  list(mu = mu, sigma = sigma)
  xcurve = seq(mu - 3*sigma, a, length = 1000)
  ycurve = dnorm(xcurve, mean = mu, sd = sigma)
  polygon(c(mu - 3*sigma, xcurve, a), c(0, ycurve, 0), col = "red", border = NA)
  prob <- pnorm(a, mean = mu, sd = sigma)

  return(prob)
}
