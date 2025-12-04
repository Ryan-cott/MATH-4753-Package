#' ntickets
#' @import stats
#'
#' @param N Number of seats on the plane
#' @param gamma Percentage that the flight will actually be overbooked
#' @param p Percentage chance that someone shows up for the flight
#'
#' @returns nc = maximized n value calculated continuously. nd = maximized n value calculated discretely. N = N. p = p
#' @export
#'
#' @examples
#' ntickets(400,0.02,0.95)
ntickets <- function(N = 200, gamma = .02, p = .95){
  layout(2:1)
  # Discrete
  xx <- seq(N,N+20,by = 1)
  obj <- 1-pbinom(N, xx,p) -gamma
  length(xx)
  length(obj)
  opt = xx[which.min(abs(obj))] # Optimal Value of the discrete function

  plot(xx, obj,
       pch =21,
       type = "b",
       bg = ifelse(xx != opt, "blue", "red"),
       xlab = "Number of Tickets sold",
       ylab = "Objective function",
       main = paste("Objective vs n to find optimal tickets sold (",opt,")\n gamma = ", gamma, "N = ", N, ", Discrete"))
  abline(h = 0, lty = 2, col = "red")
  abline(v = opt, lty = 2, col = "red")

  #Continuous
  xx2 <- seq(N, N + 20, by = 0.00001)
  z <- ( (N + 0.5) - xx2 * p ) / sqrt(xx2 * p * (1 - p))
  obj2 <- pnorm(z,lower.tail = FALSE) - gamma
  n_opt <- xx2[which.min(abs(obj2))]
  plot(xx2, obj2,
       type = "l",
       lwd = 2,
       col = "black",
       xlab = "Number of Tickets Sold (n)",
       ylab = "Objective Function",
       main = paste("Objective vs n to find optimal tickets sold (",n_opt,")\n gamma = ", gamma, "N = ", N, ", Continuous"))

  # Add reference lines
  abline(h = 0, lty = 2, col = "blue")
  abline(v = n_opt, lty = 2, col = "blue")


  return(list(nc = n_opt, nd = opt, N = N, p = p, gamma = gamma))


}
v <- ntickets()
summary(v)
v
