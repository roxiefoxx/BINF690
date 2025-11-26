forward_elimination <- function(A, b) {
  n <- nrow(A)
  Ab <- cbind(A, b)
  
  for (k in 1:(n - 1)) {          # pivot row
    if (Ab[k, k] == 0) stop("Zero pivot encountered")  # no pivoting, simple case
    for (i in (k + 1):n) {        # rows below pivot
      factor <- Ab[i, k] / Ab[k, k]
      Ab[i, k:ncol(Ab)] <- Ab[i, k:ncol(Ab)] - factor * Ab[k, k:ncol(Ab)]
    }
  }
  
  return(Ab)
}


back_substitution <- function(U, y) {
  n <- nrow(U)
  x <- numeric(n)
  
  for (i in n:1) {
    sum_known <- if (i < n) sum(U[i, (i + 1):n] * x[(i + 1):n]) else 0
    x[i] <- (y[i] - sum_known) / U[i, i]
  }
  
  return(x)
}


gauss_solve <- function(A, b) {
  n  <- nrow(A)
  Ab <- forward_elimination(A, b)
  
  U <- Ab[, 1:n, drop = FALSE]
  y <- Ab[, n + 1]
  
  x <- back_substitution(U, y)
  return(x)
}




# A <- matrix(c(8, 2, -2,
#              10, 2, 4,
#              12, 2, 2), nrow = 3, byrow = TRUE)
# b <- c(8, 16, 16)
# x <- gauss_solve(A, b)