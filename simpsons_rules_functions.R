# Simpson's 3/8 Rule and Composite Simpson's 1/3 Rule in R

# ========================================
# Simpson's 3/8 Rule (Single Interval)
# ========================================
# For integrating over a single interval using 4 points
# Formula: ∫ f(x)dx ≈ (3h/8)[f0 + 3f1 + 3f2 + f3]

simp38 <- function(h, f0, f1, f2, f3) {
  result <- 3 * h * (f0 + 3 * f1 + 3 * f2 + f3) / 8
  return(result)
}


# ========================================
# Composite Simpson's 1/3 Rule
# ========================================
# For integrating over multiple subintervals
# Requires an even number of subintervals

simp13m <- function(h, k, f) {
  # k = number of intervals (must be even)
  # h = width of each interval
  # f = vector of function values at each point (length k+1)
  
  # Initialize sum with first point
  sum <- f[1]  # f(0) - R uses 1-based indexing
  
  # Loop through odd indices: 1, 3, 5, ..., k-2
  # Add 4*f(i) for odd indices
  for (i in seq(1, k - 2, by = 2)) {
    sum <- sum + 4 * f[i + 1] + 2 * f[i + 2]  # +1 for R's 1-based indexing
  }
  
  # Add end terms
  sum <- sum + 4 * f[k] + f[k + 1]  # +1 for R's 1-based indexing
  
  # Apply the formula
  result <- h * sum / 3
  return(result)
}


# ========================================
# EXAMPLE USAGE
# ========================================

cat("SIMPSON'S 3/8 RULE - Single Interval\n")
cat("=" %*% 60, "\n\n")

# Example: Integrate f(x) = x^2 from 0 to 2 using Simpson's 3/8
# Divide into 3 subintervals of width h = 2/3
h <- 2/3
f_func <- function(x) x^2

# Evaluate at 4 points: x = 0, 2/3, 4/3, 2
f0 <- f_func(0)
f1 <- f_func(h)
f2 <- f_func(2 * h)
f3 <- f_func(3 * h)

cat("Function: f(x) = x²\n")
cat("Interval: [0, 2], divided into 3 subintervals\n")
cat("h =", h, "\n\n")

cat("Function values:\n")
cat("  f(0)   = f0 =", f0, "\n")
cat("  f(h)   = f1 =", f1, "\n")
cat("  f(2h)  = f2 =", f2, "\n")
cat("  f(3h)  = f3 =", f3, "\n\n")

result_38 <- simp38(h, f0, f1, f2, f3)
cat("Simpson's 3/8 Result:", result_38, "\n")

# Exact integral: ∫₀² x² dx = x³/3 |₀² = 8/3
exact <- 8/3
cat("Exact Result:       ", exact, "\n")
cat("Error:              ", abs(result_38 - exact), "\n\n")


cat("\nSIMPSON'S 1/3 COMPOSITE RULE - Multiple Intervals\n")
cat("=" %*% 60, "\n\n")

# Example: Integrate f(x) = sin(x) from 0 to π using 4 subintervals
a <- 0
b <- pi
k <- 4  # number of intervals (must be even)
h <- (b - a) / k

f_func2 <- function(x) sin(x)

# Create function values at k+1 points
x_vals <- seq(a, b, by = h)
f_vals <- f_func2(x_vals)

cat("Function: f(x) = sin(x)\n")
cat("Interval: [0, π]\n")
cat("Number of intervals: k =", k, "\n")
cat("Width: h =", h, "\n\n")

cat("Function values:\n")
for (i in 1:(k + 1)) {
  cat(sprintf("  f(x_%d) = f(%.4f) = %.6f\n", i - 1, x_vals[i], f_vals[i]))
}
cat("\n")

result_13m <- simp13m(h, k, f_vals)
cat("Simpson's 1/3 Composite Result:", result_13m, "\n")

# Exact integral: ∫₀^π sin(x) dx = 2
exact2 <- 2
cat("Exact Result:                  ", exact2, "\n")
cat("Error:                         ", abs(result_13m - exact2), "\n\n")


cat("\nCOMPARISON: Different Numbers of Intervals\n")
cat("=" %*% 60, "\n\n")

# Integrate ∫₀^π sin(x) dx with increasing number of intervals
k_values <- c(2, 4, 8, 16, 32)
results_table <- data.frame(
  k = k_values,
  h = (b - a) / k_values,
  Result = NA,
  Error = NA
)

for (i in seq_along(k_values)) {
  k_temp <- k_values[i]
  h_temp <- (b - a) / k_temp
  x_temp <- seq(a, b, by = h_temp)
  f_temp <- f_func2(x_temp)
  
  result_temp <- simp13m(h_temp, k_temp, f_temp)
  results_table$Result[i] <- result_temp
  results_table$Error[i] <- abs(result_temp - exact2)
}

print(results_table)

cat("\nAs k increases (more intervals), the error decreases.\n")
cat("Simpson's 1/3 has O(h⁴) convergence.\n")
