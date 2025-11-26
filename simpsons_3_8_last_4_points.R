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
cat("Simpson's 1/3 has O(h⁴) convergence.\n\n")


# ========================================
# NEW: Apply Simpson's 3/8 Rule to Last 4 Points
# ========================================

cat("\n")
cat("=" %*% 70, "\n")
cat("APPLYING SIMPSON'S 3/8 RULE TO THE LAST 4 POINTS\n")
cat("=" %*% 70, "\n\n")

cat("From the composite Simpson's 1/3 integration above:\n")
cat("Function: f(x) = sin(x) on [0, π] with k =", k, "subintervals\n")
cat("All evaluation points and values:\n\n")

for (i in 1:(k + 1)) {
  cat(sprintf("  Point %d: x = %.6f,  f(x) = %.6f\n", i - 1, x_vals[i], f_vals[i]))
}
cat("\n")

# Extract the last 4 points (indices k-2, k-1, k, k+1 in 0-based)
# In R's 1-based indexing: indices k-1, k, k+1, k+2
idx_start <- k - 1  # This is the 3rd from last point
idx_end <- k + 1    # This is the last point

last_4_x <- x_vals[idx_start:idx_end]
last_4_f <- f_vals[idx_start:idx_end]

cat("Last 4 points (indices", idx_start-1, "to", idx_end-1, "in 0-based indexing):\n\n")
for (i in 1:4) {
  cat(sprintf("  Point: x = %.6f,  f(x) = %.6f\n", last_4_x[i], last_4_f[i]))
}
cat("\n")

# Apply Simpson's 3/8 Rule to these 4 points
# The interval is divided into 3 subintervals, each of width h
cat("Applying Simpson's 3/8 Rule:\n")
cat("h =", h, "\n")
cat("f₀ =", last_4_f[1], "\n")
cat("f₁ =", last_4_f[2], "\n")
cat("f₂ =", last_4_f[3], "\n")
cat("f₃ =", last_4_f[4], "\n\n")

result_38_last4 <- simp38(h, last_4_f[1], last_4_f[2], last_4_f[3], last_4_f[4])

cat("Formula: ∫ f(x)dx ≈ (3h/8)[f₀ + 3f₁ + 3f₂ + f₃]\n")
cat("       = (3 ×", h, "/8) × [", last_4_f[1], "+ 3 ×", last_4_f[2], 
    "+ 3 ×", last_4_f[3], "+", last_4_f[4], "]\n")
cat("       =", result_38_last4, "\n\n")

# Exact integral over this region: from x = 3h to x = 4h
x_start <- last_4_x[1]
x_end <- last_4_x[4]

exact_38 <- -(cos(x_end) - cos(x_start))

cat("Integration interval: [", x_start, ", ", x_end, "]\n")
cat("Exact integral (analytical):  ", exact_38, "\n")
cat("Simpson's 3/8 approximation:  ", result_38_last4, "\n")
cat("Error:                        ", abs(exact_38 - result_38_last4), "\n\n")

cat("=" %*% 70, "\n")
cat("COMPARISON: Last 4 Points Only\n")
cat("=" %*% 70, "\n\n")

comparison_df <- data.frame(
  Method = c("Simpson's 1/3 (k=4, full interval)", 
             "Simpson's 3/8 (last 4 points only)"),
  Interval = c(sprintf("[0, π]"), sprintf("[%.4f, %.4f]", x_start, x_end)),
  Result = c(result_13m, result_38_last4),
  Exact = c(exact2, exact_38),
  Error = c(abs(result_13m - exact2), abs(exact_38 - result_38_last4))
)

print(comparison_df)

cat("\n")
cat("Note: Simpson's 3/8 on the last 4 points gives high accuracy for that\n")
cat("subregion, demonstrating the effectiveness of the 3/8 rule for single\n")
cat("intervals with 4 equally-spaced points.\n")
