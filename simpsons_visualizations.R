# Visualizations for Simpson's 1/3 and Simpson's 3/8 Rules
# This script creates plots showing the function, interpolating polynomials, and error analysis

# Install required packages if not already installed
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("gridExtra")) install.packages("gridExtra")
if (!require("dplyr")) install.packages("dplyr")

library(ggplot2)
library(gridExtra)
library(dplyr)

# ========================================
# Define functions
# ========================================

# Simpson's 3/8 Rule
simp38 <- function(h, f0, f1, f2, f3) {
  result <- 3 * h * (f0 + 3 * f1 + 3 * f2 + f3) / 8
  return(result)
}

# Simpson's 1/3 composite rule
simp13m <- function(h, k, f) {
  sum <- f[1]
  for (i in seq(1, k - 2, by = 2)) {
    sum <- sum + 4 * f[i + 1] + 2 * f[i + 2]
  }
  sum <- sum + 4 * f[k] + f[k + 1]
  result <- h * sum / 3
  return(result)
}

# Lagrange basis polynomials for Simpson's 1/3 (3 points on [0,2])
L0 <- function(alpha) {
  (alpha^2 / 2) - (3 * alpha / 2) + 1
}

L1 <- function(alpha) {
  -alpha^2 + 2 * alpha
}

L2 <- function(alpha) {
  (alpha^2 / 2) - (alpha / 2)
}

# Quadratic interpolating polynomial
P2 <- function(alpha, f0, f1, f2) {
  f0 * L0(alpha) + f1 * L1(alpha) + f2 * L2(alpha)
}

# ========================================
# VISUALIZATION 1: Lagrange Basis Polynomials
# ========================================

alpha_seq <- seq(0, 2, by = 0.01)
df_basis <- data.frame(
  alpha = rep(alpha_seq, 3),
  value = c(L0(alpha_seq), L1(alpha_seq), L2(alpha_seq)),
  basis = rep(c("L₀(α)", "L₁(α)", "L₂(α)"), each = length(alpha_seq))
)

plot1 <- ggplot(df_basis, aes(x = alpha, y = value, color = basis, linetype = basis)) +
  geom_line(size = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50", size = 0.5) +
  geom_vline(xintercept = c(0, 1, 2), linetype = "dotted", color = "gray70", size = 0.5) +
  geom_point(aes(x = c(0, 1, 2), y = c(1, 0, 0)), color = "#F8766D", size = 3, inherit.aes = FALSE) +
  geom_point(aes(x = c(0, 1, 2), y = c(0, 1, 0)), color = "#00BA38", size = 3, inherit.aes = FALSE) +
  geom_point(aes(x = c(0, 1, 2), y = c(0, 0, 1)), color = "#619CFF", size = 3, inherit.aes = FALSE) +
  labs(
    title = "Lagrange Basis Polynomials for Simpson's 1/3 Rule",
    subtitle = "3 points on interval [0, 2]",
    x = "α",
    y = "L(α)",
    color = "Basis",
    linetype = "Basis"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 12))

# ========================================
# VISUALIZATION 2: Simpson's 1/3 - Function and Interpolating Polynomial
# ========================================

# Original function for testing
f_original <- function(x) sin(pi * x / 2)

# For Simpson's 1/3 on [0, 2]
alpha_fine <- seq(0, 2, by = 0.01)
x_points <- c(0, 1, 2)
f_points <- f_original(x_points)

# Interpolating polynomial
P2_values <- sapply(alpha_fine, function(a) P2(a, f_points[1], f_points[2], f_points[3]))

# Original function values
f_fine <- f_original(alpha_fine)

df_interp <- data.frame(
  alpha = alpha_fine,
  original = f_fine,
  interpolating = P2_values
)

plot2 <- ggplot(df_interp, aes(x = alpha)) +
  geom_line(aes(y = original, color = "Original Function"), size = 1) +
  geom_line(aes(y = interpolating, color = "Interpolating Polynomial (P₂)"), 
            size = 1, linetype = "dashed") +
  geom_point(aes(x = x_points, y = f_points), color = "red", size = 4) +
  geom_vline(xintercept = x_points, linetype = "dotted", color = "gray70", alpha = 0.5) +
  geom_ribbon(aes(ymin = pmin(original, interpolating), 
                  ymax = pmax(original, interpolating),
                  fill = "Error Region"), alpha = 0.2) +
  labs(
    title = "Simpson's 1/3: Function vs Interpolating Polynomial",
    subtitle = "f(x) = sin(πx/2) on [0, 2]",
    x = "x",
    y = "f(x)",
    color = "Type",
    fill = "Error"
  ) +
  scale_color_manual(values = c("Original Function" = "#440154", "Interpolating Polynomial (P₂)" = "#FDE724")) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 12))

# ========================================
# VISUALIZATION 3: Simpson's 3/8 on Last 4 Points (sin function)
# ========================================

# Integrate sin(x) from 0 to pi with 4 intervals
a <- 0
b <- pi
k <- 4
h <- (b - a) / k

x_vals <- seq(a, b, by = h)
f_vals <- sin(x_vals)

# Last 4 points
last_4_idx <- 2:5
last_4_x <- x_vals[last_4_idx]
last_4_f <- f_vals[last_4_idx]

# Fine grid for plotting
x_last_4_fine <- seq(last_4_x[1], last_4_x[4], by = 0.01)
f_last_4_fine <- sin(x_last_4_fine)

# Cubic interpolating polynomial through last 4 points
# Using Lagrange basis for these 4 points
cubic_interp <- function(x, x_pts, y_pts) {
  n <- length(x_pts)
  result <- 0
  for (i in 1:n) {
    L <- 1
    for (j in 1:n) {
      if (i != j) {
        L <- L * (x - x_pts[j]) / (x_pts[i] - x_pts[j])
      }
    }
    result <- result + y_pts[i] * L
  }
  return(result)
}

P3_values <- sapply(x_last_4_fine, function(x) cubic_interp(x, last_4_x, last_4_f))

df_38 <- data.frame(
  x = x_last_4_fine,
  original = sin(x_last_4_fine),
  cubic = P3_values
)

plot3 <- ggplot(df_38, aes(x = x)) +
  geom_line(aes(y = original, color = "sin(x)"), size = 1) +
  geom_line(aes(y = cubic, color = "Cubic Interpolating Polynomial"), 
            size = 1, linetype = "dashed") +
  geom_point(aes(x = last_4_x, y = last_4_f), color = "red", size = 4) +
  geom_vline(xintercept = last_4_x, linetype = "dotted", color = "gray70", alpha = 0.5) +
  geom_ribbon(aes(ymin = pmin(original, cubic), 
                  ymax = pmax(original, cubic),
                  fill = "Error Region"), alpha = 0.2) +
  labs(
    title = "Simpson's 3/8: Last 4 Points from Composite Rule",
    subtitle = sprintf("f(x) = sin(x) on [%.4f, %.4f]", last_4_x[1], last_4_x[4]),
    x = "x",
    y = "f(x)",
    color = "Type",
    fill = "Error"
  ) +
  scale_color_manual(values = c("sin(x)" = "#440154", "Cubic Interpolating Polynomial" = "#FDE724")) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 12))

# ========================================
# VISUALIZATION 4: Area Under Curve - Simpson's 1/3 vs Exact
# ========================================

# Simpson's 1/3 composite
k <- 4
h_comp <- (b - a) / k
x_all <- seq(a, b, by = h_comp)
f_all <- sin(x_all)

# Create data for visualization
df_area <- data.frame(x = numeric(), y = numeric(), group = character())

# Original curve
x_fine_full <- seq(a, b, by = 0.01)
f_fine_full <- sin(x_fine_full)
df_area <- rbind(df_area, data.frame(x = x_fine_full, y = f_fine_full, group = "Function"))

# Simpson's 1/3 approximation segments
for (i in 1:(k/2)) {
  x_seg <- seq(x_all[2*i - 1], x_all[2*i + 1], by = 0.01)
  # Fit parabola through 3 points
  x_pts <- c(x_all[2*i - 1], x_all[2*i], x_all[2*i + 1])
  y_pts <- c(f_all[2*i - 1], f_all[2*i], f_all[2*i + 1])
  
  y_seg <- sapply(x_seg, function(x) cubic_interp(x, x_pts, y_pts))
  df_area <- rbind(df_area, data.frame(x = x_seg, y = y_seg, group = "Simpson's 1/3 Approx"))
}

# Evaluation points
df_points <- data.frame(x = x_all, y = f_all)

plot4 <- ggplot(df_area, aes(x = x, y = y, color = group, linetype = group)) +
  geom_line(size = 1) +
  geom_point(data = df_points, aes(x = x, y = y), color = "red", size = 3, inherit.aes = FALSE) +
  geom_area(data = filter(df_area, group == "Function"), 
            aes(fill = "Actual Area"), alpha = 0.2, color = NA) +
  labs(
    title = "Simpson's 1/3 Composite Rule: Area Approximation",
    subtitle = sprintf("∫₀^π sin(x) dx ≈ %.6f (Exact = 2.000000)", simp13m(h_comp, k, f_all)),
    x = "x",
    y = "f(x)",
    color = "Curve",
    linetype = "Curve",
    fill = "Region"
  ) +
  scale_color_manual(values = c("Function" = "#440154", "Simpson's 1/3 Approx" = "#FDE724")) +
  scale_fill_manual(values = c("Actual Area" = "#1f77b4")) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 12))

# ========================================
# VISUALIZATION 5: Convergence Analysis
# ========================================

k_values <- c(2, 4, 6, 8, 10, 12, 16, 20, 32)
results_conv <- data.frame(
  k = k_values,
  h = (b - a) / k_values,
  error = numeric(length(k_values))
)

exact_integral <- 2

for (i in seq_along(k_values)) {
  k_temp <- k_values[i]
  h_temp <- (b - a) / k_temp
  x_temp <- seq(a, b, by = h_temp)
  f_temp <- sin(x_temp)
  
  result_temp <- simp13m(h_temp, k_temp, f_temp)
  results_conv$error[i] <- abs(result_temp - exact_integral)
}

plot5 <- ggplot(results_conv, aes(x = k, y = error)) +
  geom_point(size = 3, color = "#440154") +
  geom_line(color = "#440154", size = 1) +
  scale_y_log10() +
  labs(
    title = "Simpson's 1/3 Convergence Analysis",
    subtitle = "Integration error vs. number of intervals",
    x = "Number of Intervals (k)",
    y = "Absolute Error (log scale)",
    caption = "O(h⁴) convergence: error decreases as k⁴"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 12))

# ========================================
# VISUALIZATION 6: Error Comparison Table
# ========================================

# Create comparison data
comparison_data <- data.frame(
  Method = c("Simpson's 1/3 (k=4)", "Simpson's 3/8 (Last 4 pts)"),
  Interval = c("[0, π]", sprintf("[%.4f, %.4f]", last_4_x[1], last_4_x[4])),
  Approximation = c(
    round(simp13m(h_comp, k, f_all), 10),
    round(simp38(h, last_4_f[1], last_4_f[2], last_4_f[3], last_4_f[4]), 10)
  ),
  Exact = c(2.0, 1.7071067812),
  Error = c(
    abs(simp13m(h_comp, k, f_all) - 2.0),
    abs(simp38(h, last_4_f[1], last_4_f[2], last_4_f[3], last_4_f[4]) - 1.7071067812)
  )
)

# Create a table plot (text-based visualization)
plot6 <- ggplot(comparison_data, aes(x = 1, y = 1:nrow(comparison_data))) +
  geom_text(aes(label = Method), x = 0.1, hjust = 0, size = 4, fontface = "bold") +
  geom_text(aes(label = Interval), x = 0.35, hjust = 0, size = 3.5) +
  geom_text(aes(label = sprintf("%.6f", Approximation)), x = 0.55, hjust = 0.5, size = 3.5) +
  geom_text(aes(label = sprintf("%.6f", Exact)), x = 0.7, hjust = 0.5, size = 3.5) +
  geom_text(aes(label = sprintf("%.2e", Error)), x = 0.85, hjust = 0.5, size = 3.5) +
  geom_text(aes(label = "Method"), x = 0.1, y = nrow(comparison_data) + 0.5, hjust = 0, 
            fontface = "bold", size = 4) +
  geom_text(aes(label = "Interval"), x = 0.35, y = nrow(comparison_data) + 0.5, hjust = 0, 
            fontface = "bold", size = 3.5) +
  geom_text(aes(label = "Approx"), x = 0.55, y = nrow(comparison_data) + 0.5, hjust = 0.5, 
            fontface = "bold", size = 3.5) +
  geom_text(aes(label = "Exact"), x = 0.7, y = nrow(comparison_data) + 0.5, hjust = 0.5, 
            fontface = "bold", size = 3.5) +
  geom_text(aes(label = "Error"), x = 0.85, y = nrow(comparison_data) + 0.5, hjust = 0.5, 
            fontface = "bold", size = 3.5) +
  xlim(0, 1) +
  ylim(0.5, nrow(comparison_data) + 1) +
  theme_void() +
  labs(title = "Comparison: Simpson's 1/3 vs Simpson's 3/8")

# ========================================
# SAVE COMBINED VISUALIZATION
# ========================================

# Combine all plots
combined_plot <- gridExtra::grid.arrange(
  plot1, plot2, plot3, plot4, plot5, plot6,
  ncol = 2,
  top = grid::textGrob("Simpson's Rules: Visualizations", gp = grid::gpar(fontsize = 16, fontface = "bold"))
)

# Save to file
png(file = "/mnt/user-data/outputs/simpsons_rules_visualizations.png", 
    width = 1400, height = 1200, res = 100)
print(combined_plot)
dev.off()

cat("Visualization saved to: /mnt/user-data/outputs/simpsons_rules_visualizations.png\n\n")

# Also save individual plots
png(file = "/mnt/user-data/outputs/lagrange_basis_polynomials.png", 
    width = 800, height = 600, res = 100)
print(plot1)
dev.off()

png(file = "/mnt/user-data/outputs/simpsons_13_interpolation.png", 
    width = 800, height = 600, res = 100)
print(plot2)
dev.off()

png(file = "/mnt/user-data/outputs/simpsons_38_last_4_points.png", 
    width = 800, height = 600, res = 100)
print(plot3)
dev.off()

png(file = "/mnt/user-data/outputs/simpsons_13_area_approximation.png", 
    width = 800, height = 600, res = 100)
print(plot4)
dev.off()

png(file = "/mnt/user-data/outputs/convergence_analysis.png", 
    width = 800, height = 600, res = 100)
print(plot5)
dev.off()

cat("All individual plots saved to /mnt/user-data/outputs/\n")
