# Reproduce the calculations and figures for the expectation lesson.
# From portfolio-project/, run: Rscript assets/code/expected-value-is-a-decision-tool.R
# Uses base R only. The target directory is created if necessary.

output_dir <- file.path("assets", "images", "expectation")
if (!dir.exists(output_dir) &&
    !dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)) {
  stop("Cannot create figure output directory: ", output_dir)
}

bg <- "#161d24"
fg <- "#dbe4ec"
muted <- "#8fa1b3"
grid_color <- "#26313c"
accent <- "#f5a623"
blue <- "#79b8ff"

start_plot <- function(filename, width = 1200, height = 800) {
  png(file.path(output_dir, filename), width = width, height = height,
      res = 144, bg = bg)
  par(bg = bg, fg = grid_color, col.axis = muted, col.lab = fg,
      col.main = fg, col.sub = muted, mar = c(5, 5, 5, 2), cex = 0.9)
}

draw_axes <- function() {
  grid(col = grid_color, lty = "dotted")
  axis(1, col = grid_color, col.ticks = muted, col.axis = muted)
  axis(2, col = grid_color, col.ticks = muted, col.axis = muted, las = 1)
  box(col = grid_color)
}

normal_moment <- function(n, c = 0, mean = 1, variance = 5) {
  stopifnot(length(n) == 1, is.finite(n), n >= 0, n == floor(n),
            is.finite(c), is.finite(mean), is.finite(variance), variance > 0)
  integrate(
    function(x) (x - c)^n * dnorm(x, mean = mean, sd = sqrt(variance)),
    lower = -Inf, upper = Inf
  )$value
}

normal_variance <- function(mean, variance) {
  normal_moment(n = 2, c = mean, mean = mean, variance = variance)
}

expected_2_plus_x_squared <- normal_moment(2, c = -2)
var_4_plus_3x <- 9 * normal_variance(mean = 1, variance = 5)
direct_variance_check <- normal_variance(mean = 7, variance = 45)
stopifnot(all.equal(expected_2_plus_x_squared, 14, tolerance = 1e-7),
          all.equal(var_4_plus_3x, 45, tolerance = 1e-7),
          all.equal(direct_variance_check, 45, tolerance = 1e-7))

taxiCab <- function(side = 3) {
  stopifnot(length(side) == 1, is.finite(side), side > 0)
  half_side <- side / 2
  expected_abs_x <- integrate(
    function(x) abs(x) / (2 * half_side),
    lower = -half_side, upper = half_side
  )$value
  2 * expected_abs_x
}

expected_taxi_distance <- taxiCab(3)
stopifnot(all.equal(expected_taxi_distance, 1.5, tolerance = 1e-10))

set.seed(631)
n <- 100000
x_taxi <- runif(n, min = -1.5, max = 1.5)
y_taxi <- runif(n, min = -1.5, max = 1.5)
distance <- abs(x_taxi) + abs(y_taxi)
taxi_mean <- mean(distance)
taxi_se <- sd(distance) / sqrt(n)
taxi_ci <- taxi_mean + c(-1, 1) * 1.96 * taxi_se
stopifnot(abs(taxi_mean - 1.5) < 0.02,
          abs(var(distance) - 0.375) < 0.01)

cat("Normal moments and taxi distance:\n")
print(c(`E[(2 + X)^2]` = expected_2_plus_x_squared,
        `Var(4 + 3X)` = var_4_plus_3x,
        `Direct variance check` = direct_variance_check,
        `Taxi distance, exact` = expected_taxi_distance,
        `Taxi distance, simulated` = taxi_mean,
        `Taxi Monte Carlo SE` = taxi_se,
        `Taxi 95% interval lower` = taxi_ci[1],
        `Taxi 95% interval upper` = taxi_ci[2]), digits = 8)

discrete_moments <- function(values, probabilities) {
  stopifnot(length(values) == length(probabilities), length(values) > 0,
            all(is.finite(values)), all(is.finite(probabilities)),
            all(probabilities >= 0), abs(sum(probabilities) - 1) < 1e-12)
  mu <- sum(values * probabilities)
  variance <- sum((values - mu)^2 * probabilities)
  c(mean = mu, variance = variance, sd = sqrt(variance))
}

job_options <- function(investment_a = 10000, investment_b = 3000,
                        salary_difference = 5000,
                        probabilities_a = c(0.4, 0.1, 0.5),
                        probabilities_b = c(0.8, 0.2)) {
  a <- discrete_moments(investment_a + c(1000, 0, -600), probabilities_a)
  b_investment <- discrete_moments(investment_b + c(1000, -500), probabilities_b)
  b_total <- b_investment
  b_total[["mean"]] <- b_total[["mean"]] + salary_difference
  list(a = a, b_investment = b_investment, b_total = b_total,
       difference_a_minus_b = a[["mean"]] - b_total[["mean"]])
}

job <- job_options()
stopifnot(all.equal(job$a[["mean"]], 10100),
          all.equal(job$b_investment[["mean"]], 3700),
          all.equal(job$b_total[["mean"]], 8700),
          all.equal(job$difference_a_minus_b, 1400),
          all.equal(job$a[["variance"]], 570000),
          all.equal(job$b_total[["variance"]], 360000))

job_results <- data.frame(
  option = c("Job A", "Job B (including salary difference)"),
  expected_value = c(job$a[["mean"]], job$b_total[["mean"]]),
  variance = c(job$a[["variance"]], job$b_total[["variance"]]),
  standard_deviation = c(job$a[["sd"]], job$b_total[["sd"]])
)
cat("\nJob comparison:\n")
print(job_results, digits = 8, row.names = FALSE)
cat("Expected difference (A - B):", job$difference_a_minus_b, "\n")

start_plot("job-options-expected-value.png")
outcomes_a <- c(11000, 10000, 9400)
outcomes_b <- c(9000, 7500)
probabilities_a <- c(0.4, 0.1, 0.5)
probabilities_b <- c(0.8, 0.2)
plot(NA, xlim = c(7100, 11400), ylim = c(0.45, 2.55), axes = FALSE,
     xlab = "Total value ($)", ylab = "",
     main = "Job A has the higher expectation and the wider spread")
mtext("Diamonds mark expected value; horizontal bars cover one SD on either side",
      side = 3, line = 0.5, col = muted, cex = 0.9)
grid(col = grid_color, lty = "dotted")
axis(1, col = grid_color, col.ticks = muted, col.axis = muted)
axis(2, at = c(1, 2), labels = c("Job B", "Job A"),
     col = grid_color, col.ticks = muted, col.axis = fg, las = 1)
box(col = grid_color)
points(outcomes_a, rep(2, 3), pch = 19, cex = 1.5, col = accent)
points(outcomes_b, rep(1, 2), pch = 19, cex = 1.5, col = blue)
text(outcomes_a, rep(2.17, 3), labels = sprintf("p = %.1f", probabilities_a),
     col = fg, cex = 0.85)
text(outcomes_b, rep(1.17, 2), labels = sprintf("p = %.1f", probabilities_b),
     col = fg, cex = 0.85)
segments(job$a[["mean"]] - job$a[["sd"]], 2,
         job$a[["mean"]] + job$a[["sd"]], 2, col = fg, lwd = 3)
segments(job$b_total[["mean"]] - job$b_total[["sd"]], 1,
         job$b_total[["mean"]] + job$b_total[["sd"]], 1, col = fg, lwd = 3)
points(c(job$b_total[["mean"]], job$a[["mean"]]), c(1, 2),
       pch = 18, cex = 1.8, col = fg)
text(job$a[["mean"]], 1.82, "E[A] = $10,100", col = fg, cex = 0.9)
text(job$b_total[["mean"]], 0.82, "E[B] = $8,700", col = fg, cex = 0.9)
dev.off()

parking_costs <- function(hours, hourly_cost = 3, citation_cost = 40,
                          mean_visit_time = 6) {
  stopifnot(length(hours) == 1, is.finite(hours), hours >= 0,
            is.finite(hourly_cost), hourly_cost >= 0,
            is.finite(citation_cost), citation_cost >= 0,
            is.finite(mean_visit_time), mean_visit_time > 0)
  probability <- punif(hours, min = 0, max = 2 * mean_visit_time)
  illegal <- citation_cost * probability
  legal <- hourly_cost * hours
  c(citation_probability = probability,
    illegal_expected_cost = illegal,
    legal_cost = legal,
    expected_saving_if_legal = illegal - legal)
}

parking_answer <- parking_costs(5)
stopifnot(all.equal(parking_answer[["citation_probability"]], 5 / 12),
          all.equal(parking_answer[["illegal_expected_cost"]], 50 / 3),
          all.equal(parking_answer[["legal_cost"]], 15))
cat("\nParking for five hours:\n")
print(parking_answer, digits = 8)

hours <- seq(0, 12, length.out = 501)
parking_curve <- t(vapply(hours, parking_costs, numeric(4)))
start_plot("parking-expected-cost.png", height = 1000)
par(mfrow = c(2, 1), mar = c(4.5, 5, 4, 1.5))
plot(hours, parking_curve[, "citation_probability"], type = "n", axes = FALSE,
     ylim = c(0, 1.04), xlab = "Parking duration (hours)",
     ylab = "P(citation)", main = "Citation probability under Uniform(0, 12)")
mtext("With lower endpoint 0, a mean of 6 hours gives upper endpoint 12",
      side = 3, line = 0.4, col = muted, cex = 0.85)
draw_axes()
lines(hours, parking_curve[, "citation_probability"], col = blue, lwd = 3)
abline(v = 5, col = grid_color, lty = 3)
points(5, 5 / 12, pch = 19, col = accent, cex = 1.3)
text(5.35, 5 / 12, "5 hours: 41.67%", adj = 0, col = fg)

plot(hours, parking_curve[, "illegal_expected_cost"], type = "n", axes = FALSE,
     ylim = c(0, 43), xlab = "Parking duration (hours)", ylab = "Cost ($)",
     main = "Expected illegal cost versus certain legal cost")
mtext("At 5 hours: $16.67 expected illegally versus $15.00 legally",
      side = 3, line = 0.4, col = muted, cex = 0.85)
draw_axes()
lines(hours, parking_curve[, "illegal_expected_cost"], col = accent, lwd = 3)
lines(hours, parking_curve[, "legal_cost"], col = blue, lwd = 3)
abline(v = 5, col = grid_color, lty = 3)
points(c(5, 5), c(50 / 3, 15), pch = 19, col = c(accent, blue), cex = 1.2)
legend("topleft", c("Illegal: 40 * P(citation)", "Legal: 3 * hours"),
       col = c(accent, blue), lwd = 3, text.col = fg, bty = "n")
dev.off()

conditional_cdf <- function(x) {
  ifelse(x <= 0, 0, ifelse(x >= 1, 1, x * (1 - log(x))))
}

set.seed(633)
y <- runif(n)
x <- y * runif(n)
conditional_observed <- c(mean = mean(x), variance = var(x),
                          covariance = cov(x, y), correlation = cor(x, y))
conditional_theory <- c(mean = 1 / 4, variance = 7 / 144,
                        covariance = 1 / 24, correlation = sqrt(3 / 7))
conditional_se <- sd(x) / sqrt(n)
empirical_cdf <- ecdf(x)
grid <- seq(0, 1, length.out = 1001)
max_cdf_error <- max(abs(empirical_cdf(grid) - conditional_cdf(grid)))
stopifnot(abs(conditional_observed[["mean"]] - conditional_theory[["mean"]]) < 0.01,
          abs(conditional_observed[["variance"]] - conditional_theory[["variance"]]) < 0.005,
          abs(conditional_observed[["covariance"]] - conditional_theory[["covariance"]]) < 0.005,
          max_cdf_error < 0.01)

conditional_results <- data.frame(
  quantity = names(conditional_theory),
  exact = as.numeric(conditional_theory),
  simulated = as.numeric(conditional_observed)
)
cat("\nConditional uniforms: Y ~ U(0,1), X | Y=y ~ U(0,y):\n")
print(conditional_results, digits = 8, row.names = FALSE)
cat("Monte Carlo SE for E[X]:", conditional_se,
    "; maximum CDF error on grid:", max_cdf_error, "\n")
best_linear_slope <- conditional_theory[["covariance"]] / (1 / 12)
best_linear_intercept <- conditional_theory[["mean"]] - best_linear_slope / 2
prediction_mse <- conditional_theory[["variance"]] *
  (1 - conditional_theory[["correlation"]]^2)
stopifnot(all.equal(best_linear_slope, 1 / 2),
          all.equal(best_linear_intercept, 0),
          all.equal(prediction_mse, 1 / 36))

best_prize_fraction <- exp(-1)
best_prize_probability <- -best_prize_fraction * log(best_prize_fraction)
stopifnot(all.equal(best_prize_probability, exp(-1)))
cat("\nBest-prize asymptotic rejected fraction and success probability:",
    best_prize_fraction, best_prize_probability, "\n")

start_plot("conditional-uniform-check.png", height = 1000)
par(mfrow = c(2, 1), mar = c(4.5, 5, 4, 1.5))
plot(grid, conditional_cdf(grid), type = "n", axes = FALSE,
     xlab = "x", ylab = "F(x)", ylim = c(0, 1.02),
     main = "The simulated CDF follows x(1 - log(x))")
mtext(sprintf("100,000 draws; maximum grid difference = %.5f", max_cdf_error),
      side = 3, line = 0.4, col = muted, cex = 0.85)
draw_axes()
lines(grid, conditional_cdf(grid), col = blue, lwd = 3)
lines(grid, empirical_cdf(grid), col = accent, lwd = 2, lty = 2)
legend("bottomright", c("Exact CDF", "Empirical CDF"),
       col = c(blue, accent), lwd = c(3, 2), lty = c(1, 2),
       text.col = fg, bty = "n")

plot(y[1:5000], x[1:5000], pch = 16, cex = 0.45, axes = FALSE,
     col = adjustcolor(muted, alpha.f = 0.25), xlim = c(0, 1), ylim = c(0, 1),
     xlab = "Conditioning variable Y", ylab = "Outcome X",
     main = "The conditional mean is linear: E[X | Y] = Y / 2")
mtext("5,000 simulated pairs shown; lines are exact, not fitted",
      side = 3, line = 0.4, col = muted, cex = 0.85)
draw_axes()
abline(0, 1, col = muted, lwd = 2, lty = 3)
abline(0, 0.5, col = accent, lwd = 3)
legend("topleft", c("Support boundary X = Y", "Conditional mean X = Y / 2"),
       col = c(muted, accent), lwd = c(2, 3), lty = c(3, 1),
       text.col = fg, bty = "n")
dev.off()

cat("\nFigures written to", output_dir, "\n")
cat("Completed with", R.version.string, "\n")
