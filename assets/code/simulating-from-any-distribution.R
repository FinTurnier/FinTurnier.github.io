# Reproduce the figures and numerical results for the simulation lesson.
# From portfolio-project/, run: Rscript assets/code/simulating-from-any-distribution.R
# Uses base R only. The target directory is created if necessary.

output_dir <- file.path("assets", "images", "simulation")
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

shade_between <- function(x, upper, lower, color) {
  polygon(c(x, rev(x)), c(upper, rev(lower)), col = color, border = NA)
}

trapz <- function(x, y) {
  sum((y[-1] + y[-length(y)]) / 2 * diff(x))
}

curve_area_error <- function(sim, f_true, from, to, n_grid = 2000) {
  x <- seq(from, to, length.out = n_grid)
  kde <- density(sim)
  y_sim <- approx(kde$x, kde$y, xout = x, rule = 2)$y
  y_true <- f_true(x)
  list(error = trapz(x, abs(y_sim - y_true)), x = x,
       y_sim = y_sim, y_true = y_true)
}

# This is the compact sampling loop shown in the lesson. Density validation
# and an analytical envelope proof are prerequisites, not replaced by a grid.
accept_reject <- function(f, g, rg, c, n = 10000) {
  stopifnot(is.function(f), is.function(g), is.function(rg),
            is.finite(c), c >= 1, n > 0)
  x <- numeric(0)
  attempts <- 0L
  accepted <- 0L
  while (length(x) < n) {
    y <- rg(n)
    probability <- f(y) / (c * g(y))
    if (any(!is.finite(probability)) ||
        any(probability < 0 | probability > 1)) {
      stop("Envelope or support check failed at a proposed value.")
    }
    keep <- runif(n) <= probability
    attempts <- attempts + n
    accepted <- accepted + sum(keep)
    x <- c(x, y[keep])
  }
  list(x = x[seq_len(n)], acceptance_rate = accepted / attempts)
}

# Inverse CDF for g(x) = 2x on (0, 1).
start_plot("inverse-cdf-transformation.png")
x <- seq(0, 1, length.out = 501)
plot(x, x^2, type = "n", axes = FALSE, ylim = c(0, 1.04),
     xlab = "Candidate x", ylab = "G(x)",
     main = "Inverse CDF: turn uniform levels into draws from g(x) = 2x")
mtext("G(x) = x^2, so G^-1(U) = sqrt(U)", side = 3, line = 0.5,
      col = muted, cex = 0.9)
draw_axes()
lines(x, x^2, col = blue, lwd = 3)
u <- c(0.2, 0.5, 0.8)
for (level in u) {
  candidate <- sqrt(level)
  arrows(0, level, candidate, level, length = 0.07, col = accent, lwd = 1.5)
  arrows(candidate, level, candidate, 0, length = 0.07, col = accent, lwd = 1.5)
  points(candidate, level, pch = 19, col = fg)
  text(0.025, level + 0.045, sprintf("U = %.1f", level), adj = 0,
       col = accent, cex = 0.9)
  text(candidate, -0.075, sprintf("%.3f", candidate), col = accent,
       cex = 0.85, xpd = NA)
}
legend("bottomleft", c("G(x) = x^2", "U mapped to sqrt(U)"),
       col = c(blue, accent), lwd = c(3, 1.5), lty = c(1, 1),
       text.col = fg, bty = "n")
dev.off()

# Standard normal through a half-normal target and Exp(1) proposal.
f_normal <- function(x) sqrt(2 / pi) * exp(-x^2 / 2)
g_normal <- function(x) exp(-x)
rg_normal <- function(n) -log(runif(n))
c_normal <- sqrt(2 * exp(1) / pi)
stopifnot(abs(integrate(f_normal, 0, Inf)$value - 1) < 1e-8,
          abs(f_normal(1) / g_normal(1) - c_normal) < 1e-12)
set.seed(631)
n <- 100000
normal_positive <- accept_reject(f_normal, g_normal, rg_normal, c_normal, n)
normal_sample <- normal_positive$x * sample(c(-1, 1), n, replace = TRUE)
normal_error <- curve_area_error(normal_sample, dnorm, -4, 4)

start_plot("half-normal-rejection-envelope.png")
x <- seq(0, 5, length.out = 1001)
f <- f_normal(x)
envelope <- c_normal * g_normal(x)
plot(x, f, type = "n", axes = FALSE, ylim = c(0, 1.5),
     xlab = "x", ylab = "Density",
     main = "Half-normal target with an Exp(1) proposal")
mtext("c = sqrt(2e/pi) = 1.315489; expected acceptance = 1/c = 0.760",
      side = 3, line = 0.5, col = muted, cex = 0.9)
draw_axes()
shade_between(x, envelope, f, adjustcolor(accent, alpha.f = 0.12))
shade_between(x, f, rep(0, length(x)), adjustcolor(blue, alpha.f = 0.10))
lines(x, envelope, col = accent, lwd = 3)
lines(x, f, col = blue, lwd = 3)
lines(x, g_normal(x), col = muted, lwd = 2, lty = 2)
abline(v = 1, col = grid_color, lty = 3)
points(1, f_normal(1), pch = 19, col = fg)
text(1.15, 0.65, "x = 1: f = c*g", adj = 0, col = fg, cex = 0.85)
legend("topright", c("Target f(x)", "Envelope c*g(x)", "Unscaled g(x)"),
       col = c(blue, accent, muted), lwd = c(3, 3, 2), lty = c(1, 1, 2),
       text.col = fg, bty = "n")
dev.off()

# Beta(3, 3), using g(x) = 2x and its inverse-CDF sampler sqrt(U).
f_beta33 <- function(x) 30 * x^2 * (1 - x)^2
g_beta33 <- function(x) 2 * x
rg_beta33 <- function(n) sqrt(runif(n))
c_beta33 <- 20 / 9
stopifnot(abs(integrate(f_beta33, 0, 1)$value - 1) < 1e-8,
          abs(f_beta33(0.5) - 1.875) < 1e-12,
          abs(f_beta33(1 / 3) / g_beta33(1 / 3) - c_beta33) < 1e-12)
set.seed(631)
beta33 <- accept_reject(f_beta33, g_beta33, rg_beta33, c_beta33, n)
stopifnot(all(beta33$x > 0 & beta33$x < 1),
          abs(mean(beta33$x) - 0.5) < 0.01,
          abs(sd(beta33$x) - sqrt(1 / 28)) < 0.005)
beta33_error <- curve_area_error(beta33$x, function(x) dbeta(x, 3, 3), 0, 1)

start_plot("beta-33-rejection-envelope.png")
x <- seq(0, 1, length.out = 1001)
f <- f_beta33(x)
envelope <- c_beta33 * g_beta33(x)
plot(x, f, type = "n", axes = FALSE, ylim = c(0, 4.7),
     xlab = "x", ylab = "Density",
     main = "Beta(3, 3) target with proposal g(x) = 2x")
mtext("c = 20/9 at x = 1/3; expected acceptance = 9/20 = 0.45",
      side = 3, line = 0.5, col = muted, cex = 0.9)
draw_axes()
shade_between(x, envelope, f, adjustcolor(accent, alpha.f = 0.12))
shade_between(x, f, rep(0, length(x)), adjustcolor(blue, alpha.f = 0.10))
lines(x, envelope, col = accent, lwd = 3)
lines(x, f, col = blue, lwd = 3)
lines(x, g_beta33(x), col = muted, lwd = 2, lty = 2)
points(1 / 3, f_beta33(1 / 3), pch = 19, col = fg)
text(0.38, 0.65, "Largest f/g at x = 1/3", adj = 0, col = fg, cex = 0.85)
legend("topleft", c("Target f(x)", "Envelope c*g(x)", "Unscaled g(x)"),
       col = c(blue, accent, muted), lwd = c(3, 3, 2), lty = c(1, 1, 2),
       text.col = fg, bty = "n")
dev.off()

start_plot("beta-33-simulation-check.png", height = 1100)
par(mfrow = c(2, 1), mar = c(4.5, 5, 4, 1.5))
h <- hist(beta33$x, breaks = 60, plot = FALSE)
hist(beta33$x, probability = TRUE, breaks = 60,
     col = adjustcolor(accent, alpha.f = 0.75), border = bg,
     xlim = c(0, 1), ylim = c(0, max(h$density, dbeta(0.5, 3, 3)) * 1.22),
     axes = FALSE, xlab = "x", ylab = "Density", main = "")
draw_axes()
x <- seq(0, 1, length.out = 501)
lines(x, dbeta(x, 3, 3), col = blue, lwd = 3)
title("100,000 accepted Beta(3, 3) draws", line = 1.8)
mtext(sprintf("Sample mean = %.6f; sample SD = %.6f; acceptance = %.4f",
              mean(beta33$x), sd(beta33$x), beta33$acceptance_rate),
      side = 3, line = 0.35, col = muted, cex = 0.85)
legend("topright", c("Simulated histogram", "Beta(3, 3) density"),
       fill = c(adjustcolor(accent, alpha.f = 0.75), NA),
       border = c(bg, NA), col = c(NA, blue), lty = c(NA, 1),
       lwd = c(NA, 3), text.col = fg, bty = "n")

plot(beta33_error$x, beta33_error$y_sim, type = "n", axes = FALSE,
     ylim = c(0, 2.3), xlab = "x", ylab = "Density", main = "")
draw_axes()
shade_between(beta33_error$x, beta33_error$y_sim, beta33_error$y_true,
              adjustcolor(muted, alpha.f = 0.18))
lines(beta33_error$x, beta33_error$y_sim, col = accent, lwd = 2.5)
lines(beta33_error$x, beta33_error$y_true, col = blue, lwd = 2.5, lty = 2)
title("Kernel density estimate against the true density", line = 1.8)
mtext(sprintf("Area between curves on [0, 1] = %.6f (0 is a perfect match)",
              beta33_error$error),
      side = 3, line = 0.35, col = muted, cex = 0.85)
legend("topright", c("Simulated KDE", "True density"),
       col = c(accent, blue), lwd = 2.5, lty = c(1, 2),
       text.col = fg, bty = "n")
dev.off()

# The general beta example uses a uniform proposal, with c = f(mode).
a <- 2
b <- 4
mode <- (a - 1) / (a + b - 2)
c_beta24 <- dbeta(mode, a, b)
set.seed(631)
beta24 <- accept_reject(function(x) dbeta(x, a, b),
                        function(x) rep(1, length(x)), runif, c_beta24, n)
beta24_error <- curve_area_error(beta24$x, function(x) dbeta(x, a, b), 0, 1)

results <- data.frame(
  example = c("Normal (half-normal proposal step)", "Beta(3, 3)", "Beta(2, 4)"),
  acceptance = c(normal_positive$acceptance_rate, beta33$acceptance_rate,
                 beta24$acceptance_rate),
  theoretical_acceptance = c(1 / c_normal, 1 / c_beta33, 1 / c_beta24),
  mean = c(mean(normal_sample), mean(beta33$x), mean(beta24$x)),
  theoretical_mean = c(0, 0.5, a / (a + b)),
  sd = c(sd(normal_sample), sd(beta33$x), sd(beta24$x)),
  theoretical_sd = c(1, sqrt(1 / 28), sqrt(a * b / ((a + b)^2 * (a + b + 1)))),
  area_error = c(normal_error$error, beta33_error$error, beta24_error$error)
)
cat("\nSampler checks (n = 100,000; seed = 631):\n")
print(results, digits = 7, row.names = FALSE)

# Monte Carlo pi: the same three estimators and seed as the reviewed notebook.
mc_pi <- function(n) {
  xs <- runif(n, min = -0.5, max = 0.5)
  ys <- runif(n, min = -0.5, max = 0.5)
  4 * mean(xs^2 + ys^2 <= 0.5^2)
}

mc_pi_conditional <- function(n) {
  u <- runif(n)
  4 * mean(sqrt(1 - u^2))
}

mc_pi_antithetic <- function(n) {
  u <- runif(n / 2)
  4 * mean((sqrt(1 - u^2) + sqrt(1 - (1 - u)^2)) / 2)
}

set.seed(631)
reps <- 100
naive <- replicate(reps, mc_pi(n))
conditional <- replicate(reps, mc_pi_conditional(n))
antithetic <- replicate(reps, mc_pi_antithetic(n))
h <- function(u) sqrt(1 - u^2)
var_h <- 2 / 3 - (pi / 4)^2
cov_h <- integrate(function(u) h(u) * h(1 - u), 0, 1)$value - (pi / 4)^2
comparison <- data.frame(
  method = c("Hit-or-miss", "Conditional expectation", "Antithetic variables"),
  estimate = c(mean(naive), mean(conditional), mean(antithetic)),
  sd_per_run = c(sd(naive), sd(conditional), sd(antithetic)),
  theory_sd_per_run = c(sqrt((4 * pi - pi^2) / n),
                        sqrt((32 / 3 - pi^2) / n),
                        sqrt(16 * (var_h + cov_h) / n))
)
cat("\nMonte Carlo pi comparison (100 runs, n = 100,000; seed = 631):\n")
print(comparison, digits = 8, row.names = FALSE)
cat("Points for one naive standard error of 5e-8:",
    format((4 * pi - pi^2) / (5e-8)^2, scientific = TRUE), "\n")

# A separate running path illustrates convergence and ordinary fluctuation.
set.seed(631)
N <- 1000000
xs <- runif(N, min = -0.5, max = 0.5)
ys <- runif(N, min = -0.5, max = 0.5)
inside <- as.numeric(xs^2 + ys^2 <= 0.5^2)
running <- 4 * cumsum(inside) / seq_len(N)
idx <- unique(round(10^seq(2, log10(N), length.out = 2000)))
band <- 2 * sqrt((4 * pi - pi^2) / idx)

start_plot("monte-carlo-pi-variance-reduction.png", height = 1100)
par(mfrow = c(2, 1), mar = c(5, 5, 5, 2))
estimates <- list(naive, conditional, antithetic)
colors <- c(muted, blue, accent)
plot(NA, xlim = c(0.5, 3.5), ylim = range(c(naive, conditional, antithetic, pi)),
     axes = FALSE, xlab = "", ylab = "Estimate of pi",
     main = "Variance reduction at equal evaluation cost")
mtext("Each point is one of 100 independent runs with n = 100,000",
      side = 3, line = 0.5, col = muted, cex = 0.9)
abline(h = axTicks(2), col = grid_color, lty = "dotted")
axis(1, at = 1:3, labels = c("Hit-or-miss", "Conditional", "Antithetic"),
     col = grid_color, col.ticks = muted, col.axis = muted)
axis(2, col = grid_color, col.ticks = muted, col.axis = muted, las = 1)
box(col = grid_color)
for (i in seq_along(estimates)) {
  points(jitter(rep(i, reps), amount = 0.15), estimates[[i]],
         pch = 16, cex = 0.75, col = adjustcolor(colors[i], alpha.f = 0.65))
  segments(i - 0.2, mean(estimates[[i]]), i + 0.2, mean(estimates[[i]]),
           col = fg, lwd = 2)
}
abline(h = pi, col = fg, lty = 2)
legend("topright", c("Run estimate", "Mean of 100 runs", "True pi"),
       col = c(blue, fg, fg), lwd = c(NA, 2, 1), lty = c(NA, 1, 2),
       pch = c(16, NA, NA), text.col = fg, bty = "n")

plot(idx, running[idx], type = "n", log = "x", axes = FALSE,
     ylim = range(running[idx], pi - band, pi + band),
     xlab = "Number of points n (log scale)", ylab = "Running estimate of pi",
     main = "A single hit-or-miss path still fluctuates")
mtext("Dashed band: pi +/- 2 standard errors, not a hard boundary",
      side = 3, line = 0.5, col = muted, cex = 0.9)
draw_axes()
lines(idx, pi + band, col = muted, lty = 2, lwd = 2)
lines(idx, pi - band, col = muted, lty = 2, lwd = 2)
abline(h = pi, col = blue, lwd = 2)
lines(idx, running[idx], col = accent, lwd = 2)
legend("topright", c("Running estimate", "True pi", "pi +/- 2 standard errors"),
       col = c(accent, blue, muted), lwd = 2, lty = c(1, 1, 2),
       text.col = fg, bty = "n")
dev.off()
cat("Final running estimate at n = 1,000,000:", running[N],
    "; absolute error:", abs(running[N] - pi), "\n")
cat("Figures written to", output_dir, "\n")
