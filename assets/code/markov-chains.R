args <- commandArgs(trailingOnly = TRUE)
output_dir <- if (length(args) >= 1) args[[1]] else "assets/images/markov-chains"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

validate_transition_matrix <- function(P, tolerance = 1e-10) {
  if (!is.matrix(P) || !is.numeric(P) || nrow(P) != ncol(P) || nrow(P) < 2) {
    stop("P must be a numeric square matrix with at least two states.")
  }
  if (any(!is.finite(P)) || any(P < -tolerance) || any(P > 1 + tolerance)) {
    stop("Every transition probability must be finite and between zero and one.")
  }
  if (any(abs(rowSums(P) - 1) > tolerance)) {
    stop("Each row must sum to one; rows are current states.")
  }
  invisible(P)
}

validate_distribution <- function(p, tolerance = 1e-10) {
  if (!is.numeric(p) || length(p) < 2 || any(!is.finite(p)) ||
      any(p < -tolerance) || abs(sum(p) - 1) > tolerance) {
    stop("A distribution must be finite, nonnegative, and sum to one.")
  }
  invisible(p)
}

is_irreducible <- function(P) {
  validate_transition_matrix(P)
  reachable <- P > 0
  for (step in seq_len(nrow(P))) {
    reachable <- reachable | (reachable %*% reachable > 0)
  }
  all(reachable)
}

matrix_power <- function(P, n) {
  validate_transition_matrix(P)
  if (length(n) != 1 || !is.finite(n) || n < 0 || n != floor(n)) {
    stop("n must be one nonnegative integer.")
  }
  result <- diag(nrow(P))
  factor <- P
  while (n > 0) {
    if (n %% 2 == 1) {
      result <- result %*% factor
    }
    n <- n %/% 2
    if (n > 0) {
      factor <- factor %*% factor
    }
  }
  dimnames(result) <- dimnames(P)
  result
}

propagate <- function(mu, P, steps = 1) {
  validate_distribution(mu)
  if (length(mu) != nrow(P)) {
    stop("The initial distribution and transition matrix must use the same states.")
  }
  answer <- as.numeric(mu %*% matrix_power(P, steps))
  names(answer) <- colnames(P)
  answer
}

stationary_distribution <- function(P) {
  validate_transition_matrix(P)
  if (!is_irreducible(P)) {
    stop("This solver requires an irreducible chain so the stationary distribution is unique.")
  }
  n <- nrow(P)
  A <- rbind(t(P) - diag(n), rep(1, n))
  b <- c(rep(0, n), 1)
  pi <- as.numeric(qr.solve(A, b))
  if (any(!is.finite(pi)) || any(pi < -1e-8)) {
    stop("The stationary solve did not produce a probability distribution.")
  }
  pi <- pmax(pi, 0)
  pi <- pi / sum(pi)
  names(pi) <- colnames(P)
  if (max(abs(pi %*% P - as.numeric(pi))) > 1e-8) {
    stop("The stationary balance check failed.")
  }
  pi
}

entropy_bits <- function(p) {
  validate_distribution(p)
  positive <- p > 0
  -sum(p[positive] * log2(p[positive]))
}

entropy_rate_bits <- function(P, pi = stationary_distribution(P)) {
  validate_transition_matrix(P)
  validate_distribution(pi)
  if (length(pi) != nrow(P) || max(abs(pi %*% P - pi)) > 1e-8) {
    stop("pi must be a stationary distribution for P.")
  }
  sum(pi * vapply(seq_len(nrow(P)), function(i) entropy_bits(P[i, ]), numeric(1)))
}

cat("R:", R.version.string, "\n")
cat("Extra R packages required: none\n")

parties <- c("D", "R", "L")
voting_counts <- matrix(
  c(43, 20, 24,
    18, 56, 21,
    25, 19, 11),
  nrow = 3,
  byrow = TRUE,
  dimnames = list(parties, parties)
)
voting_P <- voting_counts / rowSums(voting_counts)
validate_transition_matrix(voting_P)
stopifnot(
  sum(voting_counts) == 237,
  identical(as.numeric(rowSums(voting_counts)), c(87, 95, 55))
)

voting_initial <- c(D = 0.55, R = 0.40, L = 0.05)
voting_next <- propagate(voting_initial, voting_P, 1)
voting_two <- propagate(voting_initial, voting_P, 2)
voting_pi <- stationary_distribution(voting_P)

stopifnot(
  max(abs(matrix_power(voting_P, 2) - voting_P %*% voting_P)) < 1e-12,
  max(abs(matrix_power(voting_P, 5) -
            matrix_power(voting_P, 2) %*% matrix_power(voting_P, 3))) < 1e-12,
  max(abs(voting_two - voting_next %*% voting_P)) < 1e-12,
  abs(sum(voting_pi) - 1) < 1e-12,
  max(abs(voting_pi %*% voting_P - voting_pi)) < 1e-10
)

voting_steps <- 0:30
voting_path <- matrix(NA_real_, nrow = length(voting_steps), ncol = 3,
                      dimnames = list(NULL, parties))
voting_path[1, ] <- voting_initial
for (i in seq_along(voting_steps)[-1]) {
  voting_path[i, ] <- voting_path[i - 1, ] %*% voting_P
}
voting_tv <- 0.5 * rowSums(abs(sweep(voting_path, 2, voting_pi, "-")))

cat("\nVoting transition counts (rows: current; columns: next):\n")
print(voting_counts)
cat("\nVoting transition probabilities:\n")
print(round(voting_P, 7))
cat("\nExpected party shares after one and two elections:\n")
print(round(rbind(initial = voting_initial, one = voting_next, two = voting_two), 7))
cat("\nExpected party counts among 1000 voters:\n")
print(round(1000 * rbind(one = voting_next, two = voting_two), 4))
cat("\nVoting stationary distribution:\n")
print(round(voting_pi, 7))
cat("Voting stationary entropy (bits):", entropy_bits(voting_pi), "\n")
cat("Voting stationary entropy rate (bits/step):", entropy_rate_bits(voting_P, voting_pi), "\n")
cat("Total variation from stationary at step 30:", voting_tv[31], "\n")

moods <- c("cheerful", "so-so", "gloomy")
mood_P <- matrix(
  c(0.7, 0.2, 0.1,
    0.4, 0.3, 0.3,
    0.2, 0.4, 0.4),
  nrow = 3,
  byrow = TRUE,
  dimnames = list(moods, moods)
)
mood_pi <- stationary_distribution(mood_P)
mood_initial <- c(1, 0, 0)
names(mood_initial) <- moods
mood_steps <- 0:25
mood_path <- matrix(NA_real_, nrow = length(mood_steps), ncol = 3,
                    dimnames = list(NULL, moods))
mood_path[1, ] <- mood_initial
for (i in seq_along(mood_steps)[-1]) {
  mood_path[i, ] <- mood_path[i - 1, ] %*% mood_P
}

stopifnot(
  abs(mood_pi[["cheerful"]] - 0.5084745763) < 1e-9,
  max(abs(mood_path[11, ] - propagate(mood_initial, mood_P, 10))) < 1e-12
)

set.seed(631)
simulated_days <- 100000
simulated_states <- integer(simulated_days)
simulated_states[1] <- 1
for (i in seq_len(simulated_days - 1)) {
  simulated_states[i + 1] <- sample.int(3, 1, prob = mood_P[simulated_states[i], ])
}
simulated_mood <- tabulate(simulated_states, nbins = 3) / simulated_days
names(simulated_mood) <- moods

cat("\nMood stationary distribution:\n")
print(round(mood_pi, 7))
cat("Mood stationary entropy (bits):", entropy_bits(mood_pi), "\n")
cat("Mood stationary entropy rate (bits/step):", entropy_rate_bits(mood_P, mood_pi), "\n")
cat("Mood proportions in one seeded 100000-day path:\n")
print(round(simulated_mood, 7))
cat("Absolute simulation minus stationary proportions:\n")
print(round(abs(simulated_mood - mood_pi), 7))

periodic_P <- matrix(c(0, 1, 1, 0), nrow = 2, byrow = TRUE,
                     dimnames = list(c("A", "B"), c("A", "B")))
periodic_pi <- stationary_distribution(periodic_P)
stopifnot(
  is_irreducible(periodic_P),
  max(abs(periodic_pi - c(0.5, 0.5))) < 1e-12,
  max(abs(propagate(c(1, 0), periodic_P, 2) - c(1, 0))) < 1e-12,
  is_irreducible(voting_P),
  is_irreducible(mood_P),
  !is_irreducible(diag(2))
)
cat("\nPeriodic two-state chain: stationary = (0.5, 0.5), but a certain start in A does not converge to it.\n")

poisson_rate <- 2
no_delivery_probability <- dpois(0, lambda = poisson_rate * 3)
expected_deliveries_1_to_5 <- poisson_rate * 4
expected_seventh_wait <- 7 / poisson_rate
stopifnot(
  abs(no_delivery_probability - exp(-6)) < 1e-14,
  expected_deliveries_1_to_5 == 8,
  expected_seventh_wait == 3.5
)

ross_probabilities <- c(1 / 2, 1 / 4, 1 / 8, 1 / 8)
ross_code_lengths <- c(1, 2, 3, 3)
ross_entropy <- entropy_bits(ross_probabilities)
ross_expected_code_length <- sum(ross_probabilities * ross_code_lengths)
channel_error <- 0.2
majority_error <- channel_error^3 + 3 * channel_error^2 * (1 - channel_error)
stopifnot(
  ross_entropy == 1.75,
  ross_expected_code_length == 1.75,
  abs(majority_error - 0.104) < 1e-12
)

cat("\nPoisson delivery example:\n")
cat("P(no deliveries in three hours):", no_delivery_probability, "\n")
cat("Expected deliveries from 1pm to 5pm:", expected_deliveries_1_to_5, "\n")
cat("Expected wait after 1pm for the seventh delivery (hours):", expected_seventh_wait, "\n")
cat("\nRoss prefix-code entropy:", ross_entropy, "bits\n")
cat("Expected prefix-code length:", ross_expected_code_length, "bits\n")
cat("Three-repetition majority-decoding error at p=0.2:", majority_error, "\n")

party_labels <- c(D = "Democratic", R = "Republican", L = "Libertarian")
state_colors <- c(D = "#0072B2", R = "#D55E00", L = "#009E73")
mood_colors <- c(cheerful = "#0072B2", `so-so` = "#E69F00", gloomy = "#CC79A7")

plot_transition_diagram <- function(P, counts = NULL, state_labels = colnames(P),
                                    main = "Transition diagram") {
  validate_transition_matrix(P)
  if (nrow(P) != 3) stop("This layout expects three states.")
  if (is.null(state_labels)) state_labels <- as.character(seq_len(nrow(P)))
  if (!is.null(counts)) stopifnot(identical(dim(counts), dim(P)))

  angles <- pi / 2 - 2 * pi * (0:2) / 3
  positions <- cbind(cos(angles), sin(angles))
  edge_colors <- c("#0072B2", "#D55E00", "#009E73")
  node_fills <- c("#DCEEF8", "#FCE4D6", "#DDF1E8")
  node_radius <- 0.30

  par(mar = c(1, 1, 4.5, 1))
  plot(NA, xlim = c(-2, 2), ylim = c(-1.75, 2), asp = 1,
       axes = FALSE, xlab = "", ylab = "")

  draw_arrow <- function(x, y, color, width) {
    lines(x, y, col = color, lwd = width)
    n <- length(x)
    arrows(x[n - 1], y[n - 1], x[n], y[n], col = color, lwd = width,
           length = 0.08, angle = 22)
  }

  edge_label <- function(x, y, label, color) {
    width <- strwidth(label, cex = 0.78) * 1.08
    height <- strheight(label, cex = 0.78) * 1.35
    rect(x - width / 2, y - height / 2, x + width / 2, y + height / 2,
         col = "#FFFFFFE6", border = NA)
    text(x, y, label, cex = 0.78, font = 2, col = color)
  }

  for (i in 1:3) {
    for (j in 1:3) {
      probability <- P[i, j]
      label <- sprintf("%.3f", probability)
      if (!is.null(counts)) label <- paste0(label, " (", counts[i, j], ")")
      color <- edge_colors[i]
      width <- 1.2 + 3 * probability

      if (i == j) {
        radial <- positions[i, ] / sqrt(sum(positions[i, ]^2))
        center <- positions[i, ] + 0.48 * radial
        theta <- seq(0, 2 * pi, length.out = 100)
        x <- center[1] + 0.25 * cos(theta)
        y <- center[2] + 0.20 * sin(theta)
        draw_arrow(x, y, color, width)
        label_position <- center + 0.31 * radial
        edge_label(label_position[1], label_position[2], label, color)
      } else {
        start_center <- positions[i, ]
        end_center <- positions[j, ]
        direction <- end_center - start_center
        direction <- direction / sqrt(sum(direction^2))
        perpendicular <- c(-direction[2], direction[1])
        start <- start_center + node_radius * direction
        end <- end_center - node_radius * direction
        control <- (start + end) / 2 + 0.30 * perpendicular
        t <- seq(0, 1, length.out = 100)
        curve <- (1 - t)^2 %o% start + 2 * ((1 - t) * t) %o% control + t^2 %o% end
        draw_arrow(curve[, 1], curve[, 2], color, width)
        label_position <- 0.25 * start + 0.5 * control + 0.25 * end +
          0.08 * perpendicular
        edge_label(label_position[1], label_position[2], label, color)
      }
    }
  }

  symbols(positions[, 1], positions[, 2], circles = rep(node_radius, 3),
          inches = FALSE, add = TRUE, bg = node_fills, fg = edge_colors, lwd = 2)
  text(positions[, 1], positions[, 2], state_labels, cex = 0.82, font = 2)
  title(main, line = 2.2)
  subtitle <- "Arrows point from current to next state; labels show conditional probability"
  if (!is.null(counts)) subtitle <- paste0(subtitle, " (observed count)")
  mtext(subtitle, side = 3, line = 0.65, cex = 0.85)
  mtext("Arrow width increases with probability", side = 1, line = -0.2, cex = 0.8)
}

png(file.path(output_dir, "voting-transition-matrix.png"),
    width = 1800, height = 1400, res = 200)
par(mar = c(5, 8, 5, 1))
plot(NA, xlim = c(0.5, 3.5), ylim = c(3.5, 0.5), asp = 1,
     axes = FALSE, xlab = "Next outcome", ylab = "")
axis(1, at = 1:3, labels = party_labels)
axis(2, at = 1:3, labels = party_labels, las = 1)
mtext("Current outcome", side = 2, line = 5.5)
heat_colors <- colorRampPalette(c("#F4F6F8", "#8CD2EE", "#0072B2"))(100)
for (row in 1:3) {
  for (column in 1:3) {
    probability <- voting_P[row, column]
    rect(column - 0.5, row - 0.5, column + 0.5, row + 0.5,
         col = heat_colors[1 + floor(99 * probability)], border = "#FFFFFF", lwd = 2)
    text(column, row,
         labels = sprintf("%.3f\n(%d)", probability, voting_counts[row, column]),
         col = if (probability > 0.5) "#FFFFFF" else "#17212B", cex = 1.05, font = 2)
  }
}
title("Observed consecutive-election transitions", line = 2.5)
mtext("Cell labels: estimated transition probability (observed count); 237 transitions total",
      side = 3, line = 0.7, cex = 0.85)
dev.off()

png(file.path(output_dir, "voting-transition-diagram.png"),
    width = 1800, height = 1400, res = 200)
plot_transition_diagram(
  voting_P,
  counts = voting_counts,
  state_labels = party_labels,
  main = "Voting transitions between consecutive elections"
)
dev.off()

png(file.path(output_dir, "voting-convergence.png"),
    width = 1800, height = 1400, res = 200)
par(mfrow = c(2, 1), mar = c(4, 4.5, 3, 1), oma = c(0, 0, 1, 0))
matplot(voting_steps, voting_path, type = "l", lty = 1, lwd = 2.5,
        col = state_colors, ylim = c(0, 0.65),
        xlab = "Elections after the initial distribution", ylab = "Party share")
for (j in 1:3) {
  abline(h = voting_pi[j], col = state_colors[j], lty = 3, lwd = 1.5)
}
legend("topright", legend = party_labels, col = state_colors, lty = 1, lwd = 2.5, bty = "n")
title("Distributions approach the stationary shares")
mtext("Dotted horizontal lines mark stationary shares", side = 3, line = 0.2, cex = 0.8)
plot(voting_steps, voting_tv, type = "l", lwd = 2.5, col = "#0072B2",
     xlab = "Elections after the initial distribution", ylab = "Total variation distance")
title("Distance to the stationary distribution decreases")
mtext("Smaller values mean the current and stationary distributions are closer",
      side = 3, line = 0.2, cex = 0.8)
mtext("Propagation uses the row-vector update mu[n+1] = mu[n] P",
      outer = TRUE, side = 3, line = -0.3, cex = 0.9)
dev.off()

png(file.path(output_dir, "mood-stationary-distribution.png"),
    width = 1800, height = 1400, res = 200)
par(mfrow = c(2, 1), mar = c(4, 4.5, 3, 1), oma = c(0, 0, 1, 0))
matplot(mood_steps, mood_path, type = "l", lty = 1, lwd = 2.5,
        col = mood_colors, ylim = c(0, 1),
        xlab = "Days after a cheerful start", ylab = "Probability")
legend("right", legend = moods, col = mood_colors, lty = 1, lwd = 2.5, bty = "n")
title("Mood probabilities after a cheerful start")
bars <- barplot(mood_pi, names.arg = moods, col = mood_colors, border = NA,
                ylim = c(0, 0.65), ylab = "Stationary proportion")
text(bars, mood_pi + 0.035, labels = sprintf("%.4f", mood_pi), font = 2)
title("Long-run stationary proportions")
mtext("Bar areas and labels encode the same proportions; no icon font is required",
      side = 3, line = 0.2, cex = 0.8)
mtext("A stationary distribution describes long-run behavior, not a mood on every day",
      outer = TRUE, side = 3, line = -0.3, cex = 0.9)
dev.off()

png(file.path(output_dir, "poisson-and-entropy.png"),
    width = 1800, height = 1400, res = 200)
par(mfrow = c(2, 1), mar = c(4, 4.5, 3, 1), oma = c(0, 0, 1, 0))
poisson_x <- 0:16
poisson_y <- dpois(poisson_x, lambda = 6)
plot(poisson_x, poisson_y, type = "h", lwd = 5, col = "#0072B2",
     xlab = "Deliveries in a three-hour interval", ylab = "Probability",
     ylim = c(0, max(poisson_y) * 1.18))
points(poisson_x, poisson_y, pch = 19, col = "#0072B2")
abline(v = 6, lty = 3, col = "#D55E00", lwd = 2)
title("Poisson count distribution with mean 6")
mtext("A zero-count bar has height exp(-6) = 0.002479", side = 3, line = 0.2, cex = 0.85)

p_grid <- seq(0, 1, length.out = 1001)
h_grid <- numeric(length(p_grid))
interior <- p_grid > 0 & p_grid < 1
h_grid[interior] <- -p_grid[interior] * log2(p_grid[interior]) -
  (1 - p_grid[interior]) * log2(1 - p_grid[interior])
plot(p_grid, h_grid, type = "l", lwd = 3, col = "#0072B2",
     xlab = "Probability of one binary outcome", ylab = "Entropy (bits)")
points(0.2, entropy_bits(c(0.8, 0.2)), pch = 19, col = "#D55E00", cex = 1.3)
text(0.2, entropy_bits(c(0.8, 0.2)) + 0.07,
     labels = "p = 0.2: 0.7219 bits", col = "#D55E00")
title("Binary entropy is largest at equal probabilities")
mtext("Certain outcomes have zero entropy; a fair binary outcome has one bit",
      side = 3, line = 0.2, cex = 0.85)
mtext("Poisson counts and entropy quantify different kinds of uncertainty",
      outer = TRUE, side = 3, line = -0.3, cex = 0.9)
dev.off()

cat("\nSaved five figures in", normalizePath(output_dir), "\n")
cat("All deterministic checks passed.\n")
