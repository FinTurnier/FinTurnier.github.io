args <- commandArgs(trailingOnly = TRUE)
data_dir <- if (length(args) >= 1) args[[1]] else "."
output_dir <- if (length(args) >= 2) args[[2]] else "assets/images/network-models"

required_packages <- c("network", "sna", "ergm")
missing_packages <- required_packages[!vapply(
  required_packages,
  requireNamespace,
  logical(1),
  quietly = TRUE
)]
if (length(missing_packages) > 0) {
  stop("Install required packages first: ", paste(missing_packages, collapse = ", "))
}

library(network)
library(sna)
library(ergm)

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

adj <- data.matrix(read.csv(
  file.path(data_dir, "gray-adj.csv"),
  row.names = 1,
  check.names = FALSE
))
attr <- read.csv(
  file.path(data_dir, "gray-attr.csv"),
  stringsAsFactors = FALSE
)

row_ids <- tolower(rownames(adj))
column_ids <- tolower(colnames(adj))
stopifnot(
  nrow(adj) == ncol(adj),
  !anyDuplicated(row_ids), !anyDuplicated(column_ids),
  setequal(row_ids, column_ids),
  all(adj %in% c(0, 1)),
  nrow(attr) == nrow(adj),
  identical(row_ids, tolower(attr$name))
)

column_order <- match(row_ids, column_ids)
cat("Adjacency row/column label mismatches:\n")
print(data.frame(Row = rownames(adj), Column = colnames(adj))[row_ids != column_ids, ],
      row.names = FALSE)
adj_name_aligned <- adj[, column_order]
adj_name_aligned <- 1L * ((adj_name_aligned == 1) | (t(adj_name_aligned) == 1))
diag(adj_name_aligned) <- 0L
name_aligned_edges <- sum(adj_name_aligned[upper.tri(adj_name_aligned)])
name_aligned_triangles <- sum(diag(adj_name_aligned %*% adj_name_aligned %*%
                                   adj_name_aligned)) / 6
stopifnot(name_aligned_edges == 46, name_aligned_triangles == 0)

# Reproduce the supplied positional analysis; either directed cell establishes a tie.
adj <- 1L * ((adj == 1) | (t(adj) == 1))
diag(adj) <- 0L

n <- nrow(adj)
edge_count <- sum(adj[upper.tri(adj)])
dyad_count <- choose(n, 2)
density <- edge_count / dyad_count
edges_theta <- log(density / (1 - density))
triangle_count <- sum(diag(adj %*% adj %*% adj)) / 6

cat("R:", R.version.string, "\n")
cat("network:", as.character(packageVersion("network")), "\n")
cat("ergm:", as.character(packageVersion("ergm")), "\n")
cat("Vertices:", n, "\n")
cat("Edges after symmetrization:", edge_count, "\n")
cat("Possible undirected dyads:", dyad_count, "\n")
cat("Density:", density, "\n")
cat("Edges-only coefficient:", edges_theta, "\n")
cat("Triangles:", triangle_count, "\n")
cat("Name-aligned sensitivity (not used for reference fits): edges =",
    name_aligned_edges, "; triangles =", name_aligned_triangles, "\n")
cat("Raw self-loop entries removed:", sum(diag(data.matrix(read.csv(
  file.path(data_dir, "gray-adj.csv"), row.names = 1, check.names = FALSE
)))), "\n")

for (field in c("sex", "race")) {
  same <- outer(attr[[field]], attr[[field]], "==")
  observed <- adj == 1 & upper.tri(adj)
  cat(
    field,
    ": same-attribute ties =", sum(observed & same),
    "; different-attribute ties =", sum(observed & !same),
    "\n"
  )
  print(table(attr[[field]]))
}

ga.net <- network(adj, directed = FALSE, loops = FALSE)
ga.net %v% "vertex.names" <- rownames(adj)
for (field in names(attr)[-1]) {
  ga.net %v% field <- attr[[field]]
}

stopifnot(
  network.size(ga.net) == n,
  network.edgecount(ga.net) == edge_count,
  abs(network.density(ga.net) - density) < 1e-12
)

set.seed(122)
fit_edges <- ergm(ga.net ~ edges)
stopifnot(abs(coef(fit_edges)[["edges"]] - edges_theta) < 1e-6)
print(summary(fit_edges))

fit_triangle <- ergm(
  ga.net ~ edges + triangle,
  control = control.ergm(seed = 122)
)
print(summary(fit_triangle))

fit_sex <- ergm(ga.net ~ edges + nodematch("sex"))
print(summary(fit_sex))

fit_race <- ergm(ga.net ~ edges + nodematch("race"))
print(summary(fit_race))

fit_race_sex <- ergm(
  ga.net ~ edges + nodematch("race") + nodematch("sex")
)
print(summary(fit_race_sex))

sex_coef <- coef(fit_sex)
sex_odds_ratio <- exp(sex_coef[["nodematch.sex"]])
p_different <- plogis(sex_coef[["edges"]])
p_same <- plogis(sex_coef[["edges"]] + sex_coef[["nodematch.sex"]])
cat("Same-sex tie odds multiplier:", sex_odds_ratio, "\n")
cat("Different-sex tie probability in the two-term model:", p_different, "\n")
cat("Same-sex tie probability in the two-term model:", p_same, "\n")

png(
  file.path(output_dir, "triangle-model-mcmc-diagnostics.png"),
  width = 1800,
  height = 1400,
  res = 200
)
mcmc.diagnostics(fit_triangle)
dev.off()

set.seed(122)
gof_sex <- gof(fit_sex)
print(gof_sex)
png(
  file.path(output_dir, "gender-model-goodness-of-fit.png"),
  width = 1800,
  height = 1400,
  res = 200
)
plot(gof_sex)
dev.off()

betweenness_scores <- betweenness(ga.net, cmode = "undirected")
labels <- rep("", n)
most_central <- order(betweenness_scores, decreasing = TRUE)[1:5]
labels[most_central] <- rownames(adj)[most_central]
node_colors <- c(F = "#E69F00", M = "#56B4E9")[attr$sex]
node_sizes <- 1 + 3 * sqrt(betweenness_scores / max(betweenness_scores))

set.seed(122)
png(
  file.path(output_dir, "gray-anatomy-betweenness.png"),
  width = 1800,
  height = 1400,
  res = 200
)
par(mar = c(1, 1, 3, 1))
plot(
  ga.net,
  mode = "fruchtermanreingold",
  vertex.col = node_colors,
  vertex.cex = node_sizes,
  vertex.border = "#26313C",
  edge.col = "#7A8793",
  label = labels,
  label.cex = 0.75,
  label.pos = 5
)
legend(
  "bottomleft",
  legend = c("Female", "Male"),
  pt.bg = c("#E69F00", "#56B4E9"),
  pch = 21,
  pt.cex = 1.5,
  bty = "n"
)
title("Grey's Anatomy contact network: recorded sex and betweenness centrality")
dev.off()

cat("Saved figures in", normalizePath(output_dir), "\n")
