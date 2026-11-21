#!/usr/bin/env Rscript
# Run from the quickNet package root with the public NIRApost single_gds.rda.
# Usage: Rscript tools/validate-nira-cui.R single_gds.rda [output_dir] [bootstrap_reps]

args <- commandArgs(trailingOnly = TRUE)
if (!length(args) || length(args) > 3L) {
  stop("Usage: Rscript tools/validate-nira-cui.R single_gds.rda [output_dir] [bootstrap_reps]")
}
output <- if (length(args) >= 2L) args[[2L]] else tempfile("quicknet-nira-cui-")
bootstrap_reps <- if (length(args) == 3L) as.numeric(args[[3L]]) else 200L
if (!is.finite(bootstrap_reps) || bootstrap_reps < 2L ||
    bootstrap_reps != trunc(bootstrap_reps)) {
  stop("The verification needs at least two participant bootstrap draws.")
}
pkgload::load_all(".", quiet = TRUE)

example <- new.env(parent = emptyenv())
load(args[[1L]], envir = example)
data <- example$single_gds
nodes <- c("NA", "UW", "WTM", "TR", "RES", "IRR", "ASH")
stopifnot(identical(dim(data), c(2404L, 7L)), identical(names(data), nodes))

wang <- bootnet::estimateNetwork(
  data, default = "IsingFit", rule = "AND", tuning = 0.25, verbose = FALSE
)
fit <- quickNet(
  data, model = "ising", gamma = 0.25, AND = TRUE, pie = FALSE, DoNotPlot = TRUE
)
W <- wang$graph
thresholds <- stats::setNames(as.numeric(wang$intercepts), nodes)
stopifnot(
  isTRUE(all.equal(fit$graph, W, tolerance = 1e-12)),
  isTRUE(all.equal(fit$nodes$threshold, unname(thresholds), tolerance = 1e-12))
)

# Wang's GAD-7 example had stable moderation. Hold the fitted parameters fixed
# here to compare the numerical methods described by Wang and Cui.
exact <- suppressWarnings(NIRA(
  fit, perturbation_type = "aggravating", run_moderation = FALSE, seed = 2025L,
  bootstrap_reps = bootstrap_reps, top_n = 3L
))
state_matrix <- as.matrix(expand.grid(rep(list(0:1), length(nodes))))
state_list <- lapply(seq_len(nrow(state_matrix)), function(i) state_matrix[i, ])
scores <- rowSums(state_matrix)
delta <- 2 * stats::sd(thresholds)
theta <- lapply(seq_along(nodes), function(j) {
  shifted <- thresholds
  shifted[[j]] <- shifted[[j]] + delta
  shifted
})
theta <- c(list(thresholds), theta)
expectations <- vapply(theta, function(m) {
  probability <- IsingSampler::IsingStateProb(
    s = state_list, graph = W, thresholds = m, beta = 1, responses = c(0L, 1L)
  )
  sum(probability * scores)
}, numeric(1))

# Use the original tutorial's seed, 5000 independent chains per condition,
# and NodeIdentifyR's order of drawing the intervention conditions first.
set.seed(2025)
monte_carlo <- numeric(length(theta))
for (i in c(seq_along(nodes) + 1L, 1L)) {
  draws <- IsingSampler::IsingSampler(
    n = 5000L, graph = W, thresholds = theta[[i]], beta = 1,
    responses = c(0L, 1L), method = "MH", nIter = 100L
  )
  monte_carlo[[i]] <- mean(rowSums(draws))
}

comparison <- data.frame(
  condition = c("original", nodes),
  exact = c(exact$baseline$statistics$mean_total_score, exact$interventions$mean_total_score),
  state_probability_reference = expectations,
  wang_monte_carlo = monte_carlo
)
comparison$monte_carlo_minus_exact <- comparison$wang_monte_carlo - comparison$exact
stopifnot(
  identical(exact$settings$engine, "exact"),
  isTRUE(all.equal(comparison$exact, expectations, tolerance = 1e-12)),
  all(abs(comparison$monte_carlo_minus_exact) < 0.1),
  identical(exact$rankings$node, c("ASH", "RES", "UW", "TR", "IRR", "WTM", "NA")),
  any(grepl("10.1177/25152459261495514", exact$references, fixed = TRUE)),
  exact$stability$valid_reps > 1L
)

dir.create(output, recursive = TRUE, showWarnings = FALSE)
utils::write.csv(comparison, file.path(output, "gad7-condition-means.csv"), row.names = FALSE)
utils::write.csv(exact$rankings, file.path(output, "gad7-exact-ranks.csv"), row.names = FALSE)
utils::write.csv(exact$stability$node_summary, file.path(output, "gad7-bootstrap-ranks.csv"), row.names = FALSE)
utils::write.csv(exact$stability$effect_summary, file.path(output, "gad7-bootstrap-effects.csv"), row.names = FALSE)
utils::write.csv(exact$stability$failure_records, file.path(output, "gad7-bootstrap-failures.csv"), row.names = FALSE)
writeLines(capture.output(sessionInfo()), file.path(output, "session-info.txt"))
print(comparison, digits = 9, row.names = FALSE)
print(exact$rankings[, c("node", "directional_effect", "directional_effect_rank",
                        "top1_stability_proportion")], row.names = FALSE)
cat("Participant bootstrap:", exact$stability$valid_reps, "of",
    exact$stability$requested_reps, "successful refits\n")
cat("Output:", normalizePath(output), "\n")
