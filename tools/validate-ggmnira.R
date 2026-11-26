#!/usr/bin/env Rscript
# Run from the quickNet package root with a checkout of ywu6888/GGMNIRA.
# Usage: Rscript tools/validate-ggmnira.R /path/to/pinned/GGMNIRA

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) {
  stop("Supply a checkout of ywu6888/GGMNIRA at 9b3583a2e0f7af0422ea9291fd7060e2749264cb.")
}
upstream_dir <- normalizePath(args[[1L]], mustWork = TRUE)
upstream_commit <- "9b3583a2e0f7af0422ea9291fd7060e2749264cb"
checkout_commit <- system2("git", c("-C", shQuote(upstream_dir), "rev-parse", "HEAD"),
  stdout = TRUE)
stopifnot(identical(checkout_commit, upstream_commit))
pkgload::load_all(".", quiet = TRUE)

oracle <- new.env(parent = globalenv())
sys.source(file.path(upstream_dir, "R", "GGM_NIRA.R"), envir = oracle)
load(file.path(upstream_dir, "data", "RIdata.rda"), envir = oracle)
data <- oracle$RIdata
stopifnot(identical(dim(data), c(745L, 8L)))
nodes <- names(data)
types <- substr(nodes, 1L, 2L)
modules <- split(nodes, types)
compare_kl <- function(actual, expected, actual_keys, expected_keys, check_exact = TRUE) {
  stopifnot(!anyDuplicated(actual_keys), !anyDuplicated(expected_keys),
    setequal(actual_keys, expected_keys))
  expected <- expected[match(actual_keys, expected_keys)]
  if (check_exact) stopifnot(isTRUE(all.equal(actual, expected, tolerance = 1e-10)))
  max(abs(actual - expected))
}

compare_results <- function(actual, reference, check_exact = TRUE) {
  joint <- reference$node_level_full_network
  marginal <- reference$target_construct_marginal
  construct <- reference$construct_level_joint_network
  c(
    node_joint = compare_kl(actual$node_joint$KL, joint$KL,
      actual$node_joint$target, joint$manipulated_node, check_exact),
    cross_marginal = compare_kl(actual$cross_marginal$KL, marginal$KL,
      paste(actual$cross_marginal$target, actual$cross_marginal$target_construct),
      paste(marginal$manipulated_node, marginal$target_construct), check_exact),
    construct_joint = compare_kl(actual$construct_joint$KL, construct$KL,
      actual$construct_joint$target, construct$manipulated_construct, check_exact)
  )
}

symmetrized_theta <- function(reference_fit) {
  theta <- reference_fit$results$optwi
  theta <- (theta + t(theta)) / 2
  dimnames(theta) <- list(nodes, nodes)
  theta
}

for (gamma in c(.5, 0)) {
  fit <- EBICglassoNet(data, gamma = gamma, corMethod = "cor_auto")
  reference_fit <- bootnet::estimateNetwork(data, default = "EBICglasso",
    corMethod = "cor_auto", tuning = gamma, verbose = FALSE)
  raw_reference <- oracle$GGM_NIRA(reference_fit, type = types, manipulation_I = 1,
    verbose = FALSE)
  theta <- symmetrized_theta(reference_fit)
  reference <- oracle$GGM_NIRA(theta = theta, type = types, manipulation_I = 1,
    verbose = FALSE)
  actual <- Perturbation(fit, method = "ggmnira", dose = 1, modules = modules,
    config = list(result_type = "cross_marginal"), seed = 2026L)
  differences <- compare_results(actual, reference)
  raw_differences <- compare_results(actual, raw_reference, check_exact = FALSE)
  top <- actual$node_joint$target[which.max(actual$node_joint$KL)]
  if (gamma == .5) stopifnot(identical(top, "NF2"))
  rank_score <- function(kl) rank(-signif(kl, 12L), ties.method = "min")
  joint <- raw_reference$node_level_full_network
  construct <- raw_reference$construct_level_joint_network
  joint_rank_matches <- with(actual$node_joint, rank == rank_score(
    joint$KL[match(target, joint$manipulated_node)]))
  construct_rank_matches <- with(actual$construct_joint, rank == rank_score(
    construct$KL[match(target, construct$manipulated_construct)]))
  sigma <- solve(theta)
  shifts <- actual$node_changes
  delta <- sigma[cbind(match(shifts$node, nodes), match(shifts$target, nodes))] *
    diag(theta)[match(shifts$target, nodes)]
  stopifnot(isTRUE(all.equal(unname(shifts$mean_change), unname(delta), tolerance = 1e-10)))
  groups <- interaction(actual$cross_marginal$source_construct,
    actual$cross_marginal$target_construct, drop = TRUE)
  cross_rank_matches <- vapply(split(seq_len(nrow(actual$cross_marginal)), groups), function(group) {
    tab <- actual$cross_marginal[group, ]
    matches <- function(marginal) {
      expected <- marginal$KL[match(paste(tab$target, tab$target_construct),
        paste(marginal$manipulated_node, marginal$target_construct))]
      all(tab$rank == rank_score(expected))
    }
    stopifnot(matches(reference$target_construct_marginal))
    matches(raw_reference$target_construct_marginal)
  }, logical(1))
  stopifnot(all(joint_rank_matches), all(cross_rank_matches), all(construct_rank_matches))
  cat("gamma =", gamma, " top node =", top,
    " top KL =", sprintf("%.9f", max(actual$node_joint$KL)), "\n")
  print(rbind(symmetric_precision = differences, raw_precision = raw_differences))
  cat("Raw upstream rankings match:",
    all(joint_rank_matches), all(cross_rank_matches), all(construct_rank_matches), "\n")
}

seed <- 2026L
result <- Perturbation(fit, method = "ggmnira", dose = 1, modules = modules,
  config = list(result_type = "cross_marginal"), bootstrap_reps = 5L, seed = seed)
stopifnot(result$bootstrap$n_successful == 5L)
set.seed(seed)
participant_rows <- replicate(5L, sample.int(nrow(data), nrow(data), replace = TRUE),
  simplify = FALSE)
gamma_contrast <- 0
correlation_contrast <- 0
for (i in seq_along(participant_rows)) {
  fake_sample <- data[participant_rows[[i]], , drop = FALSE]
  refit <- bootnet::estimateNetwork(fake_sample, default = "EBICglasso",
    corMethod = "cor_auto", tuning = 0, verbose = FALSE)
  default_gamma <- bootnet::estimateNetwork(fake_sample, default = "EBICglasso",
    corMethod = "cor_auto", tuning = .5, verbose = FALSE)
  pearson <- bootnet::estimateNetwork(fake_sample, default = "EBICglasso",
    corMethod = "cor", tuning = 0, verbose = FALSE)
  gamma_contrast <- max(gamma_contrast,
    abs(symmetrized_theta(refit) - symmetrized_theta(default_gamma)))
  correlation_contrast <- max(correlation_contrast,
    abs(symmetrized_theta(refit) - symmetrized_theta(pearson)))
  benchmark <- oracle$GGM_NIRA(theta = symmetrized_theta(refit), type = types, manipulation_I = 1,
    verbose = FALSE)$target_construct_marginal
  draw <- subset(result$bootstrap$draws, replicate == i)
  discrepancy <- compare_kl(draw$KL, benchmark$KL, paste(draw$target, draw$target_construct),
    paste(benchmark$manipulated_node, benchmark$target_construct))
  cat("participant bootstrap draw", i, "maximum KL difference =", discrepancy, "\n")
}
stopifnot(gamma_contrast > 1e-7, correlation_contrast > 1e-7)
cat("Maximum precision change under forced defaults:",
  "gamma =", gamma_contrast, "Pearson =", correlation_contrast, "\n")
rank_plot <- get_perturbation_plot(result, type = "rank")
selected <- result$rankings[1L, ]
change_plot <- get_perturbation_plot(result, type = "node_change",
  perturbation_id = selected$perturbation_id)
report <- quicknet_report(result)
stopifnot(
  inherits(rank_plot, "ggplot"),
  inherits(change_plot, "ggplot"),
  nrow(ggplot2::ggplot_build(rank_plot)$data[[1L]]) == nrow(result$rankings),
  nrow(ggplot2::ggplot_build(change_plot)$data[[2L]]) ==
    length(modules[[selected$target_construct]]),
  inherits(report, "quicknet_report"),
  identical(report$rankings, result$rankings),
  identical(report$bootstrap, result$bootstrap)
)
cat("Public plot and report outputs verified.\n")
cat("Upstream commit:", upstream_commit, "\n")
