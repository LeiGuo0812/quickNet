ggmnira_test_precision <- function() {
  nodes <- c("a", "b", "c")
  matrix(c(2, -1, 0, -1, 2, 0, 0, 0, 1), 3L,
    dimnames = list(nodes, nodes))
}

ggmnira_test_fit <- function() {
  data <- mtcars[, c("mpg", "disp", "hp", "wt")]
  EBICglassoNet(data, gamma = .3, corMethod = "cor",
    corArgs = list(method = "spearman"), nlambda = 20)
}

test_that("GGMNIRA joint and marginal KL agree with hand calculations", {
  precision <- ggmnira_test_precision()
  modules <- list(A = c("a", "c"), B = "b")
  result <- quicknet_ggmnira_calculate(precision, dose = 1, modules = modules)

  # Shifting a's conditional intercept by one adds 2 at a in natural
  # parameter space. Solving K delta = (2, 0, 0) gives (4/3, 2/3, 0).
  # The b marginal has variance 2/3 and mean shift 2/3.
  expect_equal(result$node_joint$KL[match(c("a", "b", "c"), result$node_joint$target)],
    c(4 / 3, 4 / 3, 1 / 2), tolerance = 1e-12)
  cross <- subset(result$cross_marginal, target == "a" & target_construct == "B")
  expect_equal(nrow(cross), 1L)
  expect_equal(cross$KL, 1 / 3, tolerance = 1e-12)
  node_changes <- subset(result$node_changes, perturbation_id ==
    result$node_joint$perturbation_id[result$node_joint$target == "a"])
  expect_equal(node_changes$mean_change[match(c("a", "b", "c"), node_changes$node)],
    c(4 / 3, 2 / 3, 0), tolerance = 1e-12)
  expect_equal(subset(result$cross_marginal, target == "c" & target_construct == "B")$KL,
    0, tolerance = 1e-12)
  expect_equal(result$cross_marginal$rank[match(c("a", "c", "b"),
    result$cross_marginal$target)], c(1, 2, 1))
  # Disconnected a and c contribute additively, and the squared construct
  # dose is divided by the number of nodes in the construct.
  expect_equal(result$construct_joint$KL[match(c("A", "B"), result$construct_joint$target)],
    c(11 / 12, 4 / 3), tolerance = 1e-12)
  expect_setequal(unique(result$node_changes$result_type),
    c("node_joint", "cross_marginal", "construct_joint"))
})

test_that("GGMNIRA KL scales quadratically in the dose", {
  precision <- ggmnira_test_precision()
  modules <- list(A = c("a", "c"), B = "b")
  reference <- quicknet_ggmnira_calculate(precision, dose = 1, modules = modules)
  doubled <- quicknet_ggmnira_calculate(precision, dose = 2, modules = modules)
  reversed <- quicknet_ggmnira_calculate(precision, dose = -1, modules = modules)
  key <- function(x) paste(x$target, x$target_construct)
  for (type in c("node_joint", "cross_marginal", "construct_joint")) {
    indices <- match(key(reference[[type]]), key(doubled[[type]]))
    expect_false(anyNA(indices))
    expect_equal(doubled[[type]]$KL[indices], 4 * reference[[type]]$KL,
      tolerance = 1e-12)
    expect_equal(reversed[[type]]$KL, reference[[type]]$KL, tolerance = 1e-12)
  }
  expect_equal(reversed$node_changes$mean_change, -reference$node_changes$mean_change,
    tolerance = 1e-12)
})

test_that("GGMNIRA requires positive definite precision and accepts an invertible equilibrium", {
  nodes <- c("a", "b", "c")
  precision <- matrix(.5, 3L, 3L, dimnames = list(nodes, nodes))
  diag(precision) <- 1
  # The conditional propagation matrix has eigenvalue -1 here. The
  # equilibrium equations still have a unique solution.
  expect_equal(quicknet_ggmnira_calculate(precision, 1)$node_joint$KL,
    rep(.75, 3L), tolerance = 1e-12)

  indefinite <- precision
  indefinite[1L, 2L] <- indefinite[2L, 1L] <- 2
  expect_error(quicknet_ggmnira_calculate(indefinite, 1), "positive-definite")
})

test_that("GGMNIRA case bootstrap refits the original estimator and ranks its draws", {
  fit <- suppressWarnings(ggmnira_test_fit())
  original_refit <- quicknet_refit_like
  inputs <- list()
  local_mocked_bindings(quicknet_refit_like = function(data, fit) {
    inputs[[length(inputs) + 1L]] <<- data
    original_refit(data, fit)
  })
  result <- suppressWarnings(Perturbation(fit, method = "ggmnira", dose = 1,
    bootstrap_reps = 4L, seed = 2441))
  boot <- result$bootstrap

  expect_length(inputs, 4L)
  expect_true(all(vapply(inputs, nrow, integer(1)) == nrow(fit$data)))
  expect_identical(boot$settings$refit, quicknet_cross_refit_args(fit))
  expect_equal(boot$n_successful, 4L)
  expect_equal(nrow(boot$draws), 4L * ncol(fit$data))
  expect_setequal(boot$draws$replicate, 1:4)
  expect_true(all(c("top_n_frequency", "first_place_frequency", "median_rank") %in%
    names(boot$summary)))
  for (index in seq_len(nrow(boot$summary))) {
    row <- boot$summary[index, ]
    ranks <- boot$draws$rank[boot$draws$target == row$target]
    expect_length(ranks, 4L)
    expect_equal(row$median_rank, stats::median(ranks))
    expect_equal(row$first_place_frequency, mean(ranks == 1L))
    expect_equal(row$top_n_frequency, mean(ranks <= boot$settings$top_n))
  }

  # Refit the identical resampled cases outside the wrapper and use the
  # closed-form joint KL from a one-coordinate natural-parameter change.
  manual <- suppressWarnings(original_refit(inputs[[1L]], fit))
  precision <- manual$fit$results$optwi
  precision <- (precision + t(precision)) / 2
  nodes <- manual$fit$labels
  expected <- diag(precision)^2 * diag(solve(precision)) / 2
  actual <- subset(boot$draws, replicate == 1L)
  expect_equal(actual$KL[match(nodes, actual$target)], unname(expected),
    tolerance = 1e-10)
})

test_that("Perturbation exposes native GGMNIRA tables and the selected ranking", {
  fit <- suppressWarnings(ggmnira_test_fit())
  modules <- list(A = c("mpg", "disp"), B = c("hp", "wt"))
  default <- Perturbation(fit, method = "ggmnira", seed = 2440)
  cross <- Perturbation(fit, method = "ggmnira", dose = 1, modules = modules,
    config = list(result_type = "cross_marginal"), seed = 2440)

  expect_s3_class(default, "quicknet_ggmnira")
  expect_s3_class(cross, "quicknet_ggmnira")
  expect_equal(default$metrics, default$node_joint)
  expect_equal(cross$metrics, cross$cross_marginal)
  expect_true(nrow(cross$rankings) > 0)
  for (type in c("node_joint", "cross_marginal", "construct_joint")) {
    expect_true(all(c("target", "target_construct", "KL", "rank", "perturbation_id") %in%
      names(cross[[type]])))
    expect_true(all(is.finite(cross[[type]]$KL)))
  }
  expect_setequal(cross$cross_marginal$target, names(fit$data))
  expect_setequal(cross$construct_joint$target, names(modules))
  expect_equal(summary(cross), cross$rankings)
  expect_equal(quicknet_report(cross)$metrics, cross$metrics)
  expect_match(quicknet_report(cross)$references, "arXiv:2607.00915v2", fixed = TRUE)
  expect_s3_class(plot(cross), "ggplot")
  expect_s3_class(plot(cross, type = "node_change",
    perturbation_id = cross$metrics$perturbation_id[[1L]]), "ggplot")
  expect_error(Perturbation(fit, method = "ggmnira",
    config = list(result_type = "cross_marginal")), "module|construct")
})
