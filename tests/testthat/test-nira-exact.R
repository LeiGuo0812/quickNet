make_exact_nira_test_fit <- function(thresholds = c(A = -1, B = -1, C = 0.7)) {
  nodes <- names(thresholds)
  graph <- matrix(0, length(nodes), length(nodes), dimnames = list(nodes, nodes))
  data <- as.data.frame(rbind(rep(0, length(nodes)), rep(1, length(nodes))))
  names(data) <- nodes
  quicknet_fit(
    model = "ising", data = data, networks = list(default = graph),
    nodes = data.frame(node = nodes, threshold = unname(thresholds)),
    meta = list(gamma = 0.25, AND = TRUE, missing = "none")
  )
}

test_that("exact enumeration agrees with independent Ising state probabilities", {
  W <- matrix(c(0, 0.5, -0.7, 0.5, 0, 1.2, -0.7, 1.2, 0), 3L)
  thresholds <- c(A = -0.7, B = 0.9, C = 0.12)
  shifts <- c(0.8, -1.1, 0.5)
  parameters <- list(weight_matrix = W, thresholds = thresholds, beta = 1.7)
  states <- as.matrix(expand.grid(rep(list(0:1), length(thresholds))))
  state_list <- lapply(seq_len(nrow(states)), function(i) states[i, ])
  score <- rowSums(states)
  moments <- quicknet_nira_exact_moments(parameters, shifts, block_size = 7L)

  for (condition in seq_along(moments$mean)) {
    m <- thresholds
    if (condition > 1L) m[[condition - 1L]] <- m[[condition - 1L]] + shifts[[condition - 1L]]
    mass <- IsingSampler::IsingStateProb(state_list, W, m, beta = 1.7)
    expected <- sum(mass * score)
    expect_equal(moments$mean[[condition]], expected, tolerance = 1e-13)
    expect_equal(moments$variance[[condition]], sum(mass * (score - expected)^2), tolerance = 1e-13)
  }
  concentrated <- list(weight_matrix = matrix(0, 2L, 2L),
                       thresholds = c(A = -1000, B = 1000), beta = 1)
  shifted <- quicknet_nira_exact_moments(concentrated, c(2000, -2000), block_size = 1L)
  expect_equal(shifted$mean, c(1, 2, 0))
  expect_equal(shifted$variance, rep(0, 3L))
})

test_that("automatic exact NIRA reports deterministic effects, shared ranks, and Cui's citation", {
  fit <- make_exact_nira_test_fit()
  first <- suppressWarnings(NIRA(fit, run_moderation = FALSE, seed = 1L))
  second <- suppressWarnings(NIRA(fit, run_moderation = FALSE, seed = 2L))
  expect_identical(first$settings$engine, "exact")
  expect_equal(first$settings$enumerated_states, 8)
  expect_identical(first$interventions, second$interventions)
  change <- first$settings$threshold_delta
  expected <- stats::plogis(fit$nodes$threshold) -
    stats::plogis(fit$nodes$threshold - change)
  expect_equal(first$interventions$directional_effect, expected, tolerance = 1e-13)
  expect_equal(first$rankings$directional_effect_rank[match(c("A", "B"), first$rankings$node)], c(2, 2))
  expect_true(all(is.na(first$interventions$se_total_score)))
  expect_null(first$permutation)
  expect_null(first$stability)
  expect_null(first$samples)
  doi <- "10.1177/25152459261495514"
  expect_output(print(first), doi, fixed = TRUE)
  expect_true(any(grepl(doi, summary(first)$references, fixed = TRUE)))
  expect_true(any(grepl(doi, quicknet_report(first)$references, fixed = TRUE)))
  plotted <- plot(first, type = "effect")
  expect_match(plotted$labels$caption, doi, fixed = TRUE)
  expect_equal(nrow(ggplot2::ggplot_build(plotted)$data[[1L]]), 6L)
})

test_that("larger automatic runs preserve the literature sampling backend", {
  fit <- make_exact_nira_test_fit()
  expect_identical(quicknet_nira_select_engine("auto", 20L, 20L, FALSE)$engine, "exact")
  expect_identical(quicknet_nira_select_engine("auto", 21L, 20L, FALSE)$engine, "literature")
  arguments <- list(fit = fit, run_moderation = FALSE, exact_max_nodes = 2L,
                    run_stability = FALSE, run_permutation = FALSE,
                    engine_iterations = 3L, n_samples = 20L)
  auto <- suppressWarnings(do.call(NIRA, arguments))
  explicit <- suppressWarnings(do.call(NIRA, c(arguments, list(engine = "literature"))))
  expect_identical(auto$settings$engine, "literature")
  expect_identical(auto$interventions, explicit$interventions)
  expect_false(any(grepl("25152459261495514", auto$references)))
  expect_error(NIRA(fit, engine = "exact", exact_max_nodes = 2L), "exceeds exact_max_nodes")
  expect_error(NIRA(fit, engine = "exact", store_samples = TRUE), "requires a Monte Carlo engine")
  expect_error(NIRA(fit, engine = "native", bootstrap_reps = 2L), "requires an exploratory Ising fit")
  expect_false(check_input(model = "nira", fit = fit, bootstrap_reps = 1L, quiet = TRUE)$ok)
})

test_that("the fixed-edge gate runs before exact enumeration", {
  fit <- make_exact_nira_test_fit()
  local_mocked_bindings(
    quicknet_nira_run_moderation = function(...) list(stable_detected = TRUE),
    quicknet_nira_run_exact_conditions = function(...) stop("the gate should have blocked this")
  )
  result <- suppressWarnings(NIRA(fit, engine = "exact", moderation_nboot = 2L))
  expect_identical(result$status, "blocked_by_moderation")
  expect_null(result$interventions)
  expect_true(is.na(result$settings$enumerated_states))
})

test_that("participant bootstrap resamples the original rows and refits with saved settings", {
  i <- seq_len(210L)
  data <- data.frame(
    A = as.integer(i %% 3L == 0L), B = as.integer(i %% 5L < 2L),
    C = as.integer(i %% 7L != 0L)
  )
  fit <- quickNet(data, model = "ising", gamma = 0.4, AND = FALSE,
                  pie = FALSE, DoNotPlot = TRUE)
  exact <- suppressWarnings(Perturbation(
    fit, method = "nira", run_moderation = FALSE, bootstrap_reps = 4L,
    run_stability = FALSE, top_n = 2L, seed = 12L
  ))
  expect_identical(exact$settings$engine, "exact")
  expect_identical(exact$stability$source, "participant_bootstrap")
  expect_equal(exact$stability$valid_reps, 4L)
  indices <- quicknet_nira_with_stream(exact$provenance$stage_streams[[5L]], {
    sample.int(nrow(data), nrow(data), replace = TRUE)
  })
  refit <- quickNet(data[indices, , drop = FALSE], model = "ising", gamma = 0.4,
                    AND = FALSE, pie = FALSE, DoNotPlot = TRUE)
  refit_exact <- suppressWarnings(NIRA(refit, run_moderation = FALSE))
  expect_equal(
    unname(exact$stability$directional_effects[1L, ]),
    refit_exact$interventions$directional_effect
  )
  expect_equal(exact$stability$effect_summary$se_directional_effect,
               unname(apply(exact$stability$directional_effects, 2L, stats::sd)))
  expect_equal(nrow(quicknet_report(exact)$bootstrap_effects), 3L)
  expect_match(plot(exact, type = "stability")$labels$title, "participant bootstrap")
})

test_that("failed participant refits preserve exact point estimates and the failure records", {
  fit <- make_exact_nira_test_fit()
  local_mocked_bindings(quicknet_fit_cross_sectional = function(...) stop("refit failed"))
  warnings <- character()
  exact <- withCallingHandlers(
    NIRA(fit, run_moderation = FALSE, bootstrap_reps = 3L),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("3 of 3", warnings, fixed = TRUE)))
  expect_equal(exact$stability$failed_reps, 3L)
  expect_equal(exact$stability$failure_records$repetition, 1:3)
  expect_null(exact$stability$rank_frequencies)
  expect_null(exact$stability$effect_summary)
  expect_true(all(is.finite(exact$interventions$directional_effect)))
})
