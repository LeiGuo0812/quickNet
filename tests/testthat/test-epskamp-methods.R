local({
  fixture <- system.file("validation", "epskamp-fixtures.R", package = "quickNet")
  if (!nzchar(fixture)) fixture <- testthat::test_path("..", "..", "inst", "validation", "epskamp-fixtures.R")
  sys.source(fixture, envir = parent.env(environment()))
})

test_that("panel stationarity preserves the temporal gate and later releases", {
  skip_if_not_installed("psychonetrics", "0.17.5")
  set.seed(2)
  a <- PanelStationarity(qn_panel(700L, scenario = "temporal"), qn_nodes,
    design = "long", timevar = "time", criterion = "BIC")
  expect_identical(a$status, "ok")
  expect_true(a$table$tested[1L])
  expect_match(a$table$decision[1L], "rejected")
  expect_false(any(a$table$tested[-1L]))
  expect_true(is.character(a$stop_reason))

  set.seed(3)
  b <- PanelStationarity(qn_panel(700L, scenario = "means"), qn_nodes,
    design = "long", timevar = "time", criterion = "BIC", model = "ri_clpn")
  expect_identical(b$status, "ok")
  expect_equal(b$table$decision[b$table$step == "intercepts"], "released")
  expect_true(b$table$tested[b$table$step == "wave1_endogenous"])
  expect_s3_class(quicknet_report(b), "quicknet_report")
  d <- qn_panel(40L)
  expect_error(PanelStationarity(rbind(d, d[1L, ]), qn_nodes, design = "long", timevar = "time"), "Duplicate")
})

test_that("mlVAR diagnostics preserve native row keys, units and time breaks", {
  skip_if_not_installed("mlVAR", "0.7.3")
  skip_if_not_installed("VARcheck", "0.1.1")
  set.seed(27)
  d <- qn_series(24L, 42L, mnet = TRUE)
  d$day <- 1L + (d$time > 22L)
  d$time <- d$time - 22L * (d$day == 2L)
  d <- d[-which(d$id == 1L & d$day == 1L & d$time == 10L), ]
  d$y[d$id == 2L & d$day == 2L & d$time == 10L] <- NA_real_
  fit <- LongitudinalNet(d, qn_nodes, day = "day", beep = "time", model = "mlVAR",
    temporal = "orthogonal", contemporaneous = "orthogonal")
  a <- LongitudinalCheck(fit, subjects = "1", simulate = TRUE, seed = 90L)
  expect_identical(a$status, "ok")
  expect_equal(a$row_keys$fitted_row, seq_len(41L))
  expect_equal(length(a$segments[[1L]]), 3L)
  breaks <- c(1L, 10L, 22L)
  expect_true(all(is.na(a$predicted[[1L]][breaks, ])))
  native <- stats::predict(fit$fit, include_ids = TRUE)
  expect_equal(unname(a$predicted[[1L]]), unname(as.matrix(native[native$id == 1L, qn_nodes])))
  expect_true(all(is.finite(a$simulated[[1L]])))
  std <- LongitudinalCheck(fit, subjects = "1", control = list(scale_back = FALSE))
  native_std <- stats::predict(fit$fit, include_ids = TRUE, scale_back = FALSE)
  expect_equal(unname(std$predicted[[1L]]), unname(as.matrix(native_std[native_std$id == 1L, qn_nodes])))
  expect_null(std$simulated)
  expect_s3_class(plot(std), "ggplot")
})

test_that("declared Ising selection settings survive estimation and resampling", {
  set.seed(123)
  x <- qn_ising(420L)
  x <- x[rowSums(x) >= 1, ]
  rule <- list(min_sum = 1L, items = rev(names(x)), population = "Prior to screening")
  fit <- quickNet(x, model = "ising", selection = rule, gamma = .12, DoNotPlot = TRUE)
  expect_equal(quicknet_report(fit)$selection$min_sum, 1)
  expect_equal(fit$meta$selection$information$effective_n, unname(colSums(rowSums(x) - x >= 1)))
  expect_identical(fit$meta$selection$population, rule$population)
  expect_error(quickNet(x, model = "ising", min_sum = 2, selection = rule), "conflicts")
  boot <- Stability(fit, nboot = 2L, case.drop = .1)
  expect_equal(boot$fit$meta$selection$min_sum, 1)
  expect_equal(quicknet_cross_refit_args(boot$fit)$backend_args$min_sum, 1)
  expect_equal(quicknet_cross_refit_args(boot$fit)$gamma, .12)
  fit_comparison <- NetCompare(fit, fit, it = 2L, progressbar = FALSE)
  raw_comparison <- NetCompare(x, x, it = 2L, gamma = .12, min_sum = 1,
    binary.data = TRUE, progressbar = FALSE)
  expect_equal(fit_comparison$info$call$min_sum, 1)
  expect_equal(raw_comparison$info$call$min_sum, 1)
  expect_equal(fit_comparison$nw1, raw_comparison$nw1)

  base <- quickNet(x, model = "ising", DoNotPlot = TRUE)
  no_rule <- quickNet(x, model = "ising", min_sum = -Inf, DoNotPlot = TRUE)
  expect_equal(no_rule$graph, base$graph, tolerance = 1e-12)
  expect_identical(quicknet_nct_fit_settings(no_rule), quicknet_nct_fit_settings(base))
  expect_error(NetCompare(base, fit, progressbar = FALSE), "Different Ising selection rules")
  expect_error(quickNet(qn_ising(420L), model = "ising", min_sum = 2, DoNotPlot = TRUE), "violate")
  expect_false(check_input(qn_ising(420L), "ising", min_sum = 2, quiet = TRUE)$ok)

  skip_if_not_installed("psychonetrics")
  confirm <- ConfirmatoryNet(x, model = "ising", selection = rule)
  expect_equal(quicknet_report(confirm)$selection$min_sum, 1)
  expect_equal(quicknet_report(confirm)$selection$information_type, "Joint likelihood")
  expect_equal(sum(NetworkLandscape(confirm)$table$probability), 1)
})

test_that("IVPP likelihood comparisons use each model pair on its own support", {
  skip_if_not_installed("psychonetrics", "0.17.8")
  set.seed(42)
  d <- qn_panel_groups(250L, 250L, "both", missing = TRUE, sparse = TRUE)
  z <- LongitudinalCompare(d, qn_nodes, "id", "time", groups = "group", control = list(
    partial_prune = TRUE, structure = "pruned", target = "temporal", other_layer = "equal"))
  expect_identical(z$status, "ok")
  expect_s4_class(z$models$partial_prune, "psychonetrics")
  t <- z$table
  expect_gt(abs(t$LR[2L] - t$LR[3L]), .05)
  for (i in seq_len(nrow(t))) {
    u <- z$models[[t$unconstrained[i]]]@fitmeasures
    r <- z$models[[t$constrained[i]]]@fitmeasures
    expect_equal(t$LR[i], 2 * (u$logl - r$logl), tolerance = 1e-10)
    expect_equal(t$df[i], r$df - u$df)
    expect_equal(t$delta_AIC[i], r$aic.ll - u$aic.ll)
    expect_equal(t$delta_BIC[i], r$bic - u$bic)
  }
  p <- z$parameter_states
  expect_true(all(p$state[p$matrix == "omega_zeta_within"] %in% c("shared", "fixed zero")))
  expect_true(any(p$state == "group-specific"))
  expect_error(LongitudinalCompare(rbind(d, d[1L, ]), qn_nodes, "id", "time", groups = "group"), "Duplicate")
  expect_error(LongitudinalCompare(subset(d, group == "A" | time <= 2), qn_nodes, "id", "time",
    groups = "group"), "Insufficient usable")
})

test_that("personal IVPP and INIT retain native scale, orientation and criterion", {
  skip_if_not_installed("psychonetrics", "0.17.8")
  set.seed(994)
  d <- qn_series(time = 450L, scenario = "both")
  z <- LongitudinalCompare(d, qn_nodes, "id", "time", design = "time_series",
    control = list(partial_prune = TRUE))
  expect_identical(z$status, "ok")
  native <- z$models$partial_prune
  w <- z$networks[["1"]]
  expect_equal(unname(w$beta), unname(psychonetrics::getmatrix(native, "beta", group = 1L)))
  expect_equal(unname(w$PDC), unname(t(psychonetrics::getmatrix(native, "PDC", group = 1L))))
  expect_gt(abs(w$beta["y", "x"]), abs(w$beta["x", "y"]))
  expect_gt(abs(w$PDC["y", "x"]), abs(w$PDC["x", "y"]))
  a <- LongitudinalCompare(d, rev(qn_nodes), "id", "time", design = "time_series", method = "init")
  expect_identical(a$settings$criterion, "AIC")
  expect_equal(a$table$LR, z$table$LR, tolerance = 0.001)
  b <- LongitudinalCompare(d, qn_nodes, "id", "time", design = "time_series", method = "init",
    control = list(structure = "pruned"))
  expect_identical(b$settings$criterion, "BIC")
  expect_identical(b$status, "ok")
})

test_that("mnet runs independent and paired native permutations on the fixed scale", {
  skip_if_not_installed("mnet", "0.1.4")
  skip_if_not_installed("mlVAR", "0.7.3")
  skip_if_not_installed("callr")
  for (paired in c(FALSE, TRUE)) {
    set.seed(8)
    d <- qn_series(22L, 38L, paired = paired, mnet = TRUE)
    seed <- .Random.seed
    a <- LongitudinalCompare(d, qn_nodes, "id", timevar = "time", groups = "group",
      design = "intensive", method = "mnet", control = list(paired = paired, permutations = 2L, seed = 73L))
    expect_identical(.Random.seed, seed)
    expect_true(a$status %in% c("experimental", "partial"))
    expect_equal(a$attempted, 2L)
    expect_equal(a$table$difference[2L], a$native$EmpDiffs$Lagged_fixed[2L, 1L, 1L])
    expect_equal(a$table$p_native[2L], a$native$Pval$Lagged_fixed[2L, 1L])
    if (a$table$valid_permutations[2L] == 2L) {
      z <- a$native$SampDist$Lagged_fixed[2L, 1L, ]
      expect_equal(a$table$p_mc[2L], (1L + sum(abs(z) >= abs(a$table$difference[2L]))) / 3L)
    }
    expect_identical(unname(a$group_code), 1:2)
  }
})

test_that("relative temperature requires an anchor and follows the binary coding", {
  skip_if_not_installed("psychonetrics", "0.15.9")
  set.seed(2026)
  vars <- letters[1:4]
  a <- transform(qn_ising(), group = "A")
  b <- transform(qn_ising(beta = 1.55), group = "B")
  d <- rbind(a, b)
  t <- TemperatureNet(d, vars, "group", reference = "A")
  expect_identical(t$status, "ok")
  expect_equal(t$table$beta[1L], 1)
  expect_equal(t$table$temperature, 1 / t$table$beta)
  expect_gt(t$table$beta[2L], 1.15)
  expect_gt(nrow(t$anchors), 0L)
  expect_equal(t$comparisons$df[1L], 1)
  expect_true(is.finite(t$comparisons$LR[2L]))
  d2 <- d
  d2[vars] <- lapply(d2[vars], function(x) 2 * x - 1)
  recoded <- TemperatureNet(d2, vars, "group", reference = "A", control = list(responses = c(-1, 1)))
  expect_equal(recoded$table$beta, t$table$beta, tolerance = .001)

  alt <- rbind(a, transform(qn_ising(scenario = "heterogeneous"), group = "B"))
  p <- TemperatureNet(alt, vars, "group", reference = "A", structure = "partial")
  expect_identical(p$status, "experimental")
  expect_true(all(is.na(p$comparisons$p_value)))
  n <- rbind(transform(qn_ising(480L, scenario = "uniform"), group = "A"),
    transform(qn_ising(480L, scenario = "uniform"), group = "B"))
  none <- TemperatureNet(n, vars, "group", structure = "sparse")
  expect_identical(none$status, "unidentified")
  expect_true(is.na(none$table$beta[2L]))
})

test_that("GGM calibration uses N, an unchanged mask and distinct validation draws", {
  skip_if_not_installed("psychonetrics")
  w <- qn_ggm()
  for (n in c(80L, 120L, 500L)) {
    set.seed(82)
    seed <- .Random.seed
    a <- NetworkFitCalibration(network = w, n = n, nsim = 3L, seed = 43L,
      misspecification = data.frame(from = "a", to = "c", weight = .3))
    expect_identical(.Random.seed, seed)
    expect_identical(unique(a$draws$n), n)
    expect_equal(a$fit_support, w != 0)
    expect_equal(a$generating_networks$omitted["a", "c"], .3)
    expect_equal(a$generating_networks$calibration["a", "c"], 0)
    expect_equal(sum(a$draws$fit_success), 9L)
    expect_false(identical(subset(a$draws, scenario == "calibration")$srmr,
                           subset(a$draws, scenario == "validation")$srmr))
  }
})

test_that("landscapes reproduce exact probabilities and Gaussian score moments", {
  w <- matrix(c(0, .5, .5, 0), 2L)
  null <- NetworkLandscape(list(omega = 0 * w, tau = c(0, 0), beta = 1), split = c(0, 1))
  expect_equal(null$table$probability, c(1, 2, 1) / 4, tolerance = 1e-14)
  expect_equal(null$regions$probability, c(.25, .50, .25))
  tau <- c(-.3, .4)
  a <- NetworkLandscape(list(omega = w, tau = tau, beta = 1.7))
  recoded <- NetworkLandscape(list(omega = w / 4, tau = tau / 2 + rowSums(w) / 4,
    beta = 1.7, responses = c(-1, 1)), scale = "beta_scaled")
  expect_equal(recoded$table$probability, a$table$probability, tolerance = 1e-14)
  expect_equal(recoded$table$potential * 1.7, a$table$potential)
  expect_error(NetworkLandscape(list(omega = w, tau = tau, beta = 1),
    control = list(exact_max_nodes = 1L)), "state limit")
  b <- qn_beta()
  s <- qn_sigma()
  a <- NetworkLandscape(list(B = b, Sigma = s, nu = tau))
  v <- matrix(solve(diag(4L) - kronecker(b, b), as.vector(s)), 2L)
  expect_equal(a$stationary_covariance, v, tolerance = 1e-12)
  expect_equal(a$table$mean, sum(solve(diag(2) - b, tau)), tolerance = 1e-12)
  expect_equal(a$table$variance, sum(v), tolerance = 1e-12)
  expect_error(NetworkLandscape(list(B = diag(2L), Sigma = s, nu = tau)), "dynamically stable")
  expect_identical(summary(a), quicknet_report(unserialize(serialize(a, NULL)))$table)
  tmp <- tempfile(fileext = ".pdf")
  grDevices::pdf(tmp)
  plot(a)
  plot(null)
  grDevices::dev.off()
  expect_gt(file.size(tmp), 0)
})

test_that("landscape uses separate intercept and slope columns in native Gaussian VAR fits", {
  skip_if_not_installed("graphicalVAR")
  skip_if_not_installed("psychonetrics", "0.17.8")
  set.seed(5)
  d <- qn_series(2L, 240L)
  a <- LongitudinalNet(d, qn_nodes, day = "day", beep = "time", model = "graphicalVAR",
    nLambda = 4L, verbose = FALSE)
  fixed <- a$fit$fixedResults
  stat <- NetworkLandscape(a)
  b <- fixed$beta[, -1L, drop = FALSE]
  expect_equal(stat$stationary_mean, unname(solve(diag(2L) - b, fixed$beta[, 1L])))
  expect_lt(stat$table$lyapunov_residual, 1e-8)

  g <- LongitudinalNet(d, qn_nodes, day = "day", beep = "time", model = "psychonetrics_gvar")
  var <- g$fit$model
  labels <- as.character(var@sample@variables$label)
  expect_setequal(labels, c(paste0(qn_nodes, "_lag1"), qn_nodes))
  now <- match(qn_nodes, labels)
  previous <- match(paste0(qn_nodes, "_lag1"), labels)
  m <- as.numeric(psychonetrics::getmatrix(var, "mu"))
  b <- psychonetrics::getmatrix(var, "beta")
  actual <- NetworkLandscape(g)
  expect_equal(actual$stationary_mean, as.numeric(solve(diag(2L) - b, m[now] - b %*% m[previous])))
  expect_lt(actual$table$lyapunov_residual, 1e-8)
})
