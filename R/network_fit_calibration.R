#' Simulate design-specific fit-index thresholds for a Gaussian GGM
#'
#' @param fit A confirmatory GGM or EBICglasso quickNet fit.
#' @param network Symmetric partial correlations with a zero diagonal.
#'   Supply exactly one of fit and network.
#' @param n Number of observations in every generated data set.
#' @param specificity Target specificity for individual fit indices.
#' @param misspecification Optional data frame of from, to and weight
#'   entries for omitted edges. A scenario column can group multiple edges.
#' @param nsim Number of attempts per calibration or validation batch.
#' @param seed Integer RNG seed.
#' @param control List containing design_source and backend.
#' @return An analysis, all simulated fit statistics and the fixed fitting mask.
#' @details Uses bootnet to generate continuous normal observations and
#'   psychonetrics to fit the same GGM support. The calibration uses empirical
#'   type-1 quantiles and independent validation draws. Inference is scoped to
#'   the simulated design and each index separately.
#' @references Du and Epskamp (2026), \doi{10.31234/osf.io/5wj2y_v2}.
#' @examples
#' if (requireNamespace("psychonetrics", quietly = TRUE)) {
#'   network <- matrix(c(0, .25, 0, .25, 0, .2, 0, .2, 0), 3L)
#'   omitted <- data.frame(from = "x1", to = "x3", weight = .25)
#'   # The three-draw budget demonstrates the interface.
#'   NetworkFitCalibration(network = network, n = 120L, nsim = 3L, misspecification = omitted)
#' }
#' @export
NetworkFitCalibration <- function(fit = NULL, network = NULL, n, specificity = .95,
                                  misspecification = NULL, nsim = 500L, seed = 1L,
                                  control = list()) {
  control <- quicknet_method_control(control, list(design_source = NULL, backend = "quickNet"))
  if (!identical(control$backend, "quickNet")) {
    stop("Only the quickNet implementation is available. netDFI 1.2.0 generates 500 rows regardless of n.",
         call. = FALSE)
  }
  backend <- quicknet_method_backend("psychonetrics", exports = c("ggm", "runmodel", "getmatrix"))
  generator_version <- quicknet_method_backend("bootnet", exports = "ggmGenerator")
  if (is.null(fit) == is.null(network)) stop("Supply exactly one of fit or network.", call. = FALSE)
  if (!quicknet_is_positive_integer(n) || !quicknet_is_positive_integer(nsim) || nsim < 2L) {
    stop("n and nsim must be positive integers, with at least two attempts per batch.", call. = FALSE)
  }
  quicknet_method_alpha(specificity)
  source <- control$design_source %||% "unspecified"
  if (!is.null(fit)) {
    if (!inherits(fit, "quicknet_fit") || !fit$model %in% c("confirmatory_ggm", "EBICglasso")) {
      stop("Supported fits are confirmatory GGM and EBICglasso.", call. = FALSE)
    }
    if (fit$model == "EBICglasso") {
      k <- quicknet_landscape_matrix(fit$fit$results$optwi)
      k <- (k + t(k)) / 2
      network <- -stats::cov2cor(k)
      dimnames(network) <- dimnames(fit$graph)
      source <- "data_selected"
      mask <- fit$graph != 0
    } else {
      if (!is.null(quicknet_psych_fit_problem(fit$fit$model))) stop("The fitted GGM is invalid.", call. = FALSE)
      network <- psychonetrics::getmatrix(fit$fit$model, "omega")
      dimnames(network) <- dimnames(fit$graph)
      mask <- fit$fit$template != 0
    }
    diag(network) <- 0
  } else {
    mask <- network != 0
  }
  if (!source %in% c("prespecified", "data_selected", "unspecified")) {
    stop("design_source must be prespecified, data_selected or unspecified.", call. = FALSE)
  }
  network <- quicknet_landscape_matrix(network, symmetric = TRUE)
  p <- nrow(network)
  if (n <= p || p < 3L || any(diag(network) != 0) || any(abs(network) >= 1)) {
    stop("Supply at least three variables, n greater than p and valid partial correlations.", call. = FALSE)
  }
  nodes <- colnames(network) %||% paste0("x", seq_len(p))
  if (anyNA(nodes) || anyDuplicated(nodes) ||
      (!is.null(rownames(network)) && !identical(rownames(network), nodes))) {
    stop("Network names must be unique and aligned.", call. = FALSE)
  }
  dimnames(network) <- dimnames(mask) <- list(nodes, nodes)
  diag(mask) <- FALSE
  if (!isSymmetric(unname(mask)) || all(mask[upper.tri(mask)]) || any(network[!mask] != 0)) {
    stop("Fit support must contain all base generating edges and at least one fixed-zero edge.", call. = FALSE)
  }
  models <- list(calibration = network, validation = network)
  if (!is.null(misspecification)) {
    if (!is.data.frame(misspecification) || !nrow(misspecification) ||
        !all(c("from", "to", "weight") %in% names(misspecification)) ||
        !is.numeric(misspecification$weight) || any(!is.finite(misspecification$weight)) ||
        any(misspecification$weight == 0) || any(abs(misspecification$weight) >= 1)) {
      stop("misspecification must describe nonzero omitted edges with from, to and weight.", call. = FALSE)
    }
    from <- match(misspecification$from, nodes)
    to <- match(misspecification$to, nodes)
    scenario <- as.character(misspecification$scenario %||% rep("omitted", length(from)))
    if (anyNA(c(from, to)) || any(from == to) || any(mask[cbind(from, to)]) ||
        anyNA(scenario) || any(!nzchar(scenario)) || any(scenario %in% names(models)) ||
        anyDuplicated(data.frame(scenario, a = pmin(from, to), b = pmax(from, to)))) {
      stop("Omitted edges must be unique fixed-zero pairs and use distinct scenario labels.", call. = FALSE)
    }
    for (name in unique(scenario)) {
      i <- which(scenario == name)
      a <- network
      a[cbind(from[i], to[i])] <- a[cbind(to[i], from[i])] <- misspecification$weight[i]
      models[[name]] <- a
    }
  }
  for (name in names(models)) {
    if (inherits(try(chol(diag(p) - models[[name]]), silent = TRUE), "try-error")) {
      stop("Generating precision is not positive definite for scenario '", name, "'.", call. = FALSE)
    }
  }
  generator <- bootnet::ggmGenerator(ordinal = FALSE, skewFactor = 1, missing = 0)
  metrics <- c("cfi", "tli", "rmsea", "srmr")
  draws <- quicknet_method_seed(seed, do.call(rbind, lapply(names(models), function(name) {
    do.call(rbind, lapply(seq_len(nsim), function(replication) {
      d <- as.data.frame(generator(n = n, input = models[[name]]))
      if (nrow(d) != n || ncol(d) != p) stop("The generator returned a different data shape.", call. = FALSE)
      names(d) <- nodes
      run <- quicknet_method_capture(psychonetrics::runmodel(psychonetrics::ggm(d, vars = nodes,
        omega = mask * 1, estimator = "ML", verbose = FALSE), verbose = FALSE, addMIs = FALSE))
      failure <- run$error %||% quicknet_psych_fit_problem(run$value)
      vals <- vapply(metrics, function(m) {
        x <- if (is.null(failure)) run$value@fitmeasures[[m]]
        if (length(x) == 1L && is.finite(x)) x else NA_real_
      }, numeric(1))
      data.frame(scenario = name, replication = replication, n = nrow(d), fit_success = is.null(failure),
        failure = failure %||% NA_character_, warnings = paste(run$warnings, collapse = " | "),
        as.list(vals), row.names = NULL)
    }))
  })))
  reference <- draws[draws$scenario == "calibration", , drop = FALSE]
  tab <- do.call(rbind, lapply(metrics, function(m) {
    higher <- m %in% c("cfi", "tli")
    finite <- is.finite(reference[[m]])
    q <- if (higher) 1 - specificity else specificity
    values <- sort(reference[[m]][finite])
    n_calibrate <- length(values)
    cutoff <- if (n_calibrate > 1L) stats::quantile(values, q, type = 1L, names = FALSE) else NA_real_
    rank <- stats::qbinom(c(.025, .975), size = n_calibrate, prob = q) + c(1L, 2L)
    band <- if (n_calibrate > 1L) c(-Inf, values, Inf)[rank] else rep(NA_real_, 2L)
    do.call(rbind, lapply(setdiff(names(models), "calibration"), function(name) {
      d <- draws[draws$scenario == name, , drop = FALSE]
      valid <- is.finite(d[[m]]) & is.finite(cutoff)
      passes <- if (higher) d[[m]] >= cutoff else d[[m]] <= cutoff
      success <- sum(if (name == "validation") passes[valid] else !passes[valid])
      total <- sum(valid)
      interval <- quicknet_method_binomial(success, total)
      data.frame(label = paste(m, name), index = m, scenario = name, cutoff = cutoff,
        cutoff_lower = band[1L], cutoff_upper = band[2L],
        higher_is_better = higher, estimand = if (name == "validation") "specificity" else "sensitivity",
        attempts = nrow(d), fit_success = sum(d$fit_success), valid_statistic = sum(is.finite(d[[m]])),
        decision_available = total, calibration_defined = sum(finite),
        rate = interval[1L], mcse = interval[2L], lower = interval[3L], upper = interval[4L])
    }))
  }))
  quicknet_method_result("GGM fit calibration", tab,
    status = if (!any(is.finite(tab$cutoff))) "failed" else if (any(!draws$fit_success) ||
      any(tab$decision_available < tab$attempts)) "partial" else "ok",
    draws = draws, generating_networks = models, fit_support = mask, misspecification = misspecification,
    settings = list(n = n, nsim = nsim, seed = seed, specificity = specificity, quantile_type = 1L,
                    design_source = source, implementation = "quickNet", cores = 1L),
    backend = list(fit = backend, generator = generator_version))
}

quicknet_method_binomial <- function(success, total) {
  if (total == 0L) return(rep(NA_real_, 4L))
  rate <- success / total
  c(rate, sqrt(rate * (1 - rate) / total), unname(stats::binom.test(success, total)$conf.int))
}
