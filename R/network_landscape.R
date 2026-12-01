#' Exact Ising and analytic Gaussian VAR score landscapes
#'
#' @param fit A supported quickNet fit or a named parameter list. Ising
#'   lists specify omega, tau, beta and optionally responses. Gaussian
#'   VAR lists specify B, Sigma and exactly one of mu (stationary mean)
#'   or nu (intercept).
#' @param level Within-person layer for a Gaussian VAR.
#' @param score Optional node weights. Ising weights must be integers.
#' @param split Optional increasing score boundaries. Each boundary
#'   belongs to the region on its left.
#' @param scale Ising potential scale, neglogp or beta_scaled.
#' @param control List with exact_max_nodes for binary enumeration.
#' @return An analysis with a probability table or Gaussian score moments.
#' @details Direct enumeration defaults to 20 nodes. The Gaussian result
#'   refers to the stationary repeated conditional model at lag 1.
#'   The Ising probabilities refer to the untruncated fitted population.
#' @references Hoekstra et al. (2026), mapping dynamics of idiographic network
#'   models, \doi{10.3758/s13428-026-03009-w}.
#'   Cui et al. (2026), quantifying stability landscapes of psychological
#'   networks, \url{https://pmc.ncbi.nlm.nih.gov/articles/PMC12923465/}.
#' @examples
#' NetworkLandscape(list(omega = matrix(0, 2, 2), tau = c(0, 0), beta = 1))
#' @export
NetworkLandscape <- function(fit, level = "within", score = NULL, split = NULL,
                             scale = c("neglogp", "beta_scaled"), control = list()) {
  scale <- match.arg(scale)
  control <- quicknet_method_control(control, list(exact_max_nodes = 20L))
  if (!quicknet_is_positive_integer(control$exact_max_nodes) || control$exact_max_nodes > 24L) {
    stop("exact_max_nodes must be between 1 and 24.", call. = FALSE)
  }
  if (!is.null(split) && (!is.numeric(split) || any(!is.finite(split)) ||
      is.unsorted(split, strictly = TRUE))) stop("split must contain increasing finite boundaries.", call. = FALSE)
  native <- quicknet_landscape_parameters(fit)
  if (!is.null(native$omega)) {
    return(quicknet_ising_landscape(native, score, split, scale, control$exact_max_nodes))
  }
  if (!identical(level, "within") || scale != "neglogp") {
    stop("The Gaussian landscape supports the within-person score distribution.", call. = FALSE)
  }
  quicknet_gaussian_landscape(native, score, split)
}

quicknet_landscape_parameters <- function(fit) {
  if (!inherits(fit, "quicknet_fit")) {
    if (!is.list(fit)) stop("Supply a fitted network or an explicit parameter list.", call. = FALSE)
    return(fit)
  }
  if (quicknet_is_ising_model(fit$model)) {
    tau <- stats::setNames(fit$nodes$threshold, fit$nodes$node)
    beta <- if (fit$model == "confirmatory_ising") quicknet_nira_extract_confirmatory_beta(fit) else 1
    if (!is.null(quicknet_fit_failure_reason(fit))) stop("The fitted Ising network is invalid.", call. = FALSE)
    return(list(omega = fit$graph, tau = tau, beta = beta,
                responses = fit$meta$responses %||% c(0, 1), source = fit$model))
  }
  if (fit$model == "graphicalVAR") {
    a <- fit$fit$fixedResults
    p <- length(fit$meta$vars)
    if (!isTRUE(fit$meta$centerWithin) || is.null(a$beta) || is.null(a$kappa) ||
        !identical(dim(a$beta), c(p, p + 1L))) {
      stop("This graphicalVAR fit lacks a documented centered Gaussian VAR layer.", call. = FALSE)
    }
    b <- a$beta[, -1L, drop = FALSE]
    dimnames(b) <- dimnames(a$kappa)
    return(list(B = b, Sigma = solve(a$kappa), nu = a$beta[, 1L],
                source = "graphicalVAR fixed, within centered"))
  }
  if (fit$model == "psychonetrics_gvar") {
    quicknet_method_backend("psychonetrics", exports = "getmatrix")
    a <- fit$fit$model
    if (!is.null(quicknet_psych_fit_problem(a))) stop("The fitted GVAR is invalid.", call. = FALSE)
    b <- psychonetrics::getmatrix(a, "beta")
    mu <- as.numeric(psychonetrics::getmatrix(a, "mu"))
    p <- nrow(b)
    nodes <- fit$meta$vars %||% colnames(fit$networks$temporal)
    labels <- as.character(a@sample@variables$label)
    current <- match(nodes, labels)
    previous <- match(paste0(nodes, "_lag1"), labels)
    if (length(mu) == 2L * p && length(nodes) == p && length(labels) == length(mu) &&
        !anyDuplicated(labels) && all(!is.na(c(current, previous)))) {
      # Resolve the two slices by labels. In 0.17.8 the lagged slice precedes
      # the current slice, and both can have different fitted means.
      dimnames(b) <- list(nodes, nodes)
      nu <- mu[current] - drop(b %*% mu[previous])
      return(list(B = b, Sigma = psychonetrics::getmatrix(a, "sigma_zeta"), nu = nu,
                  source = "psychonetrics var1 repeated conditional model"))
    }
    stop("This psychonetrics fit does not expose a verified VAR mean layout.", call. = FALSE)
  }
  stop("This fit does not expose a supported Ising or within-person Gaussian VAR layer.", call. = FALSE)
}

quicknet_landscape_matrix <- function(x, symmetric = FALSE) {
  if (!is.matrix(x) || !is.numeric(x) || nrow(x) != ncol(x) || nrow(x) == 0 ||
      any(!is.finite(x)) || (symmetric && !isSymmetric(unname(x)))) {
    stop("A finite square parameter matrix is required.", call. = FALSE)
  }
  if (!is.null(rownames(x)) && !is.null(colnames(x)) &&
      !identical(rownames(x), colnames(x))) stop("Parameter matrix node names must be aligned.", call. = FALSE)
  x
}

quicknet_landscape_score <- function(score, mat, integer = FALSE) {
  p <- nrow(mat)
  score <- score %||% rep(1, p)
  if (!is.null(names(score))) {
    if (is.null(colnames(mat)) || anyDuplicated(names(score)) ||
        !setequal(names(score), colnames(mat))) stop("Named score weights must match the nodes.", call. = FALSE)
    score <- score[colnames(mat)]
  }
  if (!is.numeric(score) || length(score) != p || any(!is.finite(score)) ||
      !any(score != 0) || (integer && any(score != trunc(score)))) {
    stop("Supply one valid score weight per node and at least one nonzero weight.", call. = FALSE)
  }
  score
}

quicknet_landscape_regions <- function(split, probability) {
  if (!length(split)) return(NULL)
  bounds <- c(-Inf, split, Inf)
  masses <- vapply(seq_len(length(bounds) - 1L), function(i) {
    probability(bounds[i], bounds[i + 1L])
  }, numeric(1))
  data.frame(lower_open = utils::head(bounds, -1L), upper_closed = utils::tail(bounds, -1L), probability = masses)
}

quicknet_ising_landscape <- function(fit, score, split, scale, max_nodes) {
  w <- quicknet_landscape_matrix(fit$omega, symmetric = TRUE)
  p <- nrow(w)
  if (p > max_nodes) stop("Exact Ising state limit exceeded.", call. = FALSE)
  tau <- fit$tau
  beta <- fit$beta
  responses <- fit$responses %||% c(0, 1)
  if (!all(diag(w) == 0) || !is.numeric(tau) || length(tau) != p || any(!is.finite(tau)) ||
      !is.numeric(beta) || length(beta) != 1L || !is.finite(beta) || beta <= 0 ||
      !is.numeric(responses) || length(responses) != 2L ||
      !(identical(as.numeric(responses), c(0, 1)) || identical(as.numeric(responses), c(-1, 1)))) {
    stop("Supply zero-diagonal Ising weights, finite thresholds, positive beta and 0/1 or -1/+1 coding.",
         call. = FALSE)
  }
  if (!is.null(names(tau))) {
    if (!setequal(names(tau), colnames(w)) || anyDuplicated(names(tau))) stop("Threshold names must match the nodes.", call. = FALSE)
    tau <- tau[colnames(w)]
  }
  a <- quicknet_landscape_score(score, w, integer = TRUE)
  if (sum(abs(a)) > .Machine$integer.max) stop("Score weights exceed the exact integer score range.", call. = FALSE)
  log_add <- function(x, y) {
    upper <- pmax(x, y)
    finite <- is.finite(upper)
    upper[finite] <- upper[finite] + log1p(exp(pmin(x[finite], y[finite]) - upper[finite]))
    upper
  }
  # Aggregate by attainable score without storing the full state space.
  mass <- numeric()
  log_scale <- -Inf
  w[lower.tri(w)] <- 0
  for (first in seq.int(0, 2^p - 1, by = 32768L)) {
    ids <- seq.int(first, min(first + 32768L, 2^p) - 1)
    state <- matrix(responses[quicknet_binary_state_block(ids, p) + 1L], ncol = p)
    logw <- beta * (drop(state %*% tau) + rowSums((state %*% w) * state))
    if (any(!is.finite(logw))) stop("Ising log weights overflowed.", call. = FALSE)
    top <- max(log_scale, max(logw))
    mass <- mass + (log_scale - top)
    logw <- logw - top
    log_scale <- top
    score_key <- as.character(as.integer(drop(state %*% a)))
    cells <- split(logw, score_key)
    block <- vapply(cells, function(v) {
      hi <- max(v)
      if (is.finite(hi)) hi + log(sum(exp(v - hi))) else -Inf
    }, numeric(1))
    old <- intersect(names(mass), names(block))
    mass[old] <- log_add(mass[old], block[old])
    mass <- c(mass, block[setdiff(names(block), old)])
  }
  ord <- order(as.numeric(names(mass)))
  scores <- as.numeric(names(mass))[ord]
  lmass <- mass[ord]
  logp <- lmass - log(sum(exp(lmass)))
  potential <- -logp / if (scale == "beta_scaled") beta else 1
  prob <- exp(logp)
  plateaus <- rle(round(logp, 12))
  ends <- cumsum(plateaus$lengths)
  peak <- which(plateaus$values > c(-Inf, utils::head(plateaus$values, -1L)) &
                plateaus$values > c(utils::tail(plateaus$values, -1L), -Inf))
  starts <- ends - plateaus$lengths + 1L
  modes <- data.frame(score_start = scores[starts[peak]], score_end = scores[ends[peak]],
    potential = unname(potential[starts[peak]]))
  barriers <- if (length(peak) > 1L) do.call(rbind, lapply(seq_len(length(peak) - 1L), function(i) {
    from <- ends[peak[i]]
    to <- starts[peak[i + 1L]]
    j <- from + which.max(potential[from:to]) - 1L
    data.frame(from = scores[from], to = scores[to], saddle = scores[j],
      rise_from = unname(potential[j] - potential[from]), rise_to = unname(potential[j] - potential[to]))
  }))
  quicknet_method_result("Network landscape",
    data.frame(score = scores, probability = unname(prob), log_probability = unname(logp),
               potential = unname(potential)), kind = "Ising", scale = scale, modes = modes,
    barriers = barriers, regions = quicknet_landscape_regions(split, function(l, u) sum(prob[scores > l & scores <= u])),
    settings = list(states = 2^p, beta = beta, responses = responses, score = a, source = fit$source))
}

quicknet_gaussian_landscape <- function(fit, score, split) {
  b <- quicknet_landscape_matrix(fit$B)
  s <- quicknet_landscape_matrix(fit$Sigma, symmetric = TRUE)
  if (!identical(dim(b), dim(s)) || inherits(try(chol(s), silent = TRUE), "try-error")) {
    stop("Sigma must be a positive-definite innovation covariance aligned with B.", call. = FALSE)
  }
  if (!is.null(dimnames(s)) && !is.null(dimnames(b)) && !identical(dimnames(s), dimnames(b))) {
    stop("B and Sigma must use the same node order.", call. = FALSE)
  }
  radius <- max(Mod(eigen(b, only.values = TRUE)$values))
  if (radius >= 1) stop("The within-person VAR is not dynamically stable.", call. = FALSE)
  nu <- fit$nu
  mu <- fit$mu
  if (is.null(mu) == is.null(nu)) stop("Supply exactly one of stationary mean mu or intercept nu.", call. = FALSE)
  vec <- mu %||% nu
  if (!is.numeric(vec) || length(vec) != nrow(b) || any(!is.finite(vec))) stop("Invalid VAR location.", call. = FALSE)
  if (!is.null(names(vec))) {
    if (anyDuplicated(names(vec)) || !setequal(names(vec), colnames(b))) {
      stop("VAR location names must match the node order.", call. = FALSE)
    }
    vec <- vec[colnames(b)]
  }
  mu <- if (is.null(mu)) solve(diag(nrow(b)) - b, vec) else vec
  v <- s
  power <- b
  for (step in seq_len(80L)) {
    update <- power %*% v %*% t(power)
    v <- v + update
    if (max(abs(update)) <= 1e-12 * max(1, max(abs(v)))) break
    power <- power %*% power
  }
  residual <- max(abs(v - b %*% v %*% t(b) - s))
  if (!is.finite(residual) || residual > 1e-8 * max(1, max(abs(s)))) {
    stop("The stationary covariance failed the Lyapunov residual check.", call. = FALSE)
  }
  a <- quicknet_landscape_score(score, b)
  mean <- sum(a * mu)
  variance <- drop(crossprod(a, v %*% a))
  quicknet_method_result("Network landscape", data.frame(mean = mean, variance = variance,
    mode = mean, spectral_radius = radius, lyapunov_residual = residual), kind = "Gaussian",
    regions = quicknet_landscape_regions(split, function(l, u) {
      stats::pnorm(u, mean, sqrt(variance)) - stats::pnorm(l, mean, sqrt(variance))
    }), stationary_covariance = v, stationary_mean = as.numeric(mu), innovation = s,
    settings = list(level = "within", score = a, source = fit$source,
                    location = if (is.null(nu)) "stationary mean" else "intercept"))
}

quicknet_plot_landscape <- function(x) {
  if (x$kind == "Ising") {
    graphics::plot(x$table$score, x$table$potential, type = "b", xlab = "Score", ylab = x$scale)
  } else {
    mu <- x$table$mean
    sd <- sqrt(x$table$variance)
    grid <- seq(mu - 4 * sd, mu + 4 * sd, length.out = 200)
    graphics::plot(grid, stats::dnorm(grid, mu, sd), type = "l", xlab = "Score", ylab = "Stationary density")
  }
}
