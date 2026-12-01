#' Inspect fitted mlVAR predictions, residuals and simulated trajectories
#'
#' @param fit An mlVAR fit from \code{LongitudinalNet()}.
#' @param subjects Optional participant labels.
#' @param vars Optional subset of fitted variables.
#' @param simulate Request one reconstructed set of trajectories from native mlVAR.
#' @param seed Integer simulation seed.
#' @param control List with scale_back and variance, as in mlVAR.
#' @return An analysis with participant-aligned data and in-sample errors.
#' @details Requires mlVAR 0.7.3 or later. Plotting requires VARcheck.
#'   Time-series diagnostics do not estimate out-of-sample prediction error.
#' @references Haslbeck et al. (2026), visual VAR diagnostics, \doi{10.31234/osf.io/k6uz4_v3}.
#' @examples
#' if (requireNamespace("mlVAR", quietly = TRUE) && utils::packageVersion("mlVAR") >= "0.7.3") {
#'   source(system.file("validation", "epskamp-fixtures.R", package = "quickNet"), local = TRUE)
#'   set.seed(27)
#'   d <- qn_series(24L, 42L, mnet = TRUE) # Gaussian VAR with individual intercepts
#'   fit <- LongitudinalNet(d, qn_nodes, day = "day", beep = "time", model = "mlVAR",
#'                          temporal = "orthogonal", contemporaneous = "orthogonal")
#'   LongitudinalCheck(fit, subjects = 1L)
#' }
#' @export
LongitudinalCheck <- function(fit, subjects = NULL, vars = NULL, simulate = FALSE,
                              seed = 1L, control = list()) {
  backend <- quicknet_method_backend("mlVAR", "0.7.3", "resimulate")
  if (!inherits(fit, "quicknet_fit") || !identical(fit$model, "mlVAR")) {
    stop("Supply a LongitudinalNet(model = 'mlVAR') result.", call. = FALSE)
  }
  control <- quicknet_method_control(control, list(scale_back = TRUE, variance = "model"))
  control$variance <- match.arg(control$variance, c("model", "empirical"))
  if (!is.logical(control$scale_back) || length(control$scale_back) != 1L ||
      is.na(control$scale_back) || !is.logical(simulate) || length(simulate) != 1L || is.na(simulate)) {
    stop("simulate and scale_back must be single logical values.", call. = FALSE)
  }
  raw <- fit$fit
  input <- raw$input
  keys <- c(input$idvar, input$dayvar, input$beepvar)
  original <- input$originalData
  if (is.null(original) || !length(keys)) stop("Original mlVAR row alignment is unavailable.", call. = FALSE)
  vars <- vars %||% input$vars
  labels <- as.character(original[[input$idvar]])
  subjects <- as.character(subjects %||% unique(labels))
  if (!length(vars) || !all(vars %in% input$vars) || anyDuplicated(vars) || !length(subjects) ||
      !all(subjects %in% labels) || anyDuplicated(subjects)) {
    stop("vars and subjects must identify distinct fitted variables and participants.", call. = FALSE)
  }
  pred <- stats::predict(raw, scale_back = control$scale_back, include_ids = TRUE)
  res <- stats::residuals(raw, scale_back = control$scale_back, include_ids = TRUE)
  if (anyDuplicated(original[, keys, drop = FALSE]) ||
      !identical(original[, keys, drop = FALSE], pred[, keys, drop = FALSE]) ||
      !identical(original[, keys, drop = FALSE], res[, keys, drop = FALSE])) {
    stop("Native predictions and residuals cannot be matched uniquely to the fitted rows.", call. = FALSE)
  }
  empirical <- as.matrix(original[, vars, drop = FALSE])
  if (!control$scale_back && isTRUE(input$scaled)) {
    empirical <- sweep(sweep(empirical, 2L, input$scale_means[vars]), 2L, input$scale_sds[vars], "/")
  }
  pred <- as.matrix(pred[, vars, drop = FALSE])
  res <- as.matrix(res[, vars, drop = FALSE])
  valid <- is.finite(pred) & is.finite(res) & is.finite(empirical)
  if (!any(valid) || !isTRUE(all.equal(unname((pred + res)[valid]), unname(empirical[valid]),
                                         tolerance = 1e-7))) {
    stop("Native fitted values and residuals do not reconstruct observed values on this scale.", call. = FALSE)
  }
  day <- original[[input$dayvar %||% ""]] %||% rep(1L, nrow(original))
  beep <- original[[input$beepvar %||% ""]] %||% stats::ave(seq_along(labels), labels, day, FUN = seq_along)
  rows <- split(seq_along(labels), factor(labels, levels = subjects))
  segments <- lapply(rows, function(ind) {
    split(ind, cumsum(c(TRUE, day[ind][-1L] != utils::head(day[ind], -1L) | diff(beep[ind]) != 1)))
  })
  sim <- NULL
  failures <- warnings <- character()
  if (simulate) {
    sim <- empirical * NA_real_
    draws <- quicknet_method_seed(seed, lapply(seq_along(segments), function(i) {
      lapply(segments[[i]], function(ind) {
        a <- quicknet_method_capture(mlVAR::resimulate(raw, scale_back = control$scale_back,
          include_ids = TRUE, nTime = max(length(ind), 2L * max(input$lags) + 2L),
          variance = control$variance))
        a$rows <- ind
        if (is.null(a$error)) {
          a$value <- utils::tail(a$value[as.character(a$value[[input$idvar]]) == subjects[i],
                                         vars, drop = FALSE], length(ind))
          if (nrow(a$value) != length(ind) || any(!is.finite(as.matrix(a$value)))) {
            a$error <- "Native simulated segment has missing or invalid fitted rows."
          }
        }
        a
      })
    }))
    for (a in unlist(draws, recursive = FALSE)) {
      warnings <- c(warnings, a$warnings)
      if (is.null(a$error)) sim[a$rows, ] <- as.matrix(a$value) else failures <- c(failures, a$error)
    }
    sim[is.na(empirical)] <- NA_real_
    if (!any(is.finite(sim))) sim <- NULL
  }
  table <- do.call(rbind, lapply(seq_along(rows), function(i) {
    ind <- rows[[i]]
    do.call(rbind, lapply(seq_along(vars), function(j) {
      use <- ind[valid[ind, j]]
      observed <- empirical[use, j]
      sst <- sum((observed - mean(observed))^2)
      sse <- sum(res[use, j]^2)
      data.frame(subject = subjects[i], variable = vars[j], n = length(use),
                 RMSE = if (length(use)) sqrt(sse / length(use)) else NA_real_,
                 R2 = if (sst > 0) 1 - sse / sst else NA_real_)
    }))
  }))
  selected <- unlist(rows, use.names = FALSE)
  groups <- function(m) lapply(rows, function(ind) m[ind, , drop = FALSE])
  companion <- raw$results$Beta$subject
  stability <- vapply(seq_along(subjects), function(i) {
    idx <- match(subjects[i], as.character(raw$IDs %||% unique(labels)))
    b <- if (!is.na(idx) && idx <= length(companion)) companion[[idx]] else NULL
    if (is.null(b) || length(dim(b)) != 3L || !all(is.finite(b))) return(NA_real_)
    p <- dim(b)[1L]
    k <- max(input$lags)
    co <- array(0, c(p, p, k))
    co[, , input$lags] <- b
    top <- matrix(co, p, p * k)
    cm <- if (k == 1L) top else rbind(top, cbind(diag(p * (k - 1L)), matrix(0, p * (k - 1L), p)))
    max(Mod(eigen(cm, only.values = TRUE)$values))
  }, numeric(1))
  quicknet_method_result("mlVAR diagnostics", table,
    status = if (length(failures)) "partial" else "ok", backend = backend,
    empirical = groups(empirical), predicted = groups(pred), residuals = groups(res),
    simulated = if (!is.null(sim)) groups(sim), segments = segments,
    row_keys = cbind(original[, keys, drop = FALSE], fitted_row = seq_len(nrow(original)),
      input_row = fit$meta$input_order %||% seq_len(nrow(original)))[selected, , drop = FALSE],
    variables = vars, subjects = subjects, simulation_errors = failures, warnings = unique(warnings),
    dynamic_stability = data.frame(subject = subjects, spectral_radius = stability, stable = stability < 1),
    fit_diagnostics = fit$diagnostics, settings = c(control, list(seed = seed, in_sample = TRUE)))
}

quicknet_plot_longitudinal_check <- function(x, subject, ...) {
  quicknet_method_backend("VARcheck", "0.1.1", c("new_var_data", "plot_var_check"))
  if (is.character(subject)) subject <- match(subject, x$subjects)
  if (!quicknet_is_positive_integer(subject) || subject > length(x$subjects)) {
    stop("Select one valid participant index or label.", call. = FALSE)
  }
  lengths <- lengths(x$segments[[subject]])
  ends <- cumsum(lengths)
  with_breaks <- function(m) {
    if (is.null(m)) return(NULL)
    segments <- lapply(seq_along(ends), function(i) {
      a <- m[seq.int(ends[i] - lengths[i] + 1L, ends[i]), , drop = FALSE]
      if (i < length(ends)) rbind(a, rep(NA_real_, ncol(a))) else a
    })
    do.call(rbind, segments)
  }
  sim <- with_breaks(x$simulated[[subject]])
  data <- VARcheck::new_var_data(with_breaks(x$empirical[[subject]]),
    with_breaks(x$predicted[[subject]]), with_breaks(x$residuals[[subject]]),
    simulated = sim, var_names = x$variables)
  args <- list(...)
  args$panels <- args$panels %||% c("data", "residuals", "scatter", if (!is.null(sim)) "simulated")
  if (is.null(sim)) args$panels <- setdiff(args$panels, "simulated")
  do.call(VARcheck::plot_var_check, c(list(data = data), args))
}
