quicknet_mnet <- function(data, vars, idvar, timevar, dayvar, beepvar, groups, control) {
  backend <- quicknet_method_backend("mnet", "0.1.4", "mlVAR_GC")
  mlvar <- quicknet_method_backend("mlVAR", "0.7.3", "mlVAR")
  quicknet_method_backend("callr", exports = "r")
  settings <- quicknet_method_control(control, list(paired = FALSE, permutations = 199L,
    seed = 1L, target = "fixed", model_control = list()))
  if (is.null(groups)) stop("mnet requires a known group or condition column.", call. = FALSE)
  if (!is.logical(settings$paired) || length(settings$paired) != 1L || is.na(settings$paired) ||
      !quicknet_is_positive_integer(settings$permutations) || settings$permutations < 2L) {
    stop("Specify a logical paired flag and at least two permutations.", call. = FALSE)
  }
  target <- match.arg(settings$target, c("fixed", "temporal", "contemporaneous"))
  model <- quicknet_method_control(settings$model_control, list(estimator = "lmer",
    temporal = "orthogonal", contemporaneous = "orthogonal", scale = FALSE))
  model$estimator <- match.arg(model$estimator, c("lmer", "default"))
  model$temporal <- match.arg(model$temporal, c("orthogonal", "correlated"))
  model$contemporaneous <- match.arg(model$contemporaneous, c("orthogonal", "correlated"))
  if (!is.logical(model$scale) || length(model$scale) != 1L || is.na(model$scale)) {
    stop("model_control$scale must be a single logical value.", call. = FALSE)
  }
  prep <- quicknet_compare_series(data, vars, idvar, timevar, dayvar, beepvar, groups,
                                 paired = settings$paired)
  if (nrow(prep$sample) != 2L || any(prep$sample$participants <= length(vars))) {
    stop("mnet requires exactly two groups, each with more participants than variables.", call. = FALSE)
  }
  code <- stats::setNames(seq_along(prep$groups), prep$groups)
  prep$data[[groups]] <- unname(code[as.character(prep$data[[groups]])])
  if (is.null(prep$day)) {
    if (".quicknet_day" %in% c(vars, idvar, groups, prep$beep)) {
      stop("Reserved design key .quicknet_day.", call. = FALSE)
    }
    prep$day <- ".quicknet_day"
    prep$data[[prep$day]] <- 1L
  }
  args <- c(list(data = prep$data, vars = vars, idvar = idvar, dayvar = prep$day,
    beepvar = prep$beep, groups = groups, paired = settings$paired,
    test = "permutation", nCores = 1L, nP = settings$permutations,
    saveModels = TRUE, saveEmpModels = TRUE, verbose = FALSE, pbar = FALSE), model)
  if (!all(names(args) %in% names(formals(mnet::mlVAR_GC)))) {
    stop("The installed mlVAR_GC interface does not expose the checked permutation controls.", call. = FALSE)
  }
  # Isolate foreach registration and random number state from the caller.
  fit <- quicknet_method_seed(settings$seed, quicknet_method_capture(callr::r(
    function(args, seed, fit_status) {
      RNGkind("Mersenne-Twister", "Inversion", "Rejection")
      set.seed(seed)
      notes <- character()
      a <- tryCatch(withCallingHandlers(do.call(mnet::mlVAR_GC, args), warning = function(w) {
        notes <<- c(notes, conditionMessage(w))
        invokeRestart("muffleWarning")
      }), error = identity)
      if (inherits(a, "error")) return(list(error = conditionMessage(a), notes = unique(notes)))
      perm <- vapply(a$Models, fit_status, character(1))
      empirical <- fit_status(a$EmpModels)
      a$Models <- NULL
      list(native = a, perm = perm, empirical = empirical, notes = unique(notes))
    }, args = list(args, settings$seed, quicknet_mnet_fit_status), libpath = .libPaths())))
  result <- fit$value
  native <- result$native
  perm <- result$perm
  error <- fit$error %||% result$error
  expected_draws <- seq_len(settings$permutations)
  draws <- data.frame(draw = expected_draws, attempted = TRUE, fit_status = "unavailable")
  if (length(perm) == length(expected_draws)) draws$fit_status <- unname(perm)
  valid_fit <- draws$fit_status %in% c("ok", "singular")
  emp_ok <- (result$empirical %||% "") %in% c("ok", "singular")
  size <- length(vars)
  indices <- which(matrix(TRUE, size, size), arr.ind = TRUE)
  indices <- list(Lagged_fixed = indices, Contemp_fixed = indices[indices[, 1L] > indices[, 2L], , drop = FALSE])
  scales <- c(Lagged_fixed = "Lag-1 node regression coefficient",
              Contemp_fixed = "Mean of the two nodewise regression coefficients")
  layers <- switch(target, fixed = names(indices), temporal = names(indices)[1L],
                   contemporaneous = names(indices)[2L])
  table <- do.call(rbind, lapply(layers, function(layer) {
    ij <- indices[[layer]]
    pairs <- lapply(seq_len(nrow(ij)), function(k) {
      i <- ij[k, 1L]
      j <- ij[k, 2L]
      diff <- if (is.null(native)) NA_real_ else if (layer == "Lagged_fixed")
        native$EmpDiffs[[layer]][i, j, 1L] else native$EmpDiffs[[layer]][i, j]
      nul <- if (is.null(native)) rep(NA_real_, length(expected_draws)) else native$SampDist[[layer]][i, j, ]
      valid <- valid_fit & is.finite(nul)
      p_mc <- if (emp_ok && is.finite(diff) && all(valid)) {
        (1 + sum(abs(nul) >= abs(diff))) / (1 + length(nul))
      } else NA_real_
      data.frame(label = paste(layer, vars[i], vars[j]), layer = layer, target = vars[i], source = vars[j],
        difference = diff, p_native = if (is.null(native)) NA_real_ else native$Pval[[layer]][i, j],
        p_mc = p_mc, valid_permutations = sum(valid), undef_permutations = sum(valid_fit & !is.finite(nul)),
        scale = unname(scales[layer]), row.names = NULL)
    })
    do.call(rbind, pairs)
  }))
  group_models <- if (!is.null(native)) stats::setNames(native$EmpModels, prep$groups)
  if (!is.null(native)) native$EmpModels <- NULL
  quicknet_method_result("mnet", table,
    status = if (!is.null(error) || !emp_ok) "failed" else if (anyNA(table$p_mc)) "partial" else "experimental",
    models = group_models, native = native, sample = prep$sample, nodes = vars,
    group_code = code, resampling = draws, attempted = length(expected_draws),
    fit_success = sum(valid_fit), empirical_status = result$empirical, failed_or_unavailable = sum(!valid_fit),
    backend = list(mnet = backend, mlVAR = mlvar), settings = list(paired = settings$paired,
      permutations = settings$permutations, seed = settings$seed, target = target,
      model_control = model, lag = 1L, parallel = FALSE, rng = "Mersenne-Twister/Inversion/Rejection",
      permutation_unit = if (settings$paired) "Conditions within each participant" else "Whole participants",
      p_native = "Strict greater-than, as returned by mnet",
      p_mc = "Random draws with replacement, identity possible, ties included and one observed statistic added"),
    warnings = unique(c(fit$warnings, result$notes)), error = error,
    interpretation = "Experimental fixed effects. Permutation exchangeability must hold for the supplied design. No multiplicity adjustment.")
}

quicknet_mnet_fit_status <- function(fits) {
  if (length(fits) != 2L) return("unavailable")
  singular <- FALSE
  for (f in fits) {
    models <- c(f$output$temporal, f$output$contemporaneous)
    if (!length(models)) return("unavailable")
    for (x in models) {
      if (!inherits(x, "merMod")) next
      conv <- x@optinfo$conv
      messages <- conv$lme4$messages
      boundary <- grepl("boundary \\(singular\\)", messages)
      singular <- singular || any(boundary)
      if (any(conv$opt != 0) || any(!boundary)) return("nonconverged")
    }
  }
  if (singular) "singular" else "ok"
}
