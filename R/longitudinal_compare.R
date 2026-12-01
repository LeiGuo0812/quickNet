#' Compare known longitudinal network groups
#'
#' @param data Original long-format observations.
#' @param vars Network node columns.
#' @param idvar Participant or time-series column.
#' @param timevar Wave or consecutive occasion index when a single time column is available.
#' @param dayvar,beepvar Optional day and within-day columns for time series.
#' @param groups Column with known group or condition labels. Use participant
#'   or series labels in idvar for individual IVPP and INIT.
#' @param design Panel, individual time_series, or multilevel intensive data.
#' @param method IVPP, mnet, or INIT.
#' @param control Named method controls. IVPP and INIT allow structure, target,
#'   criterion, alpha, prune_alpha, model_control and run_control. IVPP additionally
#'   accepts partial_prune, other_layer, on_global and partial_control.
#'   mnet controls include paired, permutations, seed, target and model_control.
#' @return An analysis with comparisons or permutation estimates, native models,
#'   group sizes, missing-data and constraint information.
#' @details IVPP and INIT use ordinary FIML from psychonetrics. IVPP compares
#'   the two constrained layers under both conditions for the other layer.
#'   Selecting a common sparse support or releasing edges is exploratory.
#'   mnet inference is experimental for fixed lag-1 and contemporaneous effects.
#'   P-values from individual-series likelihood comparisons are sensitive to
#'   the time-series sampling design. Sparse and partial results are conditional
#'   on model selection. IVPP and INIT require psychonetrics 0.17.8 or later.
#'   mnet requires mnet 0.1.4, mlVAR 0.7.3 and callr.
#' @references Du, Johnson and Epskamp (2026), Invariance Partial Pruning,
#'   \doi{10.1037/met0000824}.
#'   Hoekstra et al., Individual Network Invariance Test, \doi{10.1037/met0000638}.
#'   Haslbeck, Epskamp and Waldorp (2025), mnet, \doi{10.3758/s13428-024-02541-x}.
#' @examples
#' source(system.file("validation", "epskamp-fixtures.R", package = "quickNet"), local = TRUE)
#' set.seed(42)
#' if (requireNamespace("psychonetrics", quietly = TRUE) &&
#'     utils::packageVersion("psychonetrics") >= "0.17.8") {
#'   panel <- qn_panel_groups(scenario = "temporal")
#'   LongitudinalCompare(panel, qn_nodes, "id", "time", groups = "group")
#'   series <- qn_series(scenario = "equal")
#'   LongitudinalCompare(series, qn_nodes, "id", "time", design = "time_series", method = "init")
#' }
#' if (requireNamespace("mnet", quietly = TRUE) && requireNamespace("callr", quietly = TRUE) &&
#'     requireNamespace("mlVAR", quietly = TRUE) &&
#'     utils::packageVersion("mnet") >= "0.1.4" && utils::packageVersion("mlVAR") >= "0.7.3") {
#'   esm <- qn_series(24L, time = 45L, mnet = TRUE) # Equal population fixed effects
#'   LongitudinalCompare(esm, qn_nodes, "id", "time", groups = "group",
#'     design = "intensive", method = "mnet", control = list(permutations = 2L))
#' }
#' @export
LongitudinalCompare <- function(data, vars, idvar, timevar = NULL, dayvar = NULL,
                                beepvar = NULL, groups = NULL,
                                design = c("panel", "time_series", "intensive"),
                                method = c("ivpp", "mnet", "init"), control = list()) {
  design <- match.arg(design)
  method <- match.arg(method)
  if (method == "mnet") {
    if (design != "intensive") stop("mnet requires a multi-participant intensive design.", call. = FALSE)
    return(quicknet_mnet(data, vars, idvar, timevar, dayvar, beepvar, groups, control))
  }
  if (!design %in% c("panel", "time_series") || (method == "init" && design != "time_series")) {
    stop("IVPP supports panel and individual series. INIT requires individual series.", call. = FALSE)
  }
  if (design == "panel" && (is.null(groups) || is.null(timevar) ||
      !is.null(dayvar) || !is.null(beepvar))) {
    stop("Panel IVPP requires a group column and one ordered wave column.", call. = FALSE)
  }
  if (design == "time_series" && !is.null(groups)) {
    stop("Individual networks use idvar as the series grouping key.", call. = FALSE)
  }
  backend <- quicknet_method_backend("psychonetrics", "0.17.8", c("gvar", "ml_gvar",
    "runmodel", "groupequal", "groupfree", "prune", "unionmodel", "partialprune"))
  options <- quicknet_method_control(control, list(structure = "saturated", target = "overall",
    criterion = NULL, alpha = .05, prune_alpha = .01, model_control = list(), run_control = list(),
    partial_prune = FALSE, other_layer = NULL, on_global = "always", partial_control = list()))
  if (!is.logical(options$partial_prune) || length(options$partial_prune) != 1L ||
      is.na(options$partial_prune)) stop("partial_prune must be a single logical value.", call. = FALSE)
  structure <- match.arg(options$structure, c("saturated", "pruned"))
  target <- match.arg(options$target, c("overall", "temporal", "contemporaneous"))
  criterion <- match.arg(options$criterion %||% if (method == "init" && structure == "saturated") "AIC" else "BIC",
    c("Chisq", "AIC", "BIC"))
  quicknet_method_alpha(options$alpha)
  quicknet_method_alpha(options$prune_alpha)
  if (method == "init" && (isTRUE(options$partial_prune) || length(options$partial_control))) {
    stop("INIT supports overall constrained-model comparisons.", call. = FALSE)
  }
  other <- if (!is.null(options$other_layer)) match.arg(options$other_layer, c("free", "equal")) else NULL
  if (isTRUE(options$partial_prune) && target != "overall" && is.null(other)) {
    stop("Specify other_layer for a single-layer partial pruning search.", call. = FALSE)
  }
  if (isTRUE(options$partial_prune) && target != "overall" && other == "free") {
    stop("The supported single-layer partial pruning search holds the other layer equal.", call. = FALSE)
  }
  gate <- match.arg(options$on_global, c("always", "if_rejected"))
  prep <- quicknet_compare_series(data, vars, idvar, timevar, dayvar, beepvar, groups,
                                 panel = design == "panel")
  layers <- c(temporal = "beta",
              contemporaneous = if (design == "panel") "omega_zeta_within" else "omega_zeta")
  f <- if (design == "panel") psychonetrics::ml_gvar else psychonetrics::gvar
  allowed <- c("optimizer", "storedata", "standardize", "baseline_saturated")
  if (!is.list(options$model_control) || !all(names(options$model_control) %in% allowed)) {
    stop("model_control accepts optimizer, storedata, standardize and baseline_saturated.", call. = FALSE)
  }
  aux <- quicknet_method_control(options$model_control, list(optimizer = NULL, storedata = FALSE,
    standardize = "none", baseline_saturated = TRUE))
  aux <- quicknet_drop_nulls(aux)
  args <- c(list(data = prep$data, vars = vars, groups = groups %||% idvar,
                 estimator = "FIML", verbose = FALSE),
    if (design == "panel") list(idvar = idvar, beepvar = timevar, between = "chol") else
      quicknet_drop_nulls(list(dayvar = prep$day, beepvar = prep$beep)), aux)
  run_control <- quicknet_backend_args(options$run_control, psychonetrics::runmodel,
                                      reserved = c("x", "verbose"))
  run <- function(x) do.call(psychonetrics::runmodel, c(list(x = x, verbose = FALSE), run_control))
  fits <- list()
  stage <- function(name, expr) {
    item <- quicknet_method_capture(expr)
    item$error <- item$error %||% quicknet_psych_fit_problem(item$value)
    fits[[name]] <<- item
    if (is.null(item$error)) item$value
  }
  saturated <- stage("saturated_free", run(do.call(f, args)))
  free <- saturated
  if (!is.null(free) && structure == "pruned") {
    free <- stage("union_free", {
      pruned <- psychonetrics::prune(saturated, alpha = options$prune_alpha, matrices = unname(layers),
        recursive = FALSE, runmodel = TRUE, verbose = FALSE)
      union <- psychonetrics::unionmodel(pruned, matrices = unname(layers), runmodel = FALSE, verbose = FALSE)
      for (m in layers) union <- psychonetrics::groupfree(union, matrix = m, runmodel = FALSE, verbose = FALSE)
      union <- run(union)
      quicknet_check_union_support(union, layers)
      union
    })
  }
  models <- list(free = free, temporal_equal = NULL, contemporaneous_equal = NULL, both_equal = NULL)
  if (!is.null(free)) {
    models$temporal_equal <- stage("temporal_equal", quicknet_equal_matrices(free, layers[1L], run))
    models$contemporaneous_equal <- stage("contemporaneous_equal", quicknet_equal_matrices(free, layers[2L], run))
    models$both_equal <- stage("both_equal", quicknet_equal_matrices(free, layers, run))
  }
  pairs <- list(overall = c("free", "both_equal"), temporal_free = c("free", "temporal_equal"),
    temporal_given_contemporaneous = c("contemporaneous_equal", "both_equal"),
    contemporaneous_free = c("free", "contemporaneous_equal"),
    contemporaneous_given_temporal = c("temporal_equal", "both_equal"))
  comp <- lapply(pairs, function(pair) quicknet_psych_compare(models[[pair[1L]]], models[[pair[2L]]]))
  tab <- do.call(rbind, lapply(names(pairs), function(nm) {
    data.frame(label = nm, unconstrained = pairs[[nm]][1L], constrained = pairs[[nm]][2L],
      comp[[nm]], row.names = NULL)
  }))
  delta <- switch(criterion, AIC = tab$delta_AIC, BIC = tab$delta_BIC, Chisq = options$alpha - tab$p_value)
  tab$decision <- ifelse(is.finite(delta), ifelse(delta > 0, "different", "retain equality"), "unavailable")
  primary <- if (target == "overall") "overall" else if (identical(other, "equal")) {
    if (target == "temporal") "temporal_given_contemporaneous" else "contemporaneous_given_temporal"
  } else paste0(target, "_free")
  search <- NULL
  partial_args <- NULL
  if (isTRUE(options$partial_prune) && !is.null(free) &&
      (gate == "always" || tab$decision[match(primary, tab$label)] == "different")) {
    partial_fun <- psychonetrics::partialprune
    matrix_set <- if (target == "overall") layers else layers[target]
    partial_args <- quicknet_backend_args(options$partial_control, partial_fun,
      reserved = c("x", "matrices", "alpha", "return", "verbose", "criterion"))
    partial_defaults <- list(combinefun = "unionmodel", final_prune = "saturated",
      useMIs = "joint", release_model = "pruned", identify = TRUE)
    partial_defaults <- partial_defaults[intersect(names(partial_defaults), names(formals(partial_fun)))]
    partial_args <- quicknet_merge_args(partial_defaults, partial_args)
    search <- stage("partial_prune", {
      start <- if (target == "overall") free else
        quicknet_equal_matrices(free, layers[setdiff(names(layers), target)], run)
      do.call(partial_fun, c(list(x = start, matrices = unname(matrix_set),
        alpha = options$prune_alpha, return = "partialprune", verbose = FALSE,
        criterion = if (criterion == "Chisq") "bic" else tolower(criterion)), partial_args))
    })
    if (!is.null(search)) models$partial_prune <- search
  }
  states <- if (!is.null(search)) quicknet_parameter_states(search, layers)
  status <- if (is.null(free)) "failed" else if (any(tab$decision == "unavailable") ||
    any(vapply(fits, function(x) !is.null(x$error), logical(1)))) "partial" else "ok"
  quicknet_method_result(toupper(method), tab, status = status, models = models,
    diagnostics = lapply(fits, function(x) list(error = x$error, warnings = x$warnings)), primary = primary,
    parameter_states = states, networks = if (!is.null(free))
      quicknet_comparison_matrices(search %||% free, layers, prep$groups, vars),
    settings = list(method = method, design = design, criterion = criterion, alpha = options$alpha,
      structure = structure, target = target, other_layer = other, prune_alpha = options$prune_alpha,
      on_global = gate, partial_control = partial_args, model_control = aux, run_control = run_control),
    sample = prep$sample, nobs = if (!is.null(free)) free@sample@groups,
    backend = backend, nodes = vars,
    time = list(day = dayvar, beep = beepvar, occasion = timevar, input_order = prep$input_order),
    missing = "FIML with time gaps kept in the fitted design",
    interpretation = if (structure == "pruned" || isTRUE(options$partial_prune))
      "Comparisons conditional on selected support. Local releases are exploratory.")
}

quicknet_compare_series <- function(data, vars, idvar, timevar, dayvar, beepvar, groups,
                                    panel = FALSE, paired = FALSE) {
  if (is.null(idvar) || (is.null(timevar) && is.null(beepvar) && is.null(dayvar))) {
    stop("A series ID and an explicit measurement index are required.", call. = FALSE)
  }
  if (!is.null(timevar) && (!is.null(dayvar) || !is.null(beepvar))) {
    stop("Use timevar or the dayvar/beepvar encoding.", call. = FALSE)
  }
  dat <- quicknet_method_data(data, vars, list(id = idvar, group = groups, time = timevar,
                                              day = dayvar, beep = beepvar))
  if (panel && ".occasion_ml_var1" %in% names(dat)) {
    stop("Reserved design key .occasion_ml_var1.", call. = FALSE)
  }
  for (nm in c(timevar, dayvar, beepvar)) {
    z <- dat[[nm]]
    if (!is.numeric(z) || any(!is.finite(z)) || any(z != trunc(z))) {
      stop("Measurement keys must use finite integer indices.", call. = FALSE)
    }
  }
  ids <- as.character(dat[[idvar]])
  g <- if (is.null(groups)) ids else as.character(dat[[groups]])
  groups_order <- if (!is.null(groups) && is.factor(dat[[groups]])) levels(droplevels(dat[[groups]])) else sort(unique(g))
  if (length(groups_order) < 2L) stop("At least two identified series or groups are required.", call. = FALSE)
  if (panel && length(unique(dat[[timevar]])) < 3L) stop("A panel requires three or more waves.", call. = FALSE)
  membership <- unique(data.frame(ids, g))
  if (!is.null(groups) && ((!paired && anyDuplicated(membership$ids)) ||
      (paired && any(table(membership$ids) != 2L)))) {
    stop("Each participant must belong to one group, or both conditions in paired data.", call. = FALSE)
  }
  row_keys <- dat[, c(idvar, if (paired) groups, timevar, dayvar, beepvar), drop = FALSE]
  if (anyDuplicated(row_keys)) stop("Duplicate series and measurement keys.", call. = FALSE)
  ord <- do.call(order, as.list(row_keys))
  dat <- dat[ord, , drop = FALSE]
  g <- g[ord]
  if (!is.null(groups)) dat[[groups]] <- factor(g, levels = groups_order)
  if (is.null(groups)) dat[[idvar]] <- factor(as.character(dat[[idvar]]), levels = groups_order)
  lag_time <- timevar %||% beepvar %||% dayvar
  lag_day <- if (!is.null(beepvar)) dayvar else NULL
  if (is.null(beepvar) && !panel) {
    # Represent a sole time index as occasions on a common day.
    if (".quicknet_day" %in% names(dat)) stop("Reserved design key .quicknet_day.", call. = FALSE)
    dat$.quicknet_day <- 1L
    lag_day <- ".quicknet_day"
  }
  samples <- lapply(groups_order, function(label) {
    d <- dat[g == label, , drop = FALSE]
    idx <- quicknet_longitudinal_lag_index(d, vars, idvar, lag_day, lag_time)
    ids <- length(unique(d[[idvar]]))
    observed <- rowSums(!is.na(d[, vars, drop = FALSE])) > 0L
    usable <- which(idx$valid & observed)
    if (sum(observed[idx$predecessor[usable]]) <= length(vars) || (panel && (ids <= length(vars) ||
        length(unique(d[[lag_time]][rowSums(!is.na(d[, vars, drop = FALSE])) > 0L])) < 3L))) {
      stop("Insufficient usable design structure in group '", label, "'.", call. = FALSE)
    }
    data.frame(group = label, rows = nrow(d), participants = ids,
      scheduled_pairs = sum(idx$valid), complete_pairs = sum(idx$complete),
      missing_values = sum(is.na(d[, vars, drop = FALSE])))
  })
  list(data = dat, input_order = ord, groups = groups_order, sample = do.call(rbind, samples),
       day = lag_day, beep = lag_time)
}

quicknet_equal_matrices <- function(x, matrices, run) {
  for (m in matrices) {
    x <- psychonetrics::groupequal(x, matrix = m, runmodel = FALSE, verbose = FALSE)
  }
  run(x)
}

quicknet_psych_compare <- function(free, constrained) {
  empty <- data.frame(LR = NA_real_, df = NA_real_, p_value = NA_real_, delta_AIC = NA_real_,
    delta_BIC = NA_real_, logLik_free = NA_real_, logLik_constrained = NA_real_)
  if (is.null(free) || is.null(constrained) || !identical(free@estimator, constrained@estimator)) return(empty)
  if ("nobs" %in% methods::slotNames(free@sample) &&
      !identical(free@sample@nobs, constrained@sample@nobs)) return(empty)
  u <- free@fitmeasures
  r <- constrained@fitmeasures
  stats <- c(u$logl, r$logl, u$df, r$df, u$aic.ll, r$aic.ll, u$bic, r$bic)
  if (length(stats) != 8L || any(!is.finite(stats))) return(empty)
  LR <- 2 * (u$logl - r$logl)
  df <- r$df - u$df
  if (!is.finite(LR) || !is.finite(df) || LR < -1e-4 || df < 0) return(empty)
  p <- if (df > 0 && free@estimator %in% c("ML", "FIML"))
    stats::pchisq(max(0, LR), df, lower.tail = FALSE) else NA_real_
  data.frame(LR = LR, df = df, p_value = p, delta_AIC = r$aic.ll - u$aic.ll,
    delta_BIC = r$bic - u$bic, logLik_free = u$logl, logLik_constrained = r$logl)
}

quicknet_check_union_support <- function(x, layers) {
  p <- x@parameters
  p <- p[p$matrix %in% layers, , drop = FALSE]
  cells <- split(p, list(p$matrix, p$row, p$col), drop = TRUE)
  valid <- vapply(cells, function(x) {
    all(x$par == 0) || (all(x$par > 0) && !anyDuplicated(x$par))
  }, logical(1))
  if (!all(valid)) stop("The union fit does not have open parameters on a common support.", call. = FALSE)
}

quicknet_parameter_states <- function(x, layers) {
  p <- x@parameters
  p <- p[p$matrix %in% layers, , drop = FALSE]
  if (!nrow(p)) return(p)
  by <- interaction(p$matrix, p$row, p$col, drop = TRUE)
  p$state <- "group-specific"
  p$state[p$par == 0] <- ifelse(p$est[p$par == 0] == 0, "fixed zero", "fixed")
  for (i in split(seq_len(nrow(p)), by)) {
    shared <- duplicated(p$par[i]) | duplicated(p$par[i], fromLast = TRUE)
    p$state[i[shared & p$par[i] > 0]] <- "shared"
  }
  p
}

quicknet_comparison_matrices <- function(x, layers, groups, vars) {
  stats::setNames(lapply(seq_along(groups), function(i) {
    get <- function(m) {
      value <- tryCatch(psychonetrics::getmatrix(x, m, group = i), error = function(e) NULL)
      if (!is.null(value)) dimnames(value) <- list(vars, vars)
      value
    }
    pdc <- get("PDC")
    list(beta = get(layers["temporal"]), contemporaneous = get(layers["contemporaneous"]),
         PDC = if (!is.null(pdc)) t(pdc))
  }), groups)
}
