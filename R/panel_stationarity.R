#' Evaluate stationarity in random-intercept panel networks
#'
#' @param data Original panel observations, or a saved RI-CLPM quickNet fit.
#' @param nodes Network node names.
#' @param waves Three or more ordered wave labels.
#' @param idvar Participant column.
#' @param timevar Wave column for long data.
#' @param prefix Wide column prefix separating node and wave.
#' @param design Wide or long input layout.
#' @param model RI-CLPM covariance or RI-CLPN network parameterization.
#' @param criterion Likelihood-ratio, AIC, or BIC decision rule.
#' @param alpha Significance level for the likelihood-ratio rule.
#' @param keep_models Save the fitted candidate models.
#' @param control Named model_control and run_control lists.
#' @return An analysis with stage verdicts, native comparisons and the selected model.
#' @details Requires psychonetrics 0.17.5 or later. Rejection of time equality
#'   stops the search. An invalid fit or undefined test cannot support a decision.
#'   The method evaluates constraints conditional on the fitted panel model.
#'   Incomplete observations use FIML.
#' @references Epskamp et al. (2026), From RI-CLPM to panelGVAR,
#'   \doi{10.31234/osf.io/f4ypz_v1}.
#' @examples
#' if (requireNamespace("psychonetrics", quietly = TRUE) &&
#'     utils::packageVersion("psychonetrics") >= "0.17.5") {
#'   source(system.file("validation", "epskamp-fixtures.R", package = "quickNet"), local = TRUE)
#'   set.seed(130)
#'   panel <- qn_panel(400L) # Shared dynamics and a stationary first wave
#'   PanelStationarity(panel, qn_nodes, design = "long", timevar = "time")
#' }
#' @export
PanelStationarity <- function(data, nodes = NULL, waves = NULL, idvar = "id",
                              timevar = NULL, prefix = "_t", design = c("wide", "long"),
                              model = c("ri_clpm", "ri_clpn"),
                              criterion = c("Chisq", "AIC", "BIC"), alpha = .05,
                              keep_models = TRUE, control = list()) {
  backend <- quicknet_method_backend("psychonetrics", "0.17.5",
    c("ri_clpm", "ri_clpm_search", "runmodel"))
  if (!"on_rejection" %in% names(formals(psychonetrics::ri_clpm_search))) {
    stop("The installed psychonetrics lacks the guarded release search.", call. = FALSE)
  }
  criterion <- match.arg(criterion)
  alpha <- quicknet_method_alpha(alpha)
  control <- quicknet_method_control(control, list(model_control = list(), run_control = list()))
  design <- match.arg(design)
  if (inherits(data, "quicknet_fit")) {
    if (data$model != "ri_clpm" || is.null(data$data)) {
      stop("Supply original panel data or a saved RI-CLPM fit.", call. = FALSE)
    }
    nodes <- nodes %||% data$meta$nodes
    waves <- waves %||% data$meta$waves
    if (missing(idvar)) idvar <- data$meta$id
    if (missing(prefix)) prefix <- data$meta$prefix
    if (missing(model) && identical(data$meta$ri_type, "ggm")) model <- "ri_clpn"
    if (is.null(control$model_control$estimator) && !is.null(data$meta$estimator)) {
      control$model_control$estimator <- data$meta$estimator
    }
    data <- data$data
    design <- "wide"
  }
  model <- match.arg(model)
  if (is.null(waves) && design == "long" && !is.null(timevar)) waves <- sort(unique(data[[timevar]]))
  if (length(waves) < 3L || anyNA(waves) || anyDuplicated(waves) ||
      length(nodes) < 2L || anyNA(nodes) || anyDuplicated(nodes)) {
    stop("Supply at least two nodes and three distinct, ordered waves.", call. = FALSE)
  }
  wide_vars <- quicknet_panel_vars_matrix(nodes, waves, prefix)
  if (design == "long") {
    if (is.null(timevar)) stop("Long panel data require timevar.", call. = FALSE)
    dat <- quicknet_method_data(data, nodes, list(id = idvar, wave = timevar))
    key <- dat[, c(idvar, timevar), drop = FALSE]
    if (anyDuplicated(key) || !all(dat[[timevar]] %in% waves)) {
      stop("Duplicate participant-wave keys or waves outside the design.", call. = FALSE)
    }
    ids <- unique(dat[[idvar]])
    wide <- rep(list(rep(NA_real_, length(ids))), length(wide_vars))
    names(wide) <- as.vector(wide_vars)
    for (k in seq_along(waves)) {
      rows <- which(dat[[timevar]] == waves[k])
      for (j in seq_along(nodes)) wide[[wide_vars[j, k]]][match(dat[[idvar]][rows], ids)] <- dat[[nodes[j]]][rows]
    }
    dat <- as.data.frame(wide)
    dat[[idvar]] <- ids
  } else {
    roles <- if (length(idvar) == 1L && idvar %in% colnames(data)) list(id = idvar) else list()
    dat <- quicknet_method_data(data, as.vector(wide_vars), roles)
    if (length(roles) && anyDuplicated(dat[[idvar]])) stop("Duplicate participant keys.", call. = FALSE)
  }
  observed <- vapply(seq_along(waves), function(k) {
    rowSums(!is.na(dat[, wide_vars[, k], drop = FALSE])) > 0L
  }, logical(nrow(dat)))
  adjacent <- colSums(observed[, -1L, drop = FALSE] & observed[, -length(waves), drop = FALSE])
  if (any(adjacent <= length(nodes))) stop("Insufficient observed adjacent-wave pairs.", call. = FALSE)
  if (anyNA(dat[, as.vector(wide_vars), drop = FALSE])) {
    requested <- control$model_control$estimator %||% "FIML"
    if (!requested %in% c("FIML", "default")) {
      stop("Incomplete panel observations require FIML in this search.", call. = FALSE)
    }
    control$model_control$estimator <- "FIML"
  }
  args <- quicknet_psychonetrics_args("ri_clpm", list(data = dat, vars = wide_vars,
    datatype = "wide", type = if (model == "ri_clpm") "cov" else "ggm", verbose = FALSE),
    control$model_control)
  if (!is.null(args$estimator) && !args$estimator %in% c("ML", "FIML", "default")) {
    stop("The stationarity search supports ordinary ML or FIML.", call. = FALSE)
  }
  run_args <- quicknet_backend_args(control$run_control, psychonetrics::runmodel,
    reserved = c("x", "verbose"))
  base <- quicknet_method_capture(do.call(psychonetrics::runmodel,
    c(list(x = do.call(psychonetrics::ri_clpm, args), verbose = FALSE), run_args)))
  stages <- c("temporal", "contemporaneous", "intercepts", "innovation", "wave1_endogenous")
  verdict <- data.frame(step = stages, tested = FALSE, decision = "not tested")
  status <- "failed"
  reason <- base$error %||% quicknet_psych_fit_problem(base$value)
  found <- NULL
  if (is.null(reason)) {
    search <- quicknet_method_capture(do.call(psychonetrics::ri_clpm_search,
      c(list(x = base$value, criterion = criterion, alpha = alpha, include_panelvar = TRUE,
             on_rejection = "release", verbose = FALSE), run_args)))
    found <- search$value
    if (is.null(found)) {
      reason <- search$error
    } else {
      verdict <- found$verdicts
      fit_bad <- quicknet_psych_fit_problem(found$selected)
      undefined <- which(verdict$tested & verdict$decision == "retained" &
                           criterion == "Chisq" & !is.finite(verdict$p_value))
      failed <- which(grepl("did not converge|could not be fitted|non-finite|negative chi", verdict$note))
      verdict$decision[failed] <- "fit failed"
      verdict$decision[undefined] <- "undefined comparison"
      if (length(undefined)) {
        verdict$decision[seq_len(nrow(verdict)) > min(undefined) & verdict$tested] <- "depends on undefined comparison"
        reason <- "A downstream choice would rely on an undefined comparison."
      }
      reason <- reason %||% fit_bad
      status <- if (!is.null(reason)) "failed" else if (length(failed)) "partial" else "ok"
    }
    base$warnings <- unique(c(base$warnings, search$warnings))
  }
  gate <- identical(verdict$decision[1L], "rejected (gate)")
  quicknet_method_result("Panel stationarity", verdict, status = status,
    selected = if (status != "failed") found$selected, selected_name = if (status != "failed") found$selected_name,
    path = found$path, comparison = found$comparison, models = if (keep_models) found$models,
    stop_reason = reason %||% if (gate) "Temporal equality was rejected.",
    backend = backend, design = list(nodes = nodes, waves = waves, participants = nrow(dat),
      adjacent_pairs = adjacent, design = design, model = model),
    settings = list(criterion = criterion, alpha = alpha, model_control = control$model_control,
      run_control = run_args), warnings = base$warnings)
}

quicknet_psych_fit_problem <- function(model) {
  if (!inherits(model, "psychonetrics") || !isTRUE(model@computed)) return("Model was not computed.")
  code <- model@optim$convergence
  if (length(code) && (!is.finite(code[1L]) || code[1L] != 0)) return("Optimizer did not converge.")
  if (!all(is.finite(model@parameters$est)) || !all(is.finite(model@objective))) {
    return("Non-finite fitted parameters or objective.")
  }
  for (nm in intersect(c("information", "vcov"), methods::slotNames(model))) {
    m <- methods::slot(model, nm)
    if (is.matrix(m) && length(m) && any(!is.finite(m))) return(paste("Non-finite", nm))
  }
  if (any(vapply(model@modelmatrices, function(g) {
    !is.null(g$proper) && anyNA(g$proper) || isFALSE(as.logical(g$proper))
  }, logical(1)))) return("Backend reported an improper implied model.")
  if (any(vapply(model@modelmatrices, function(g) {
    s <- g$sigma
    is.matrix(s) && is.numeric(s) && (
      any(!is.finite(s)) || inherits(tryCatch(chol(s), error = identity), "error"))
  }, logical(1)))) return("Implied covariance is not finite and positive definite.")
  NULL
}
