#' Compare relative temperature in two independent Ising groups
#'
#' @param data Complete binary observations in one row per participant.
#' @param vars Network node columns, all using the same binary coding.
#' @param groups Name of the column containing exactly two independent groups.
#' @param reference Label of the group with inverse temperature fixed at one.
#' @param structure Dense equality, common sparse support, or partial pruning.
#' @param criterion Criterion for temperature equality and the search.
#' @param control Named list with responses, shared, idvar, alpha, prune_alpha,
#'   anchor_tol and run_control. The default shares omega and keeps tau free.
#' @return An analysis with inverse temperature, temperature, equality and
#'   structural comparisons, anchor information and the fitted native models.
#' @details Requires psychonetrics 0.15.9 or later and supports 2 to 16 nodes.
#'   A nonzero shared parameter is required for identification. The auxiliary
#'   structure comparison uses one data-selected anchor and is descriptive.
#'   Wald intervals are on the log temperature scale, conditional on the
#'   structure. Partial pruning is experimental and cannot establish nominal
#'   type-I error or coverage after selection.
#' @references Kong and Epskamp (2026), Estimating Network Temperature Through
#'   Multi-Group Ising Modeling. \url{https://osf.io/preprints/psyarxiv/deu2p_v1}.
#' @examples
#' if (requireNamespace("psychonetrics", quietly = TRUE) &&
#'     utils::packageVersion("psychonetrics") >= "0.15.9") {
#'   source(system.file("validation", "epskamp-fixtures.R", package = "quickNet"), local = TRUE)
#'   set.seed(2026)
#'   d <- rbind(transform(qn_ising(), group = "A"),
#'              transform(qn_ising(beta = 1.55), group = "B"))
#'   TemperatureNet(d, letters[1:4], groups = "group", reference = "A")
#' }
#' @export
TemperatureNet <- function(data, vars, groups, reference = NULL,
                           structure = c("dense", "sparse", "partial"),
                           criterion = c("BIC", "AIC", "Chisq"), control = list()) {
  backend <- quicknet_method_backend("psychonetrics", "0.15.9", c("Ising", "groupequal",
    "groupfree", "freepar", "fixpar", "prune", "unionmodel", "partialprune", "runmodel"))
  structure <- match.arg(structure)
  criterion <- match.arg(criterion)
  options <- quicknet_method_control(control, list(responses = c(0, 1), shared = "omega",
    idvar = NULL, alpha = .05, prune_alpha = .01, anchor_tol = 1e-6, run_control = list()))
  quicknet_method_alpha(options$alpha)
  quicknet_method_alpha(options$prune_alpha)
  coding <- as.numeric(options$responses)
  shared <- options$shared
  if (!identical(coding, c(0, 1)) && !identical(coding, c(-1, 1))) {
    stop("responses must be c(0, 1) or c(-1, 1).", call. = FALSE)
  }
  if (!is.character(shared) || !length(shared) || anyDuplicated(shared) ||
      !all(shared %in% c("omega", "tau"))) stop("shared must specify omega and/or tau.", call. = FALSE)
  if (!is.numeric(options$anchor_tol) || length(options$anchor_tol) != 1L ||
      !is.finite(options$anchor_tol) || options$anchor_tol <= 0) {
    stop("anchor_tol must be a positive numeric tolerance.", call. = FALSE)
  }
  dat <- quicknet_method_data(data, vars, list(group = groups, id = options$idvar), complete = TRUE)
  labels <- if (is.factor(dat[[groups]])) levels(droplevels(dat[[groups]])) else
    sort(unique(as.character(dat[[groups]])))
  reference <- as.character(reference %||% labels[1L])
  if (length(labels) != 2L || length(reference) != 1L || !reference %in% labels ||
      (!is.null(options$idvar) && anyDuplicated(dat[[options$idvar]]))) {
    stop("Supply two independent groups with unique participants and a valid reference label.", call. = FALSE)
  }
  labels <- c(reference, setdiff(labels, reference))
  dat[[groups]] <- factor(dat[[groups]], levels = labels)
  if (length(vars) > 16L || !all(as.matrix(dat[, vars, drop = FALSE]) %in% coding)) {
    stop("Use 2 to 16 nodes with a common supported response encoding.", call. = FALSE)
  }
  sample <- table(dat[[groups]])
  variation <- vapply(split(dat[, vars, drop = FALSE], dat[[groups]]), function(x) {
    all(vapply(x, function(y) length(unique(y)) == 2L, logical(1)))
  }, logical(1))
  if (!all(variation)) stop("Both response categories must occur for every node in each group.", call. = FALSE)
  run_args <- quicknet_backend_args(options$run_control, psychonetrics::runmodel,
    reserved = c("x", "verbose", "bounded", "addInformation", "addfit"))
  run <- function(x) do.call(psychonetrics::runmodel, c(list(x = x, verbose = FALSE), run_args))
  stage <- function(label, code) {
    a <- quicknet_method_capture(code)
    a$error <- a$error %||% quicknet_psych_fit_problem(a$value)
    stages[[label]] <<- list(warnings = a$warnings, error = a$error)
    if (is.null(a$error)) a$value
  }
  stages <- list()
  models <- list()
  models$independent <- stage("independent", run(psychonetrics::Ising(dat, vars = vars,
    groups = groups, responses = coding, estimator = "ML", beta_model = "beta", verbose = FALSE)))
  candidate <- models$independent
  common <- candidate
  partial_settings <- NULL
  if (!is.null(candidate) && structure == "sparse") {
    common <- stage("union", {
      p <- psychonetrics::prune(candidate, matrices = shared, alpha = options$prune_alpha,
                                recursive = FALSE, verbose = FALSE)
      u <- psychonetrics::unionmodel(p, matrices = shared, runmodel = FALSE, verbose = FALSE)
      for (m in shared) u <- psychonetrics::groupfree(u, m, runmodel = FALSE, identify = FALSE,
                                                     verbose = FALSE)
      u <- run(u)
      quicknet_check_union_support(u, shared)
      u
    })
    models$union <- common
    candidate <- common
  }
  if (!is.null(candidate) && structure == "partial") {
    f <- psychonetrics::partialprune
    partial_settings <- list(combinefun = "unionmodel", final_prune = "saturated",
      useMIs = "joint", release_model = "pruned", identify = TRUE)
    partial_settings <- partial_settings[names(partial_settings) %in% names(formals(f))]
    candidate <- stage("partial_prune", do.call(f, c(list(x = candidate, matrices = shared,
      alpha = options$prune_alpha, criterion = if (criterion == "Chisq") "bic" else tolower(criterion),
      return = "partialprune", verbose = FALSE), partial_settings)))
  } else if (!is.null(candidate)) {
    candidate <- stage("shared_structure", {
      for (m in shared) candidate <- psychonetrics::groupequal(candidate, m, runmodel = FALSE,
                                                               identify = FALSE, verbose = FALSE)
      run(candidate)
    })
  }
  models$shared_structure <- candidate
  table <- data.frame(label = labels, n = as.integer(sample), reference = c(TRUE, FALSE),
    beta = c(1, NA_real_), temperature = c(1, NA_real_), beta_se = c(NA_real_, NA_real_),
    temperature_lower = c(NA_real_, NA_real_), temperature_upper = c(NA_real_, NA_real_))
  status <- "failed"
  reason <- NULL
  screen <- function(x) quicknet_temperature_anchors(x, shared, options$anchor_tol)
  anchors <- if (!is.null(candidate)) screen(candidate)
  if (!is.null(candidate) && !nrow(anchors)) {
    status <- "unidentified"
    reason <- "No nonzero free parameter is shared by both groups."
  }
  if (!is.null(candidate) && nrow(anchors)) {
    models$temperature_equal <- stage("temperature_equal", run(quicknet_fix_temperature(candidate, labels)))
    models$temperature_free <- stage("temperature_free", run(quicknet_free_temperature(candidate, labels)))
    fitted <- models$temperature_free
    if (!is.null(fitted)) {
      anchors <- screen(fitted)
      p <- fitted@parameters
      beta <- p[p$matrix == "beta", , drop = FALSE]
      ref <- beta[beta$group == reference, , drop = FALSE]
      free <- beta[beta$group == labels[2L], , drop = FALSE]
      if (!nrow(anchors) || nrow(ref) != 1L || nrow(free) != 1L || ref$par != 0L ||
          ref$est != 1 || free$par <= 0L || free$est <= 0 || !is.finite(free$se) || free$se <= 0) {
        status <- "unidentified"
        reason <- "The relative temperature lacks finite information or a valid shared anchor."
        models$temperature_free <- NULL
      } else {
        table$beta[2L] <- free$est
        table$beta_se[2L] <- free$se
        table$temperature[2L] <- 1 / free$est
        if (structure == "dense") {
          half <- stats::qnorm(1 - options$alpha / 2) * free$se / free$est
          table[2L, c("temperature_lower", "temperature_upper")] <-
            as.list(exp(-log(free$est) + c(-1, 1) * half))
        }
        status <- if (structure == "dense") "ok" else "experimental"
      }
    }
  }
  if (nrow(anchors %||% data.frame()) && !is.null(models$temperature_free) && !is.null(common)) {
    anchor <- anchors[which.max(abs(anchors$est)), , drop = FALSE]
    models$anchor_only <- stage("anchor_only", {
      x <- psychonetrics::groupequal(common, anchor$matrix, row = anchor$row, col = anchor$col,
                                       runmodel = FALSE, identify = FALSE, verbose = FALSE)
      run(quicknet_free_temperature(x, labels))
    })
  }
  comparisons <- rbind(temperature = quicknet_psych_compare(models$temperature_free, models$temperature_equal),
    structure = quicknet_psych_compare(models$anchor_only, models$temperature_free))
  comparisons$decision <- "unavailable"
  d <- switch(criterion, BIC = comparisons$delta_BIC[1L], AIC = comparisons$delta_AIC[1L],
    Chisq = options$alpha - comparisons$p_value[1L])
  if (is.finite(d)) comparisons$decision[1L] <- if (d > 0) "different" else "retain equality"
  if (is.finite(comparisons$LR[2L])) comparisons$decision[2L] <- "descriptive"
  if (status == "ok" && !is.finite(d)) status <- "partial"
  comparisons["structure", "p_value"] <- NA_real_
  if (structure != "dense") comparisons["temperature", "p_value"] <- NA_real_
  if (structure != "dense" && criterion == "Chisq") comparisons$decision[1L] <- "unavailable after selection"
  quicknet_method_result("Relative Ising temperature", table, status = status,
    comparisons = comparisons, reference = reference, nodes = vars, response_coding = coding,
    anchors = anchors, diagnostics = stages, reason = reason, models = models,
    settings = list(structure = structure, criterion = criterion, shared = shared,
      alpha = options$alpha, prune_alpha = options$prune_alpha, anchor_tol = options$anchor_tol,
      partial_control = partial_settings, run_control = run_args), backend = backend,
    interpretation = "Temperature is relative to the reference under the stated shared structure.")
}

quicknet_temperature_anchors <- function(x, shared, tolerance) {
  p <- quicknet_parameter_states(x, shared)
  p <- p[p$state == "shared" & is.finite(p$est) & abs(p$est) > tolerance, , drop = FALSE]
  keys <- c("matrix", "row", "col")
  p[!duplicated(p[, keys, drop = FALSE]), c(keys, "var1", "var2", "est", "par"), drop = FALSE]
}

quicknet_fix_temperature <- function(x, groups) {
  stopifnot(identical(as.character(x@sample@groups$label), groups))
  for (g in seq_along(groups)) {
    x <- psychonetrics::fixpar(x, "beta", row = 1L, col = 1L, value = 1,
                              group = g, runmodel = FALSE, verbose = FALSE)
  }
  x
}

quicknet_free_temperature <- function(x, groups) {
  x <- quicknet_fix_temperature(x, groups)
  psychonetrics::freepar(x, "beta", row = 1L, col = 1L, start = 1,
                        group = 2L, runmodel = FALSE, startEPC = FALSE, verbose = FALSE)
}
