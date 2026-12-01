quicknet_method_backend <- function(package, minimum = NULL, exports = character()) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("Package '", package, "' is required for this analysis.", call. = FALSE)
  }
  version <- utils::packageVersion(package)
  missing_exports <- setdiff(exports, getNamespaceExports(package))
  if ((!is.null(minimum) && version < minimum) || length(missing_exports)) {
    stop("This analysis requires ", package, if (!is.null(minimum)) paste0(" >= ", minimum),
         ". Installed: ", version, ". Missing interfaces: ",
         paste(missing_exports, collapse = ", "), ".", call. = FALSE)
  }
  desc <- utils::packageDescription(package)
  list(package = package, version = as.character(version),
       commit = desc[["RemoteSha"]] %||% desc[["GithubSHA1"]])
}

quicknet_method_control <- function(control, defaults) {
  if (!is.list(control) || (length(control) &&
      (is.null(names(control)) || anyDuplicated(names(control)) ||
       !all(names(control) %in% names(defaults))))) {
    stop("control must be a named list using: ", paste(names(defaults), collapse = ", "),
         ".", call. = FALSE)
  }
  quicknet_merge_args(defaults, control)
}

quicknet_method_data <- function(data, vars, roles = list(), complete = FALSE) {
  if (!is.data.frame(data) && !is.matrix(data)) stop("Supply the original observations.", call. = FALSE)
  data <- as.data.frame(data)
  if (!is.character(vars) || length(vars) < 2L || anyNA(vars) ||
      anyDuplicated(vars) || anyDuplicated(names(data)) || !all(vars %in% names(data))) {
    stop("vars must identify at least two distinct columns.", call. = FALSE)
  }
  roles <- quicknet_drop_nulls(roles)
  valid <- vapply(roles, function(x) is.character(x) && length(x) == 1L &&
    !is.na(x) && x %in% names(data), logical(1))
  role_cols <- unlist(roles, use.names = FALSE)
  if (!all(valid) || anyDuplicated(role_cols) || length(intersect(vars, role_cols))) {
    stop("Design columns must exist and be distinct from each other and from vars.", call. = FALSE)
  }
  if (anyNA(data[, role_cols, drop = FALSE])) stop("Design keys must be complete.", call. = FALSE)
  values <- data[, vars, drop = FALSE]
  valid <- vapply(values, function(x) is.numeric(x) && !any(is.infinite(x)), logical(1))
  if (!all(valid) || (complete && anyNA(values))) {
    stop("Network variables must be numeric with the supported missing-data pattern.", call. = FALSE)
  }
  data[, c(vars, role_cols), drop = FALSE]
}

quicknet_method_alpha <- function(x) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x <= 0 || x >= 1) {
    stop("alpha must be a number in (0, 1).", call. = FALSE)
  }
  x
}

quicknet_method_seed <- function(seed, code) {
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
      seed != trunc(seed) || abs(seed) > .Machine$integer.max) {
    stop("seed must be a finite integer.", call. = FALSE)
  }
  old <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (!is.null(old)) {
      assign(".Random.seed", old, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(seed)
  force(code)
}

quicknet_method_capture <- function(code) {
  warnings <- character()
  value <- tryCatch(withCallingHandlers(force(code), warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }), error = identity)
  failed <- inherits(value, "error")
  list(value = if (!failed) value, warnings = unique(warnings),
       error = if (failed) conditionMessage(value))
}

quicknet_method_result <- function(method, table, ..., status = "ok") {
  structure(list(method = method, status = status, table = table, ...,
    session = list(R = as.character(getRversion()), platform = R.version$platform,
                   RNG = RNGkind())), class = "quicknet_analysis")
}

#' @export
print.quicknet_analysis <- function(x, ...) {
  cat(x$method, " [", x$status, "]\n", sep = "")
  print(x$table, row.names = FALSE, ...)
  invisible(x)
}

#' @export
summary.quicknet_analysis <- function(object, ...) object$table

#' @export
plot.quicknet_analysis <- function(x, ..., subject = 1L) {
  if (identical(x$method, "mlVAR diagnostics")) return(quicknet_plot_longitudinal_check(x, subject, ...))
  if (identical(x$method, "Network landscape")) return(quicknet_plot_landscape(x))
  choices <- intersect(c("LR", "Chisq_diff", "difference", "temperature", "cutoff", "delta_BIC"), names(x$table))
  if (!length(choices) || !any(is.finite(x$table[[choices[1L]]]))) {
    stop("This result has no comparable numerical estimates to plot.", call. = FALSE)
  }
  value <- choices[[1L]]
  rows <- is.finite(x$table[[value]])
  labels <- x$table$label %||% x$table$step %||% as.character(seq_len(nrow(x$table)))
  graphics::dotchart(x$table[[value]][rows], labels = labels[rows],
                     xlab = value, main = x$method, ...)
}

quicknet_report_analysis <- function(x) {
  by_value <- !vapply(x, function(a) inherits(a, "psychonetrics"), logical(1))
  result <- x[by_value]
  # Native objects and participant trajectories remain available on the analysis.
  result[c("models", "native", "data", "empirical", "predicted", "residuals", "simulated")] <- NULL
  result$text <- paste(x$method, "status", x$status)
  structure(result, class = "quicknet_report")
}
