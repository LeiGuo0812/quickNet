quicknet_ggmnira_precision <- function(fit) {
  if (!identical(fit$model, "EBICglasso")) {
    stop("method = 'ggmnira' requires an EBICglasso fit.", call. = FALSE)
  }
  backend <- fit$fit
  precision <- backend$results$optwi
  if (is.null(precision)) {
    stop("The fitted EBICglasso precision matrix is unavailable. Refit the original data first.", call. = FALSE)
  }
  if (!is.matrix(precision) || !is.numeric(precision) || nrow(precision) != ncol(precision) ||
      any(!is.finite(precision))) {
    stop("The fitted EBICglasso precision matrix must be finite and square.", call. = FALSE)
  }
  nodes <- as.character(backend$labels %||% colnames(backend$graph))
  if (length(nodes) != nrow(precision) || !identical(nodes, colnames(fit$graph)) ||
      !identical(nodes, rownames(fit$graph)) ||
      (!is.null(fit$data) && !identical(nodes, colnames(fit$data))) ||
      (!is.null(colnames(precision)) && !identical(nodes, colnames(precision))) ||
      (!is.null(rownames(precision)) && !identical(nodes, rownames(precision)))) {
    stop("The EBICglasso precision matrix, network, and data must have the same node order.", call. = FALSE)
  }
  dimnames(precision) <- list(nodes, nodes)
  # The glasso optimizer can return small numerical differences across the diagonal.
  (precision + t(precision)) / 2
}

quicknet_ggmnira_modules <- function(modules, nodes) {
  if (is.null(modules)) return(NULL)
  if ((is.character(modules) || is.factor(modules)) &&
      !anyDuplicated(names(modules)) && setequal(names(modules), nodes) &&
      !anyNA(modules) && all(nzchar(as.character(modules)))) {
    labels <- unname(as.character(modules[nodes]))
    modules <- split(nodes, factor(labels, levels = unique(labels)))
  }
  if (!is.list(modules) || !length(modules) || is.null(names(modules)) ||
      anyNA(names(modules)) || any(!nzchar(names(modules))) || anyDuplicated(names(modules)) ||
      !all(vapply(modules, function(x) is.character(x) && length(x) > 0L, logical(1)))) {
    stop("modules must be a named list of node sets or a named node-to-construct vector.", call. = FALSE)
  }
  members <- unlist(modules, use.names = FALSE)
  if (anyDuplicated(members) || !setequal(members, nodes)) {
    stop("modules must assign every fitted node to exactly one construct.", call. = FALSE)
  }
  lapply(modules, function(x) nodes[nodes %in% x])
}

quicknet_ggmnira_rank <- function(table) {
  if (!nrow(table)) return(table)
  groups <- if (all(is.na(table$target_construct))) {
    rep.int(1L, nrow(table))
  } else {
    interaction(match(table$source_construct, unique(table$source_construct)),
                match(table$target_construct, unique(table$target_construct)), drop = TRUE)
  }
  table$rank <- as.integer(stats::ave(table$KL, groups, FUN = function(x) {
    rank(-signif(x, 12L), ties.method = "min")
  }))
  table
}

quicknet_ggmnira_table <- function(type, target, KL, source_construct = NA_character_,
                                   target_construct = NA_character_) {
  n <- length(target)
  quicknet_ggmnira_rank(data.frame(
    target = target,
    source_construct = rep_len(source_construct, n),
    target_construct = rep_len(target_construct, n),
    KL = as.numeric(KL),
    rank = rep.int(NA_integer_, n),
    perturbation_id = if (n) paste0(type, "_", seq_len(n)) else character(),
    stringsAsFactors = FALSE
  ))
}

quicknet_ggmnira_changes <- function(type, table, shifts) {
  keys <- table[rep(seq_len(nrow(table)), each = nrow(shifts)),
                c("perturbation_id", "target", "source_construct", "target_construct"), drop = FALSE]
  data.frame(result_type = type, keys,
             node = rep(rownames(shifts), ncol(shifts)),
             mean_change = as.numeric(shifts), row.names = NULL)
}

quicknet_ggmnira_calculate <- function(precision, dose, modules = NULL, keep_changes = TRUE) {
  nodes <- colnames(precision)
  if (!is.matrix(precision) || !is.numeric(precision) || nrow(precision) < 2L ||
      any(!is.finite(precision)) || !isSymmetric(unname(precision), tol = 1e-10)) {
    stop("GGMNIRA requires a finite, symmetric positive-definite precision matrix.", call. = FALSE)
  }
  if (is.null(nodes) || anyNA(nodes) || any(!nzchar(nodes)) || anyDuplicated(nodes) ||
      !identical(nodes, rownames(precision))) {
    stop("The precision matrix must have identical, unique row and column node names.", call. = FALSE)
  }
  upper <- tryCatch(chol(precision), error = function(e) {
    stop("GGMNIRA requires a positive-definite precision matrix.", call. = FALSE)
  })
  covariance <- chol2inv(upper)
  dimnames(covariance) <- list(nodes, nodes)
  assignment <- stats::setNames(rep(NA_character_, length(nodes)), nodes)
  for (construct in names(modules)) assignment[modules[[construct]]] <- construct

  # Wu et al. (2026), Eq. 9: shift = Sigma %*% diag(diag(Theta)) %*% delta.
  shifts <- sweep(covariance, 2L, dose * diag(precision), `*`)
  # Eq. 10: joint KL = half the squared norm after precision whitening.
  node_joint <- quicknet_ggmnira_table("node_joint", nodes,
    colSums((upper %*% shifts)^2) / 2, assignment[nodes])
  node_joint$predictability_R2 <- pmax(0, 1 - 1 / (diag(precision) * diag(covariance)))
  cross_marginal <- quicknet_ggmnira_table("cross_marginal", character(), numeric())
  construct_joint <- quicknet_ggmnira_table("construct_joint", character(), numeric())
  changes <- blocks <- list()
  if (keep_changes) changes[["node_joint"]] <- quicknet_ggmnira_changes("node_joint", node_joint, shifts)

  # Section 4: integrate out the other constructs before calculating marginal KL.
  if (length(modules) > 1L) {
    for (destination in names(modules)) {
      outcome <- modules[[destination]]
      sources <- nodes[assignment != destination]
      marginal_shifts <- shifts[outcome, sources, drop = FALSE]
      whitened <- forwardsolve(t(chol(covariance[outcome, outcome, drop = FALSE])), marginal_shifts)
      block <- quicknet_ggmnira_table("cross_marginal", sources,
        colSums(whitened^2) / 2, assignment[sources], destination)
      block$perturbation_id <- paste0("cross_marginal_", match(destination, names(modules)),
                                      "_", match(sources, nodes))
      blocks[[destination]] <- block
      if (keep_changes) {
        changes[[length(changes) + 1L]] <- quicknet_ggmnira_changes("cross_marginal", block, marginal_shifts)
      }
    }
    cross_marginal <- do.call(rbind, unname(blocks))
  }
  if (length(modules)) {
    joint_shifts <- vapply(modules, function(members) {
      rowSums(shifts[, members, drop = FALSE]) / sqrt(length(members))
    }, stats::setNames(numeric(length(nodes)), nodes))
    rownames(joint_shifts) <- nodes
    construct_joint <- quicknet_ggmnira_table("construct_joint", names(modules),
      colSums((upper %*% joint_shifts)^2) / 2, names(modules))
    if (keep_changes) {
      changes[["construct_joint"]] <- quicknet_ggmnira_changes("construct_joint", construct_joint, joint_shifts)
    }
  }
  KL <- c(node_joint$KL, cross_marginal$KL, construct_joint$KL)
  if (any(!is.finite(KL))) stop("GGMNIRA KL is non-finite. Check the precision matrix and dose.", call. = FALSE)
  list(node_joint = node_joint, cross_marginal = cross_marginal,
       construct_joint = construct_joint, node_changes = do.call(rbind, unname(changes)))
}

quicknet_ggmnira <- function(fit, dose, targets, modules, config, bootstrap_reps, top_n, seed) {
  precision <- quicknet_ggmnira_precision(fit)
  if (!is.list(config) || (length(config) && (is.null(names(config)) ||
      anyDuplicated(names(config)) || !all(names(config) %in%
        c("result_type", "source_construct", "target_construct"))))) {
    stop("ggmnira config accepts result_type, source_construct, and target_construct.", call. = FALSE)
  }
  result_type <- match.arg(config$result_type %||% "node_joint",
                            c("node_joint", "cross_marginal", "construct_joint"))
  if (!is.numeric(dose) || length(dose) != 1L || !is.finite(dose)) {
    stop("ggmnira dose must be one finite number.", call. = FALSE)
  }
  modules <- quicknet_ggmnira_modules(modules, colnames(precision))
  if (result_type != "node_joint" && is.null(modules)) {
    stop("modules are required for construct-level GGMNIRA.", call. = FALSE)
  }
  if (result_type == "cross_marginal" && length(modules) < 2L) {
    stop("cross_marginal requires at least two constructs in modules.", call. = FALSE)
  }
  for (field in c("source_construct", "target_construct")) {
    value <- config[[field]]
    if (!is.null(value) && (result_type != "cross_marginal" ||
        !is.character(value) || length(value) != 1L || !value %in% names(modules))) {
      stop(field, " must name one construct and is available for cross_marginal only.", call. = FALSE)
    }
  }
  if (!quicknet_nira_is_integer_count(bootstrap_reps, minimum = 0L) || round(bootstrap_reps) == 1L) {
    stop("bootstrap_reps must be zero or an integer of at least two.", call. = FALSE)
  }
  top_n <- top_n %||% 3L
  if (!quicknet_nira_is_integer_count(top_n) || !quicknet_nira_is_integer_count(seed, minimum = 0L)) {
    stop("top_n must be a positive integer and seed must be a non-negative integer.", call. = FALSE)
  }
  bootstrap_reps <- as.integer(round(bootstrap_reps))
  top_n <- as.integer(round(top_n))
  seed <- as.integer(round(seed))
  scores <- quicknet_ggmnira_calculate(precision, dose, modules)
  selected <- scores[[result_type]]
  if (!is.null(config$source_construct)) {
    selected <- selected[selected$source_construct == config$source_construct, , drop = FALSE]
  }
  if (!is.null(config$target_construct)) {
    selected <- selected[selected$target_construct == config$target_construct, , drop = FALSE]
  }
  if (!is.null(targets)) {
    if (!is.character(targets) || !length(targets) || !all(targets %in% selected$target)) {
      stop("targets must name candidates in the selected GGMNIRA analysis.", call. = FALSE)
    }
    selected <- selected[selected$target %in% targets, , drop = FALSE]
  }
  if (!nrow(selected)) stop("No GGMNIRA candidates match the selected constructs.", call. = FALSE)
  metrics <- quicknet_ggmnira_rank(selected)
  rankings <- if (result_type == "cross_marginal") {
    metrics[order(metrics$source_construct, metrics$target_construct, metrics$rank), , drop = FALSE]
  } else {
    metrics[order(metrics$rank), , drop = FALSE]
  }
  scores$node_changes <- scores$node_changes[
    scores$node_changes$perturbation_id %in% metrics$perturbation_id, , drop = FALSE]
  bootstrap <- if (bootstrap_reps > 0L) {
    quicknet_ggmnira_bootstrap(fit, metrics, result_type, dose, modules, bootstrap_reps, top_n, seed)
  }
  reference <- paste(
    "Wu, Y., Wang, F., & Liu, H. (2026). GGMNIRA as a Gaussian Graphical Model Extension of the",
    "NodeIdentifyR Algorithm for Projected Node Importance. arXiv:2607.00915v2.",
    "https://arxiv.org/abs/2607.00915v2"
  )
  report <- paste0(
    "GGMNIRA (", result_type, ") at dose ", format(dose), ". KL measures the magnitude of ",
    "the model-implied mean shift at fixed covariance. Use signed mean changes to assess direction. ",
    "The computation describes the fitted model and does not establish real-world causal effects. ",
    reference
  )
  structure(c(list(method = "ggmnira", model = fit$model,
    settings = list(result_type = result_type, dose = dose,
      source_construct = config$source_construct, target_construct = config$target_construct,
      targets = targets, modules = modules, bootstrap_reps = bootstrap_reps, top_n = top_n, seed = seed,
      precision = "arithmetic mean of the fitted EBICglasso precision and its transpose"),
    metrics = metrics, rankings = rankings, rank_gaps = quicknet_ggmnira_rank_gaps(metrics),
    bootstrap = bootstrap, report = report, references = reference), scores),
    class = "quicknet_ggmnira")
}

quicknet_ggmnira_rank_gaps <- function(metrics) {
  pairs <- unique(metrics[c("source_construct", "target_construct")])
  # The analyses evaluated on the full joint distribution share a single ranking.
  if (all(is.na(pairs$target_construct))) {
    pairs <- data.frame(source_construct = NA_character_, target_construct = NA_character_)
    group <- rep.int(1L, nrow(metrics))
  } else {
    group <- vapply(seq_len(nrow(metrics)), function(i) {
      which(pairs$source_construct == metrics$source_construct[i] &
            pairs$target_construct == metrics$target_construct[i])
    }, integer(1))
  }
  pairs$top_gap <- vapply(seq_len(nrow(pairs)), function(i) {
    values <- sort(metrics$KL[group == i], decreasing = TRUE)
    if (length(values) > 1L) values[1L] - values[2L] else NA_real_
  }, numeric(1))
  pairs
}

quicknet_ggmnira_bootstrap <- function(fit, metrics, result_type, dose, modules, reps, top_n, seed) {
  if (is.null(fit$data) || nrow(fit$data) < 2L) {
    stop("GGMNIRA bootstrap needs original participant data.", call. = FALSE)
  }
  refit_settings <- quicknet_cross_refit_args(fit)
  quicknet_check_row_args(refit_settings$backend_args, "GGMNIRA bootstrap")
  original_seed <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (is.null(original_seed)) {
      rm(".Random.seed", envir = .GlobalEnv)
    } else {
      assign(".Random.seed", original_seed, envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(seed)
  data <- fit$data
  n <- nrow(data)
  errors <- rep(NA_character_, reps)
  draws <- vector("list", reps)
  for (b in seq_len(reps)) {
    rows <- sample.int(n, n, replace = TRUE)
    draw <- tryCatch({
      refit <- quicknet_refit_like(data[rows, , drop = FALSE], fit)
      issue <- quicknet_fit_failure_reason(refit)
      if (!is.null(issue)) stop(issue, call. = FALSE)
      precision <- quicknet_ggmnira_precision(refit)
      scores <- quicknet_ggmnira_calculate(precision, dose, modules, keep_changes = FALSE)[[result_type]]
      selected <- scores[match(metrics$perturbation_id, scores$perturbation_id), , drop = FALSE]
      data.frame(replicate = b, quicknet_ggmnira_rank(selected), row.names = NULL)
    }, error = function(e) e)
    if (inherits(draw, "error")) {
      errors[b] <- conditionMessage(draw)
    } else {
      draws[[b]] <- draw
    }
  }
  valid <- is.na(errors)
  summary <- metrics
  summary$median_rank <- summary$first_place_frequency <- summary$top_n_frequency <- NA_real_
  if (any(valid)) {
    ranks <- vapply(draws[valid], function(draw) draw$rank, integer(nrow(metrics)))
    dim(ranks) <- c(nrow(metrics), sum(valid))
    summary$median_rank <- apply(ranks, 1L, stats::median)
    summary$first_place_frequency <- rowMeans(ranks == 1L)
    summary$top_n_frequency <- rowMeans(ranks <= top_n)
  }
  if (any(!valid)) {
    warning(sum(!valid), " of ", reps, " GGMNIRA bootstrap refits failed. See bootstrap$failures.", call. = FALSE)
  }
  rank_gaps <- if (any(valid)) do.call(rbind, lapply(draws[valid], function(draw) {
    data.frame(replicate = draw$replicate[1L], quicknet_ggmnira_rank_gaps(draw))
  }))
  list(draws = if (any(valid)) do.call(rbind, draws[valid]) else data.frame(replicate = integer(), metrics[FALSE, ]),
       summary = summary, failures = data.frame(replicate = which(!valid), error = errors[!valid]),
       n_successful = sum(valid), rank_gaps = rank_gaps,
       settings = list(sampling = "participant rows with replacement", seed = seed, top_n = top_n,
                       requested_reps = reps, refit = refit_settings))
}
