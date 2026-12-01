quicknet_nira_select_engine <- function(engine, nodes, exact_max_nodes, store_samples) {
  if (!quicknet_nira_is_integer_count(exact_max_nodes, minimum = 2L) ||
      exact_max_nodes != trunc(exact_max_nodes) ||
      exact_max_nodes > 24L) {
    stop("exact_max_nodes must be an integer between 2 and 24.", call. = FALSE)
  }
  if (identical(engine, "exact")) {
    if (nodes > exact_max_nodes) {
      stop(
        "engine = 'exact' exceeds exact_max_nodes (", nodes, " nodes, limit ",
        exact_max_nodes, "). Increase the limit or select a Monte Carlo engine.",
        call. = FALSE
      )
    }
    if (store_samples) {
      stop("store_samples = TRUE requires a Monte Carlo engine.", call. = FALSE)
    }
  }
  if (engine != "auto") return(list(engine = engine, reason = "requested_engine"))
  if (store_samples) {
    return(list(engine = "literature", reason = "synthetic_samples_requested"))
  }
  if (nodes <= exact_max_nodes) {
    list(engine = "exact", reason = "within_exact_node_limit")
  } else {
    list(engine = "literature", reason = "above_exact_node_limit")
  }
}

# Cui (2026), Equations 1-3. Use a common 0/1 state enumeration for all
# conditions, with a separate log scale per condition to handle strong shifts.
quicknet_nira_exact_moments <- function(parameters, threshold_changes,
                                       block_size = 32768L) {
  thresholds <- parameters$thresholds
  p <- length(thresholds)
  state_count <- 2^p
  edges <- parameters$weight_matrix
  edges[lower.tri(edges, diag = TRUE)] <- 0
  shifts <- parameters$beta * threshold_changes
  if (any(!is.finite(shifts))) {
    stop("Temperature-scaled threshold changes must be finite.", call. = FALSE)
  }

  log_scale <- rep(-Inf, p + 1L)
  mass <- means <- squared_deviations <- numeric(p + 1L)
  for (first in seq.int(0L, state_count - 1L, by = block_size)) {
    indices <- seq.int(first, min(first + block_size, state_count) - 1L)
    states <- quicknet_binary_state_block(indices, p)
    scores <- rowSums(states)
    log_base <- parameters$beta * (
      rowSums((states %*% edges) * states) + drop(states %*% thresholds)
    )

    for (condition in seq_len(p + 1L)) {
      log_weights <- if (condition == 1L) {
        log_base
      } else {
        target <- condition - 1L
        log_base + states[, target] * shifts[[target]]
      }
      if (any(!is.finite(log_weights))) {
        stop("Ising state log weights must be finite for exact enumeration.", call. = FALSE)
      }
      block_scale <- max(log_weights)
      weights <- exp(log_weights - block_scale)
      block_mass <- sum(weights)
      block_mean <- sum(weights * scores) / block_mass
      block_ss <- sum(weights * (scores - block_mean)^2)

      # Merge weighted central moments after rescaling both masses.
      scale <- max(log_scale[[condition]], block_scale)
      old_factor <- exp(log_scale[[condition]] - scale)
      new_factor <- exp(block_scale - scale)
      old_mass <- mass[[condition]] * old_factor
      new_mass <- block_mass * new_factor
      total_mass <- old_mass + new_mass
      mean_shift <- block_mean - means[[condition]]
      squared_deviations[[condition]] <-
        squared_deviations[[condition]] * old_factor + block_ss * new_factor +
        mean_shift^2 * old_mass * (new_mass / total_mass)
      means[[condition]] <- means[[condition]] + mean_shift * (new_mass / total_mass)
      mass[[condition]] <- total_mass
      log_scale[[condition]] <- scale
    }
  }
  list(mean = means, variance = squared_deviations / mass)
}

quicknet_binary_state_block <- function(indices, p) {
  states <- vapply(seq_len(p) - 1L, function(bit) {
    bitwAnd(bitwShiftR(indices, bit), 1L)
  }, integer(length(indices)))
  dim(states) <- c(length(indices), p)
  states
}

quicknet_nira_run_exact_conditions <- function(parameters, perturbation_type,
                                               amount_of_SDs_perturbation) {
  thresholds <- parameters$thresholds
  nodes <- names(thresholds)
  perturbation <- quicknet_nira_threshold_perturbation(
    thresholds, perturbation_type, amount_of_SDs_perturbation
  )
  changed <- thresholds + perturbation$direction * perturbation$threshold_delta
  differences <- changed - thresholds
  moments <- quicknet_nira_exact_moments(parameters, differences)
  statistics <- data.frame(
    condition = c("original", nodes),
    node = c(NA_character_, nodes),
    n = NA_integer_,
    mean_total_score = moments$mean,
    sd_total_score = sqrt(moments$variance),
    se_total_score = NA_real_,
    ci_lower = NA_real_,
    ci_upper = NA_real_,
    stringsAsFactors = FALSE
  )
  baseline <- statistics[1L, , drop = FALSE]
  interventions <- statistics[-1L, , drop = FALSE]
  rownames(interventions) <- NULL

  raw <- interventions$mean_total_score - baseline$mean_total_score
  pooled_sd <- sqrt((moments$variance[1L] + moments$variance[-1L]) / 2)
  pooled_sd[pooled_sd <= 0] <- NA_real_
  interventions$original_mean <- baseline$mean_total_score
  interventions$raw_mean_difference <- raw
  interventions$directional_effect <- perturbation$direction * raw
  interventions$absolute_mean_difference <- abs(raw)
  interventions$raw_cohen_d <- raw / pooled_sd
  interventions$cohen_d <- interventions$directional_effect / pooled_sd
  interventions$pooled_sd <- pooled_sd
  interventions$original_threshold <- unname(thresholds)
  interventions$intervened_threshold <- unname(changed)
  interventions$threshold_change <- unname(differences)
  interventions$threshold_delta <- perturbation$threshold_delta

  list(
    threshold_delta = perturbation$threshold_delta,
    baseline = list(statistics = baseline, total_scores = NULL, thresholds = thresholds),
    interventions = interventions,
    samples = NULL
  )
}

quicknet_nira_effect_rank <- function(effects, exact = FALSE) {
  # Treat differences at the scale of enumeration roundoff as ties.
  if (exact) effects <- round(effects, digits = 12L)
  rank(-effects, ties.method = "min", na.last = "keep")
}
