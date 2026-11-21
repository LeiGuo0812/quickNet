quicknet_nira_validate_bootstrap <- function(reps, engine, model) {
  if (!quicknet_nira_is_integer_count(reps, minimum = 0L) ||
      reps != trunc(reps) || reps == 1L) {
    stop("bootstrap_reps must be zero or an integer of at least two.", call. = FALSE)
  }
  if (reps == 0L) return(invisible(NULL))
  if (engine != "exact" || model != "ising") {
    stop(
      "Participant bootstrap requires an exploratory Ising fit (model = 'ising') and the exact engine.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

quicknet_nira_run_bootstrap <- function(fit, settings, stage_stream) {
  refit_args <- quicknet_cross_refit_args(fit)
  quicknet_check_row_args(refit_args$backend_args, "NIRA participant bootstrap")
  data <- fit$data
  nodes <- colnames(data)
  reps <- settings$bootstrap_reps
  rep_names <- paste0("rep_", seq_len(reps))
  streams <- quicknet_nira_expand_stream(stage_stream, reps)
  effects <- matrix(NA_real_, reps, length(nodes), dimnames = list(rep_names, nodes))
  ranks <- effects
  means <- matrix(
    NA_real_, reps, length(nodes) + 1L,
    dimnames = list(rep_names, c("original", nodes))
  )
  doses <- stats::setNames(rep(NA_real_, reps), rep_names)
  errors <- rep(NA_character_, reps)

  for (b in seq_len(reps)) {
    draw <- tryCatch(
      quicknet_nira_with_stream(streams[[b]], {
        rows <- sample.int(nrow(data), nrow(data), replace = TRUE)
        refit <- do.call(
          quicknet_fit_cross_sectional,
          c(list(data = data[rows, , drop = FALSE]), refit_args)
        )
        issue <- quicknet_fit_failure_reason(refit)
        if (!is.null(issue)) stop(issue, call. = FALSE)
        quicknet_nira_run_exact_conditions(
          quicknet_nira_extract_parameters(refit),
          settings$perturbation_type,
          settings$amount_of_SDs_perturbation
        )
      }),
      error = function(e) e
    )
    if (inherits(draw, "error")) {
      errors[[b]] <- conditionMessage(draw)
    } else {
      effects[b, ] <- draw$interventions$directional_effect
      ranks[b, ] <- quicknet_nira_effect_rank(effects[b, ], exact = TRUE)
      means[b, ] <- c(draw$baseline$statistics$mean_total_score, draw$interventions$mean_total_score)
      doses[[b]] <- draw$threshold_delta
    }
  }

  valid <- is.na(errors)
  valid_reps <- sum(valid)
  failed_reps <- sum(!valid)
  if (failed_reps > 0L) {
    warning(
      failed_reps, " of ", reps, " NIRA participant bootstrap refits failed. ",
      "Bootstrap summaries use successful refits. Details are in stability$failure_records.",
      call. = FALSE
    )
  }
  rank_summary <- quicknet_nira_summarize_ranks(
    ranks[valid, , drop = FALSE], abs(effects[valid, , drop = FALSE]),
    settings$top_n, failed_reps
  )
  effect_summary <- if (valid_reps > 0L) {
    draws <- effects[valid, , drop = FALSE]
    intervals <- if (valid_reps >= 2L) {
      apply(draws, 2L, stats::quantile, probs = c(0.025, 0.975), names = FALSE)
    } else {
      matrix(NA_real_, 2L, length(nodes))
    }
    data.frame(
      node = nodes,
      mean_directional_effect = unname(colMeans(draws)),
      se_directional_effect = unname(apply(draws, 2L, stats::sd)),
      ci_lower = unname(intervals[1L, ]),
      ci_upper = unname(intervals[2L, ]),
      stringsAsFactors = FALSE
    )
  }

  c(list(
    source = "participant_bootstrap",
    method = "Participant bootstrap of re-estimated Ising networks",
    unit = "participant row",
    tie_method = "shared minimum rank, with effects rounded to 12 decimal places for ranking",
    requested_reps = reps,
    valid_reps = valid_reps,
    failed_reps = failed_reps,
    failed_rep_indices = which(!valid),
    failure_records = data.frame(repetition = which(!valid), error = errors[!valid]),
    condition_means = means,
    directional_effects = effects,
    threshold_deltas = doses,
    rank_matrix = ranks[valid, , drop = FALSE],
    effect_summary = effect_summary
  ), rank_summary)
}
