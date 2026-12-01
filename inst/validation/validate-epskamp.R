# Rscript inst/validation/validate-epskamp.R [A|B|C|D|E|F|G|H|I|all] OUTPUT_DIR
# Run against an installed quickNet. Each module has its own resumable file.
suppressPackageStartupMessages(library(quickNet))
args <- commandArgs(trailingOnly = TRUE)
module <- if (length(args)) match.arg(toupper(args[1L]), c(LETTERS[1:9], "ALL")) else "ALL"
dir <- if (length(args) >= 2L) args[2L] else file.path(tempdir(), "epskamp-validation")
dir.create(dir, showWarnings = FALSE, recursive = TRUE)
source(system.file("validation", "epskamp-fixtures.R", package = "quickNet", mustWork = TRUE))

# Fixed after the API pilot (B=2, two mnet cases), before evaluating any
# repeated results. These budgets describe uncertainty at modest precision.
R <- c(A = 40L, B = 8L, C = 40L, D = 24L, E = 8L, F = 40L, G = 30L, H = 120L, I = 1L)
B <- 19L
scenarios <- list(
  A = c("stationary", "temporal", "contemporaneous", "means", "innovation", "initial"),
  B = c("high_noise", "trend", "heteroskedastic"),
  C = c("none", "light", "heavy", "boundary"),
  D = c("equal", "temporal", "contemporaneous", "both", "sparse", "unbalanced", "missing"),
  E = c("equal_independent", "partial_independent", "equal_paired", "partial_paired", "equal_unbalanced"),
  F = c("equal_dense", "different_dense", "heterogeneous_dense", "equal_sparse",
        "different_sparse", "heterogeneous_partial", "no_anchor"),
  G = c("equal_saturated", "different_saturated", "equal_pruned", "different_pruned"),
  H = c("80", "120", "500"),
  I = c("ising", "recoded", "gaussian", "unstable")
)

outcome <- function(success = TRUE, statistic = NA_real_, decision = NA,
                    endpoint = "primary", warnings = "", error = "",
                    fit_success = as.integer(success), draws = NA_integer_, draw_fit_success = NA_integer_) {
  if (is.null(decision)) decision <- NA
  if (is.null(statistic)) statistic <- NA_real_
  data.frame(endpoint, attempted = 1L, fit_success, valid_statistic = as.integer(is.finite(statistic)),
    decision_available = as.integer(!is.na(decision)), statistic, decision, draws,
    draw_fit_success, warnings, error)
}

check_A <- function(s) {
  a <- PanelStationarity(qn_panel(scenario = s), qn_nodes, timevar = "time", design = "long",
                         keep_models = FALSE)
  tab <- a$table
  do.call(rbind, lapply(seq_len(nrow(tab)), function(i) {
    verdict <- tab$decision[i]
    decision <- if (isTRUE(tab$tested[i]) && !grepl("failed|undefined|depends", verdict))
      startsWith(verdict, "rejected") || startsWith(verdict, "released") else NA
    outcome(a$status == "ok", (tab$Chisq_diff %||% rep(NA_real_, nrow(tab)))[i], decision,
      tab$step[i], paste(a$warnings, collapse = " | "), a$stop_reason %||% "")
  }))
}

check_B <- function(s) {
  d <- qn_series(24L, 55L, scenario = s, mnet = TRUE)
  d <- d[!(d$id == 1 & d$time %in% c(19L, 20L)), ]
  fit <- LongitudinalNet(d, qn_nodes, day = "day", beep = "time", model = "mlVAR",
    temporal = "orthogonal", contemporaneous = "orthogonal")
  a <- LongitudinalCheck(fit, subjects = c(1, 2))
  error <- a$empirical[[1L]] - a$predicted[[1L]] - a$residuals[[1L]]
  outcome(a$status == "ok", max(abs(error), na.rm = TRUE), length(a$segments[[1L]]) == 2L,
          "native_reconstruction_error", paste(a$warnings, collapse = " | "))
}

check_C <- function(s) {
  d <- qn_ising(if (s == "boundary") 800L else 1200L)
  true <- attr(d, "truth")$omega
  cut <- switch(s, none = -Inf, light = 1, heavy = 2, boundary = 4)
  d <- d[rowSums(d) >= cut, ]
  corrected <- function(cutoff) {
    f <- quickNet(d, model = "ising", min_sum = cutoff, DoNotPlot = TRUE, gamma = .1)
    sqrt(mean((unname(f$graph)[upper.tri(true)] - true[upper.tri(true)])^2))
  }
  do.call(rbind, lapply(c("corrected", "uncorrected"), function(key) {
    e <- tryCatch(corrected(if (key == "corrected") cut else -Inf), error = identity)
    if (inherits(e, "error")) outcome(FALSE, endpoint = key, error = conditionMessage(e)) else
      outcome(TRUE, e, endpoint = key)
  }))
}

check_D <- function(s) {
  effect <- if (s %in% c("temporal", "contemporaneous", "both")) s else "equal"
  d <- qn_panel_groups(n1 = if (s == "unbalanced") 150L else 220L, n2 = 220L,
    scenario = effect, missing = s == "missing", sparse = s == "sparse")
  out <- LongitudinalCompare(d, qn_nodes, "id", timevar = "time", groups = "group",
    control = list(structure = if (s == "sparse") "pruned" else "saturated",
      partial_prune = TRUE, criterion = "BIC"))
  p <- out$parameter_states
  intended <- c("temporal", "both")
  expected <- if (!is.null(p)) with(p, ifelse(matrix == "beta" & row == 2 & col == 1 &
    effect %in% intended | matrix == "omega_zeta_within" & effect %in% c("contemporaneous", "both"),
    "group-specific", ifelse(s == "sparse" & matrix == "beta" & row == 1 & col == 2, "fixed zero",
                            "shared")))
  recovery <- if (!is.null(expected)) mean(p$state == expected) else NA_real_
  rows <- out$table
  rbind(do.call(rbind, lapply(seq_len(nrow(rows)), function(i) {
    outcome(!is.null(out$models$free), rows$LR[i],
      if (rows$decision[i] != "unavailable") rows$decision[i] == "different",
      rows$label[i], error = paste(unlist(lapply(out$diagnostics, "[[", "error")), collapse = " | "))
  })), outcome(!is.null(out$models$partial_prune), recovery, endpoint = "local_state_recovery"))
}

check_E <- function(s) {
  paired <- endsWith(s, "paired")
  d <- qn_series(n = 24L, time = 45L, scenario = if (startsWith(s, "partial")) "partial" else "equal",
    paired = paired, mnet = TRUE, imbalance = endsWith(s, "unbalanced"))
  a <- LongitudinalCompare(d, qn_nodes, "id", timevar = "time", groups = "group",
    design = "intensive", method = "mnet", control = list(paired = paired, seed = .validation_seed,
      permutations = B))
  do.call(rbind, lapply(seq_len(nrow(a$table)), function(i) {
    p <- a$table$p_mc[i]
    outcome(a$status != "failed", p, if (is.finite(p)) p <= .05, a$table$label[i],
      paste(a$warnings, collapse = " | "), a$error %||% "", draws = B, draw_fit_success = a$fit_success)
  }))
}

check_F <- function(s) {
  beta <- if (startsWith(s, "different")) 1.55 else 1
  variant <- if (s == "no_anchor") "uniform" else "base"
  d <- rbind(transform(qn_ising(800L, scenario = variant), grp = "A"),
    transform(qn_ising(848L, beta, if (startsWith(s, "heterogeneous")) "heterogeneous" else variant), grp = "B"))
  a <- TemperatureNet(d, letters[1:4], "grp", reference = "A",
    structure = if (s == "no_anchor") "sparse" else sub("^.*_", "", s))
  temp <- a$table[2L, ]
  verdict <- a$comparisons$decision[1L]
  coverage <- if (!is.na(temp$temperature_lower)) 1 / beta >= temp$temperature_lower &&
    1 / beta <= temp$temperature_upper
  errors <- paste(c(a$reason, unlist(lapply(a$diagnostics, "[[", "error"))), collapse = " | ")
  rbind(outcome(!is.null(a$models$shared_structure), temp$beta - beta,
      if (verdict != "unavailable") verdict == "different", "beta_bias_select_different", error = errors),
    outcome(!is.null(a$models$shared_structure), temp$temperature, coverage %||% NA, "temperature_coverage",
      error = errors),
    outcome(!is.null(a$models$shared_structure), decision = a$status == "unidentified",
      endpoint = "unidentified", error = errors))
}

check_G <- function(s) {
  d <- qn_series(scenario = if (startsWith(s, "different")) "both" else "equal")
  a <- LongitudinalCompare(d, qn_nodes, "id", timevar = "time", design = "time_series",
    method = "init", control = list(structure = sub("^.*_", "", s)))
  p <- a$table[match(a$primary, a$table$label), , drop = FALSE]
  outcome(!is.null(a$models$free), p$LR, if (p$decision != "unavailable") p$decision == "different",
    error = paste(unlist(lapply(a$diagnostics, "[[", "error")), collapse = " | "))
}

check_H <- function(s) {
  out <- NetworkFitCalibration(network = qn_ggm(), n = as.integer(s), nsim = R["H"], seed = .validation_seed,
    misspecification = data.frame(from = "a", to = "c", weight = c(.10, .25),
      scenario = c("weak", "strong")), control = list(design_source = "prespecified"))
  stopifnot(all(out$draws$n == as.integer(s)))
  # Keep one row per simulated sample, so each repeated fit is counted.
  d <- subset(out$draws, scenario != "calibration")
  for (m in c("cfi", "tli", "rmsea", "srmr")) {
    k <- match(paste(m, d$scenario), out$table$label)
    stat <- d[[m]]
    cutoff <- out$table$cutoff[k]
    higher <- out$table$higher_is_better[k]
    acceptance <- ifelse(higher, stat >= cutoff, stat <= cutoff)
    decision <- ifelse(d$scenario == "validation", acceptance, !acceptance)
    yield <- data.frame(replication = d$replication, endpoint = out$table$label[k],
      attempted = 1L, fit_success = as.integer(d$fit_success), valid_statistic = as.integer(is.finite(stat)),
      decision_available = as.integer(!is.na(decision)), statistic = stat, decision,
      draws = NA_integer_, draw_fit_success = NA_integer_, warnings = d$warnings, error = d$failure,
      cutoff = cutoff)
    if (m == "cfi") rows <- yield else rows <- rbind(rows, yield)
  }
  rows
}

check_I <- function(s) {
  W <- matrix(c(0, .5, .5, 0), 2L)
  if (s == "ising") {
    a <- NetworkLandscape(list(omega = W * 0, tau = c(0, 0), beta = 1))
    return(outcome(statistic = max(abs(a$table$probability - c(1, 2, 1) / 4))))
  }
  if (s == "recoded") {
    tau <- c(-.3, .4)
    a <- NetworkLandscape(list(omega = W, tau = tau, beta = 1.5))
    b <- NetworkLandscape(list(omega = W / 4, tau = tau / 2 + rowSums(W) / 4,
      beta = 1.5, responses = c(-1, 1)))
    return(outcome(statistic = max(abs(a$table$probability - b$table$probability))))
  }
  if (s == "unstable") {
    e <- tryCatch(NetworkLandscape(list(B = diag(2), Sigma = diag(2), mu = c(0, 0))), error = identity)
    return(outcome(decision = inherits(e, "error")))
  }
  a <- NetworkLandscape(list(B = qn_beta(), Sigma = qn_sigma(), nu = c(.15, -.2)))
  outcome(statistic = a$table$lyapunov_residual)
}

summarize_checks <- function(d) {
  do.call(rbind, lapply(split(d, list(d$scenario, d$endpoint), drop = TRUE), function(x) {
    n <- sum(x$decision_available)
    r <- sum(x$decision, na.rm = TRUE)
    p <- if (n > 0) r / n else NA_real_
    ci <- if (n > 0) stats::binom.test(r, n)$conf.int else rep(NA_real_, 2L)
    nums <- x$statistic[is.finite(x$statistic)]
    data.frame(scenario = x$scenario[1L], endpoint = x$endpoint[1L], attempted = sum(x$attempted),
      fit_success = sum(x$fit_success), valid_statistic = sum(x$valid_statistic), decision_available = n,
      decision_true = r, rate = p, mcse = sqrt(p * (1 - p) / n), lower = ci[1L], upper = ci[2L],
      mean_statistic = if (length(nums)) mean(nums) else NA_real_,
      se_mean = if (length(nums) > 1L) stats::sd(nums) / sqrt(length(nums)) else NA_real_,
      permutations = if (any(!is.na(x$draws))) sum(x$draws, na.rm = TRUE) else NA_integer_,
      permutations_fitted = if (any(!is.na(x$draws))) sum(x$draw_fit_success, na.rm = TRUE) else NA_integer_)
  }))
}

run_module <- function(id) {
  checkpoint <- file.path(dir, paste0(id, "-draws.csv"))
  d <- if (file.exists(checkpoint)) utils::read.csv(checkpoint, stringsAsFactors = FALSE)
  fun <- get(paste0("check_", id))
  for (k in seq_along(scenarios[[id]])) {
    s <- scenarios[[id]][k]
    reps <- if (id == "H") 1L else seq_len(R[id])
    for (i in reps) {
      if (!is.null(d) && any(d$scenario == s & d$replication == i)) next
      .validation_seed <<- 3917L + match(id, names(scenarios)) * 100000L + k * 1000L + i
      set.seed(.validation_seed)
      notes <- character()
      ans <- tryCatch(withCallingHandlers(fun(s), warning = function(w) {
        notes <<- c(notes, conditionMessage(w))
        invokeRestart("muffleWarning")
      }), error = function(e) outcome(FALSE, error = conditionMessage(e), endpoint = "failure"))
      if (!"replication" %in% names(ans)) ans$replication <- i
      if (id == "H" && !"cutoff" %in% names(ans)) ans$cutoff <- NA_real_
      ans$scenario <- s
      ans$seed <- .validation_seed
      ans$warnings <- trimws(paste(ans$warnings, paste(unique(notes), collapse = " | ")))
      d <- rbind(d, ans)
      # Hold the prior checkpoint until the replacement is written.
      ready <- paste0(checkpoint, ".new")
      utils::write.csv(d, ready, row.names = FALSE)
      if (!file.rename(ready, checkpoint)) stop("Could not update the validation checkpoint.")
    }
    message(id, " ", s, " completed")
  }
  utils::write.csv(summarize_checks(d), file.path(dir, paste0(id, "-summary.csv")), row.names = FALSE)
  versions <- c("quickNet", "psychonetrics", "mlVAR", "mnet", "VARcheck", "bootnet", "IsingFit", "graphicalVAR")
  writeLines(c(R.version.string, R.version$platform,
    vapply(versions, function(x) paste(x, as.character(utils::packageVersion(x))), character(1))),
    file.path(dir, paste0(id, "-versions.txt")))
}

`%||%` <- function(x, y) if (is.null(x)) y else x
for (id in if (module == "ALL") names(scenarios) else module) run_module(id)
