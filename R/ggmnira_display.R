#' @export
print.quicknet_ggmnira <- function(x, ...) {
  cat("<quicknet_ggmnira>\n")
  cat(x$report, "\n", sep = "")
  invisible(x)
}

#' @export
summary.quicknet_ggmnira <- function(object, ...) {
  object$rankings
}

#' @export
plot.quicknet_ggmnira <- function(x, type = c("auto", "rank", "node_change"),
                                 top_n = 20, target = NULL,
                                 perturbation_id = NULL, target_construct = NULL,
                                 source_construct = NULL, ...) {
  type <- match.arg(type)
  if (!quicknet_is_positive_integer(top_n)) {
    stop("top_n must be a positive integer.", call. = FALSE)
  }
  if (type == "auto") type <- "rank"
  rows <- x$rankings
  selectors <- list(target = target, source_construct = source_construct,
                    target_construct = target_construct)
  for (field in names(selectors)) {
    value <- selectors[[field]]
    if (is.null(value)) next
    if (!is.character(value) || length(value) != 1L || is.na(value) || !nzchar(value)) {
      stop(field, " must be a single non-empty character value.", call. = FALSE)
    }
    rows <- rows[which(rows[[field]] == value), , drop = FALSE]
  }
  if (!is.null(perturbation_id)) {
    valid_label <- is.character(perturbation_id) && length(perturbation_id) == 1L &&
      !is.na(perturbation_id) && nzchar(perturbation_id)
    if (!valid_label && !quicknet_is_positive_integer(perturbation_id)) {
      stop("perturbation_id must be a single non-empty character value or positive integer.", call. = FALSE)
    }
    rows <- rows[which(rows$perturbation_id == perturbation_id), , drop = FALSE]
  }
  if (!nrow(rows)) stop("No GGMNIRA results match the requested selection.", call. = FALSE)

  if (type == "rank") {
    return(quicknet_ggmnira_rank_plot(rows, top_n))
  }
  if (nrow(rows) > 1L) {
    stop("Select one perturbation with perturbation_id or with target and, for cross-marginal results, target_construct.",
         call. = FALSE)
  }
  changes <- x$node_changes[x$node_changes$perturbation_id == rows$perturbation_id, , drop = FALSE]
  if (!nrow(changes)) stop("No model-implied mean changes are available for this perturbation.", call. = FALSE)
  changes <- utils::head(changes[order(abs(changes$mean_change), decreasing = TRUE), , drop = FALSE], top_n)
  changes$plot_node <- factor(changes$node, levels = rev(changes$node))
  label <- if (is.na(rows$target_construct)) rows$target else paste(rows$target, "to", rows$target_construct)
  ggplot2::ggplot(changes, ggplot2::aes(x = mean_change, y = plot_node)) +
    ggplot2::geom_vline(xintercept = 0, colour = "grey70") +
    ggplot2::geom_col(fill = "#3b6f8f", width = 0.72) +
    ggplot2::labs(title = "GGMNIRA model-implied mean changes", subtitle = label,
                  x = "Change in model-implied mean", y = NULL) +
    ggplot2::theme_minimal(base_size = 12)
}

quicknet_ggmnira_rank_plot <- function(rows, top_n) {
  cross <- any(!is.na(rows$target_construct))
  rows <- rows[order(rows$source_construct, rows$target_construct, rows$rank,
                     rows$perturbation_id, na.last = FALSE), , drop = FALSE]
  if (cross) {
    pairs <- interaction(rows$source_construct, rows$target_construct,
                         drop = TRUE, sep = "\u001f")
    rows <- do.call(rbind, lapply(split(rows, pairs), utils::head, n = top_n))
  } else {
    rows <- utils::head(rows, top_n)
  }
  key <- as.character(seq_len(nrow(rows)))
  rows$plot_target <- factor(key, levels = rev(key))
  labels <- stats::setNames(rows$target, key)
  p <- ggplot2::ggplot(rows, ggplot2::aes(x = KL, y = plot_target)) +
    ggplot2::geom_col(fill = "#3b6f8f", width = 0.72) +
    ggplot2::scale_y_discrete(labels = labels) +
    ggplot2::labs(title = "GGMNIRA ranking", x = "KL divergence", y = NULL) +
    ggplot2::theme_minimal(base_size = 12)
  if (cross) {
    p <- p + ggplot2::facet_wrap(~ source_construct + target_construct, scales = "free_y",
                               labeller = ggplot2::label_both)
  }
  p
}

quicknet_report_ggmnira <- function(fit) {
  structure(list(
    model = fit$model,
    method = fit$method,
    settings = data.frame(parameter = names(fit$settings),
                          value = vapply(fit$settings, quicknet_report_collapse, character(1)),
                          stringsAsFactors = FALSE),
    metrics = fit$metrics,
    rankings = fit$rankings,
    node_joint = fit$node_joint,
    cross_marginal = fit$cross_marginal,
    construct_joint = fit$construct_joint,
    node_changes = fit$node_changes,
    rank_gaps = fit$rank_gaps,
    bootstrap = fit$bootstrap,
    references = fit$references,
    text = fit$report
  ), class = "quicknet_report")
}
utils::globalVariables(c("KL", "mean_change", "plot_node", "plot_target"))
