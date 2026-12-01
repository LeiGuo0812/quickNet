quicknet_ising_cutoff <- function(min_sum, selection = NULL, variables = NULL) {
  if (!is.null(selection)) {
    if (!is.list(selection) || is.null(names(selection)) || anyDuplicated(names(selection)) ||
        !all(names(selection) %in% c("type", "min_sum", "items", "population")) ||
        !identical(selection$type %||% "min_sum", "min_sum") || is.null(selection$min_sum)) {
      stop("selection must describe a known min_sum rule.", call. = FALSE)
    }
    if (!is.null(selection$items) && !is.null(variables) &&
        (anyDuplicated(selection$items) || !setequal(selection$items, variables))) {
      stop("Selection items must match the modeled binary variables.", call. = FALSE)
    }
    if (!is.null(selection$population) && (!is.character(selection$population) ||
        length(selection$population) != 1L || is.na(selection$population))) {
      stop("selection$population must be a single label.", call. = FALSE)
    }
    if (!is.null(min_sum) && !isTRUE(all.equal(min_sum, selection$min_sum))) {
      stop("min_sum conflicts with selection$min_sum.", call. = FALSE)
    }
    min_sum <- selection$min_sum
  }
  cutoff <- min_sum %||% -Inf
  if (!is.numeric(cutoff) || length(cutoff) != 1L || is.na(cutoff) ||
      (cutoff != -Inf && (!is.finite(cutoff) || cutoff != trunc(cutoff) ||
       (!is.null(variables) && cutoff > length(variables))))) {
    stop("min_sum must be an integer sum-score lower bound or -Inf.", call. = FALSE)
  }
  as.numeric(cutoff)
}

quicknet_ising_information <- function(x, cutoff, conditional) {
  x <- as.matrix(x)
  sums <- rowSums(x)
  counts <- vapply(seq_len(ncol(x)), function(j) {
    eligible <- if (conditional) sums - x[, j] >= cutoff else rep(TRUE, nrow(x))
    c(zero = sum(x[eligible, j] == 0), one = sum(x[eligible, j] == 1))
  }, numeric(2))
  data.frame(node = colnames(x) %||% paste0("var", seq_len(ncol(x))),
             zero = counts[1L, ], one = counts[2L, ], effective_n = colSums(counts))
}

quicknet_ising_selection <- function(x, min_sum = NULL, selection = NULL, backend) {
  cutoff <- quicknet_ising_cutoff(min_sum, selection, colnames(x))
  if (!is.finite(cutoff)) return(NULL)
  if (anyNA(x) || !all(as.matrix(x) %in% c(0, 1))) {
    stop("A finite min_sum requires complete binary 0/1 observations.", call. = FALSE)
  }
  if (any(rowSums(x) < cutoff)) {
    stop("Observed rows violate the declared min_sum selection rule.", call. = FALSE)
  }
  conditional <- identical(backend, "IsingFit")
  if (conditional && !"min_sum" %in% names(formals(IsingFit::IsingFit))) {
    stop("The installed IsingFit does not support min_sum.", call. = FALSE)
  }
  if (!conditional && !"min_sum" %in% names(formals(psychonetrics::Ising))) {
    stop("The installed psychonetrics does not support min_sum.", call. = FALSE)
  }
  counts <- quicknet_ising_information(x, cutoff, conditional)
  bad <- if (conditional) counts$zero < 2L | counts$one < 2L else counts$zero == 0L | counts$one == 0L
  if (any(bad)) {
    stop("Insufficient information above the selection boundary for: ",
         paste(counts$node[bad], collapse = ", "), ".", call. = FALSE)
  }
  list(type = "min_sum", min_sum = cutoff, items = colnames(x),
       population = selection$population %||% "Population before selection",
       coding = c(0L, 1L), backend = backend, selected_rows = nrow(x),
       information_type = if (conditional) "Conditional node regressions" else "Joint likelihood",
       information = counts)
}
