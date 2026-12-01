# Synthetic data for the integration tests and validation runs.
qn_nodes <- c("x", "y")
qn_beta <- function() matrix(c(.35, .30, -.08, .28), 2L)
qn_sigma <- function() matrix(c(1, .38, .38, 1), 2L)

qn_panel <- function(n = 400L, waves = 4L, scenario = "stationary") {
  B <- qn_beta()
  S <- qn_sigma()
  V <- matrix(solve(diag(4L) - kronecker(B, B), as.vector(S)), 2L)
  U <- matrix(stats::rnorm(2L * n), n) %*% chol(matrix(c(.7, .15, .15, .7), 2L))
  X <- matrix(stats::rnorm(2L * n), n) %*% chol(V)
  if (scenario == "initial") X <- X * 1.7
  out <- vector("list", waves)
  for (wave in seq_len(waves)) {
    if (wave > 1L) {
      b <- B
      s <- S
      if (scenario == "temporal" && wave == 3L) b[2L, 1L] <- -.65
      if (scenario == "innovation" && wave == 3L) s <- s * 2
      if (scenario == "contemporaneous" && wave == 3L) s[1L, 2L] <- s[2L, 1L] <- -.5
      X <- X %*% t(b) + matrix(stats::rnorm(2L * n), n) %*% chol(s)
    }
    y <- U + X
    if (scenario == "means" && wave == 3L) y <- sweep(y, 2L, c(.85, -.6), "+")
    out[[wave]] <- data.frame(id = seq_len(n), time = wave, x = y[, 1L], y = y[, 2L])
  }
  do.call(rbind, out)
}

qn_panel_groups <- function(n1 = 180L, n2 = 180L, scenario = "equal", missing = FALSE, sparse = FALSE) {
  B <- qn_beta()
  S <- qn_sigma()
  if (sparse) B[1L, 2L] <- 0
  make <- function(n, B, S) {
    V <- matrix(solve(diag(4L) - kronecker(B, B), as.vector(S)), 2L)
    U <- matrix(stats::rnorm(2L * n, sd = .65), n)
    X <- matrix(stats::rnorm(2L * n), n) %*% chol(V)
    out <- lapply(1:4, function(time) {
      if (time > 1L) X <<- X %*% t(B) + matrix(stats::rnorm(2L * n), n) %*% chol(S)
      data.frame(id = seq_len(n), time = time, x = (U + X)[, 1L], y = (U + X)[, 2L])
    })
    do.call(rbind, out)
  }
  a <- make(n1, B, S)
  if (scenario %in% c("temporal", "both")) B[2L, 1L] <- -.35
  if (scenario %in% c("contemporaneous", "both")) S[1L, 2L] <- S[2L, 1L] <- -.40
  b <- make(n2, B, S)
  b$id <- b$id + n1
  dat <- rbind(transform(a, group = "A"), transform(b, group = "B"))
  if (missing) dat$x[sample.int(nrow(dat), nrow(dat) %/% 12L)] <- NA_real_
  dat
}

qn_series <- function(n = 2L, time = 300L, scenario = "equal", paired = FALSE,
                      mnet = FALSE, imbalance = FALSE) {
  count <- n
  if (paired) count <- n * 2L
  ids <- seq_len(count)
  group <- if (paired) rep(1:2, each = n) else
    if (imbalance) rep(1:2, c(n %/% 3L, n - n %/% 3L)) else rep(1:2, length.out = n)
  u <- matrix(stats::rnorm(n * 2L, sd = .65), n)
  rand <- matrix(stats::rnorm(n * 4L, sd = if (mnet) .09 else 0), 4L)
  out <- lapply(ids, function(i) {
    id <- (i - 1L) %% n + 1L
    B <- qn_beta() + matrix(rand[, id], 2L)
    S <- qn_sigma()
    if (group[i] == 2L) {
      if (scenario %in% c("temporal", "partial", "both")) B[2L, 1L] <- B[2L, 1L] - .55
      if (scenario %in% c("contemporaneous", "both")) S[1L, 2L] <- S[2L, 1L] <- -.40
    }
    e <- matrix(stats::rnorm(2L * (time + 50L)), ncol = 2L) %*% chol(S)
    X <- e * if (scenario == "high_noise") 2 else 1
    for (j in 2:nrow(X)) {
      innovation <- if (scenario == "heteroskedastic" && j > nrow(X) / 2) 2 else 1
      X[j, ] <- drop(B %*% X[j - 1L, ]) + X[j, ] * innovation
    }
    X <- tail(X, time)
    if (mnet) X <- sweep(X, 2L, u[id, ], "+")
    if (scenario == "trend") X[, 1L] <- X[, 1L] + seq(-1, 2, length.out = nrow(X))
    data.frame(id = id, time = seq_len(time), day = 1L,
      group = c("A", "B")[group[i]], x = X[, 1L], y = X[, 2L])
  })
  do.call(rbind, out)
}

qn_ising <- function(n = 1200L, beta = 1, scenario = "base") {
  X <- as.matrix(expand.grid(a = 0:1, b = 0:1, c = 0:1, d = 0:1))
  W <- matrix(c(0, .72, 0, .4, .72, 0, -.5, 0, 0, -.5, 0, .7, .4, 0, .7, 0), 4L)
  tau <- c(-.4, .3, -.25, .1)
  if (scenario == "heterogeneous") W[3L, 4L] <- W[4L, 3L] <- -.65
  if (scenario == "uniform") {
    W[] <- 0
    tau[] <- 0
  }
  logp <- beta * (drop(X %*% tau) + rowSums((X %*% W) * X) / 2)
  pick <- if (scenario == "uniform") rep(seq_len(nrow(X)), length.out = n) else
    sample.int(nrow(X), n, replace = TRUE, prob = exp(logp - max(logp)))
  out <- as.data.frame(X[pick, , drop = FALSE])
  attr(out, "truth") <- list(omega = W, tau = tau, beta = beta)
  out
}

qn_ggm <- function() {
  x <- matrix(c(0, .25, 0, .25, 0, .2, 0, .2, 0), 3L)
  dimnames(x) <- list(letters[1:3], letters[1:3])
  x
}
