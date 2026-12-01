![QuickNet](https://github.com/LeiGuo0812/quickNet/assets/50766698/240de5bc-e4a9-41ef-b04e-97e4e6b9878b)

# quickNet

[中文](README.zh-CN.md)

`quickNet` provides a compact interface for estimating, plotting, summarizing, and comparing psychological networks in R. The main fitting functions return `quicknet_fit` objects for cross-sectional, cross-lagged panel, and intensive longitudinal network models. The main legacy function names are still available.

## Installation

### Install from GitHub

```r
if (!require(devtools)) {
  install.packages("devtools")
}

devtools::install_github("LeiGuo0812/quickNet")
```

### Install from a local ZIP file

Click `Code -> Download ZIP`, then set your R working directory to the folder containing the downloaded ZIP file.

```r
if (!require(devtools)) {
  install.packages("devtools")
}

devtools::install_local("quickNet-main.zip")
```

Some models require optional backend packages: `PanelNet(model = "clpn")` requires `glmnet`, `PanelNet(model = "ri_clpm" / "panel_gvar" / "panel_var")` requires `psychonetrics`, `LongitudinalNet(model = "graphicalVAR")` requires `graphicalVAR`, `LongitudinalNet(model = "mlVAR")` requires `mlVAR`, and `LongitudinalNet(model = "psychonetrics_gvar")` requires `psychonetrics`.
Additional optional modules use `powerly`, `psychonetrics`, `lavaan`, and `MASS` for sample size planning, confirmatory networks, latent/residual networks, and SEM-based panel networks.

The analysis workflows also use optional backends. `PanelStationarity()` needs
psychonetrics 0.17.5 or later, IVPP and INIT need 0.17.8 or later, and
`TemperatureNet()` needs 0.15.9 or later. `NetworkFitCalibration()` also uses
psychonetrics. `LongitudinalCheck()` needs mlVAR 0.7.3 or later and uses
VARcheck for plots. The experimental mnet comparison needs mnet 0.1.4 or
later, mlVAR 0.7.3 or later, and callr.

## Unified Output

Main model-fitting functions return a `quicknet_fit` object. Common fields are:

```r
library(quickNet)
set.seed(101)

precision <- diag(6)
precision[cbind(1:5, 2:6)] <- -0.25
precision <- precision + t(precision) - diag(diag(precision))
continuous_data <- as.data.frame(
  matrix(rnorm(300 * 6), 300, 6) %*% chol(solve(precision))
)
names(continuous_data) <- paste0("x", 1:6)
head(continuous_data)

fit <- quickNet(continuous_data, model = "EBICglasso", pie = FALSE)

fit$graph             # Default network matrix
fit$networks          # Network layers
fit$edges             # Edge table
fit$nodes             # Node-level table
summary(fit)
plot(fit)
```

Use `model_registry()` to inspect the package-level model map, including the
model family, backend, analysis type, network layers, reportable quantities,
key references, and known limitations.

```r
library(quickNet)
set.seed(102)

precision <- diag(3)
precision[cbind(1:2, 2:3)] <- -0.25
precision <- precision + t(precision) - diag(diag(precision))
continuous_data <- as.data.frame(
  matrix(rnorm(120 * 3), 120, 3) %*% chol(solve(precision))
)
names(continuous_data) <- paste0("x", 1:3)
head(continuous_data)

model_registry()
model_registry("ConfirmatoryNet")
check_input(continuous_data, model = "correlation")
fit <- quickNet(continuous_data, model = "correlation", pie = FALSE)
fit$meta$backend_settings
summary(fit)
```

`quicknet_report(fit)` returns academic reporting tables. For
psychonetrics-backed models, the report includes `fit_indices`, `parameters`,
`modification_indices`, and `constraints` in addition to the common sample,
network, edge, and node summaries.

`PanelStationarity()`, `LongitudinalCheck()`, `LongitudinalCompare()`,
`TemperatureNet()`, `NetworkFitCalibration()`, and `NetworkLandscape()` return
`quicknet_analysis` objects. Use `summary()` to view the main table, `$status`
to check the analysis outcome, and `quicknet_report()` to extract reporting
tables. Each example below identifies additional fields for its workflow.

## Available Models

| Data type | Function | Model name | Brief description |
| --- | --- | --- | --- |
| Cross-sectional continuous data | `quickNet()` | `"EBICglasso"` | Sparse Gaussian graphical model estimated with EBICglasso. This is the default option for continuous psychological network data. |
| Cross-sectional continuous data | `quickNet()` | `"correlation"` | Zero-order correlation network. Edges represent pairwise associations without conditioning on other variables. |
| Cross-sectional continuous data | `quickNet()` | `"partial"` | Partial correlation network. Edges represent conditional associations after adjusting for all other nodes. |
| Cross-sectional binary data | `quickNet()` | `"ising"` | Ising model for 0/1 variables. Useful for binary symptoms, endorsements, or event indicators. |
| Cross-sectional ordinal data | `quickNet()` | `"ordinal"` | Ordinal association network based on polychoric-style correlations. Useful for Likert-type items. |
| Cross-sectional mixed data | `quickNet()` | `"mgm"` | Mixed Graphical Model for combinations of Gaussian, categorical, and other variable types. |
| Wide-format panel data | `PanelNet()` | `"clpn"` | Cross-lagged panel network. Edges are directed from previous-wave nodes to next-wave nodes. |
| Wide-format panel data | `PanelNet()` | `"ri_clpm"` | Random-intercept cross-lagged panel model via `psychonetrics`, separating within-person dynamics from stable between-person differences. |
| Wide-format panel data | `PanelNet()` | `"panel_gvar"` | Panel graphical VAR via `psychonetrics::panelgvar()`, returning temporal, within-person, and between-person network layers. |
| Wide-format panel data | `PanelNet()` | `"panel_var"` | Panel VAR via `psychonetrics::panelvar()`, returning temporal and covariance-based within/between layers. |
| Wide-format panel data | `PanelSEMNet()` | `"panel_sem"` | SEM-based cross-lagged panel network with lavaan fit indices. |
| Long-format intensive longitudinal data | `LongitudinalNet()` | `"graphicalVAR"` | Multilevel graphical VAR model returning temporal, contemporaneous, and between-person networks. |
| Long-format intensive longitudinal data | `LongitudinalNet()` | `"mlVAR"` | Multilevel VAR model via `mlVAR`, also returning temporal, contemporaneous, and between-person networks. |
| Long-format intensive longitudinal data | `LongitudinalNet()` | `"psychonetrics_gvar"` | Lag-1 graphical VAR via `psychonetrics::gvar()`, returning temporal and contemporaneous networks. |
| Time-ordered mixed data | `MixedVARNet()` | `"mixedVAR"` | Mixed vector autoregressive network for continuous and categorical time-series variables. |
| Time-ordered mixed data | `TimeVaryingNet()` | `"time_varying_mvar"` | Time-varying mixed VAR networks estimated at user-defined time points. |
| Cross-sectional continuous data | `ConfirmatoryNet()` | `"confirmatory_ggm"` | Confirmatory Gaussian graphical model with user-specified free and fixed edges. |
| CFA/SEM data | `LatentNet()` | `"latent_network"` | Latent-variable correlation network and optional residual item network after CFA. |
| CFA/SEM data | `LatentNet()` | `"lvm"` | Psychonetrics latent variable model with latent and residual covariance layers. |
| CFA/SEM data | `LatentNet()` | `"lnm"` | Psychonetrics latent network model; the latent network is estimated as a GGM. |
| CFA/SEM data | `LatentNet()` | `"rnm"` | Psychonetrics residual network model; the residual item network is estimated as a GGM. |
| CFA/SEM data | `LatentNet()` | `"lrnm"` | Psychonetrics latent-and-residual network model with both GGM layers. |
| Meta-analytic correlation/covariance data | `MetaNet()` | `"meta_ggm"` | Psychonetrics meta-analytic Gaussian graphical model from multiple study matrices or study-level raw data. |
| Meta-analytic correlation/covariance data | `MetaNet()` | `"meta_cor"` | Psychonetrics meta-analytic pooled correlation network. |
| Meta-analytic intensive longitudinal data | `MetaNet()` | `"meta_gvar"` | Psychonetrics single-stage meta-analytic GVAR with temporal and contemporaneous network layers. |
| Confirmatory cross-sectional data | `ConfirmatoryNet()` | `"confirmatory_ising"` | Psychonetrics confirmatory Ising model for binary variables. |
| Confirmatory cross-sectional data | `ConfirmatoryNet()` | `"confirmatory_cor"` | Psychonetrics confirmatory correlation model. |
| Confirmatory cross-sectional data | `ConfirmatoryNet()` | `"confirmatory_covariance"` | Psychonetrics confirmatory covariance model. |
| Confirmatory cross-sectional data | `ConfirmatoryNet()` | `"confirmatory_precision"` | Psychonetrics confirmatory precision-matrix model. |

Sample size planning uses a separate `quicknet_power` object returned by `NetworkPower()` or its alias `SampleSize()`. The default native netSimulator workflow compares recovery across conditions; powerly additionally searches for a sample-size recommendation and supports independent validation with `ValidateNetworkPower()`.

`EBICglassoNet()` is retained as a convenience wrapper for the cross-sectional `model = "EBICglasso"` workflow.

For academic use, cite the methods that match the models and analyses you report. The essential references are listed in [References](#references).

## Input Requirements

Each model has explicit input checks. Use `input_requirements()` to inspect expected input format, or `check_input()` to diagnose a dataset before fitting.

```r
library(quickNet)
set.seed(103)

binary_data <- as.data.frame(matrix(rbinom(240 * 3, 1, 0.4), 240, 3))
names(binary_data) <- paste0("x", 1:3)
panel_data <- data.frame(id = 1:80)
for (wave in 1:3) {
  for (node in 1:3) panel_data[[paste0("x", node, "_t", wave)]] <- rnorm(80)
}
esm_data <- data.frame(
  id = rep(1:8, each = 30), day = 1, beep = rep(1:30, times = 8),
  x1 = rnorm(240), x2 = rnorm(240), x3 = rnorm(240)
)
head(binary_data)
head(panel_data)
head(esm_data)

input_requirements("ising")
check_input(binary_data, model = "ising")
check_input(panel_data, model = "clpn", nodes = c("x1", "x2", "x3"), waves = 1:3)
check_input(esm_data, model = "graphicalVAR", vars = c("x1", "x2", "x3"),
            id = "id", day = "day", beep = "beep")
```

Model-fitting functions call the same validator internally. Clear format errors stop early; risk conditions such as very small samples or imbalanced binary variables are shown as warnings.

## Model parameters and source defaults

Pass parameters directly; no parameter object is required:

```r
library(quickNet)
set.seed(1)
mixed_data <- data.frame(
  c1 = rnorm(120),
  c2 = rnorm(120),
  d1 = sample(1:2, 120, replace = TRUE),
  d2 = sample(1:2, 120, replace = TRUE)
)

head(mixed_data)

continuous_data <- data.frame(
  x1 = mixed_data$c1, x2 = mixed_data$c2,
  x3 = 0.5 * mixed_data$c1 + rnorm(nrow(mixed_data)),
  x4 = 0.5 * mixed_data$c2 + rnorm(nrow(mixed_data))
)
head(continuous_data)

fit_mgm <- quickNet(
  mixed_data, model = "mgm", types = c("g", "g", "c", "c"),
  levels = c(1, 1, 2, 2), lambdaSel = "EBIC", ruleReg = "OR", gamma = 0.25,
  pie = FALSE
)
fit_ebic <- EBICglassoNet(continuous_data, nlambda = 50, missing = "pairwise")

summary(fit_mgm)
fit_mgm$meta$backend_settings
summary(fit_ebic)
fit_ebic$meta$backend_settings
```

Additional named estimation arguments flow through `...`; omitted controls
inherit the selected backend's defaults. In `quickNet()`, names shared by the
estimator and plotting (such as `threshold`) control estimation. Use
`plot(fit, threshold = ...)` for plot settings. Unsupported backend arguments
are rejected.

- EBICglasso inherits bootnet correlation and missing-data defaults. Explicit
  `cor_method` reaches the estimator. Correlation networks use Pearson by
  default; specify missing-data handling explicitly. Ordinal networks retain
  psych's smoothing and category-count guard.
- MGM requires `types` and `levels`. Mixed and time-varying VAR require `lags`;
  time-varying VAR also requires `estpoints` and `bandwidth`, which have no
  source defaults.
- mlVAR inherits its `default` estimator and effect structures. graphicalVAR
  estimates subject networks by default. `day` and `beep` are optional.
  Psychonetrics does not standardize by default; RI-CLPM uses covariance innovations.
- CLPN `standardize` controls glmnet's internal scaling; `standardize_data = FALSE`
  controls optional preprocessing by wave. Grouping CV folds by participant and
  pooling adjacent waves are explicit panel-method rules.
- Confirmatory and latent models inherit their backend estimator, missing-data
  and identification settings. `LatentNet(..., estimator = "MLR")` directly
  configures lavaan; its `std.lv` default is FALSE.
- `NetworkPower()` defaults to native `bootnet::netSimulator()` planning with
  an explicit `model_matrix`, candidate `sample_sizes` and `replications`.
  Set its estimator with `default`, its EBIC setting with `tuning`, and its
  measurement model with `dataGenerator`. Powerly defaults to sensitivity,
  30 sample-size points, 30 replications and 10000 bootstrap samples; provide
  `model_matrix` (or `nodes` and `density`) and `range_lower` / `range_upper`.
- `NetCompare()` defaults to 100 permutations with edge and centrality tests
  disabled. `Bridge()` defaults to no normalization; `netCor()` uses 999
  permutations without plotting.

Effective settings, backend versions and method presets are recorded under
`fit$meta$backend_settings`, `backend_version` and `method_presets`. Stability
and comparison retain original estimation settings. Observation-specific
weights or fold assignments that cannot be realigned automatically are rejected
before resampling. NIRA and SymPerturb keep their explicitly documented method
presets. See the [parameter audit](docs/backend-parameter-audit.md) for coverage
and sources.

## EBIC settings

`gamma = NULL` resolves the EBIC hyperparameter by model. Explicit numeric
values in [0,1], including zero (BIC), take precedence.

| Model / function | Effective default gamma |
|---|---:|
| `quickNet(model = "EBICglasso")`, `EBICglassoNet()` | 0.5 |
| `quickNet(model = "ising")`; MGM with `lambdaSel = "EBIC"` | 0.25 |
| `LongitudinalNet(model = "graphicalVAR")` | 0.5 |
| `MixedVARNet()` / `TimeVaryingNet()`, with `lambdaSel = "EBIC"` | 0.25 |
| `NetworkPower(method = "netSimulator", default = "EBICglasso")` | Use native `tuning = 0.5` |
| Correlation, partial, ordinal, mlVAR, or mixed VAR with `lambdaSel = "CV"` | Not applicable |

MGM and mixed VAR inherit CV selection from their source estimators; MGM uses
AND regularization. Time-varying VAR defaults to EBIC. For `lambdaSel = "EBIC"`,
the MGM family uses gamma = 0.25. With CV or without EBIC selection, gamma is
inactive and `fit$meta$gamma` is `NULL`; reports omit it. For native netSimulator,
configure EBIC through
`tuning` in `...`. Pass powerly settings directly, e.g.
`samples = 30, boots = 10000`. Powerly's internal GGM estimator uses gamma = 0.5,
recorded separately as `backend_gamma`; a non-NULL top-level `gamma` is rejected.
Powerly's public API also does not expose `levels`; use netSimulator's
`dataGenerator` when the measurement-generation settings need to vary.
The current ordinal interface estimates associations, without EBIC selection.
Confirmatory, latent and meta-analysis interfaces do not use this EBIC setting.

`Stability(raw_data, model = ...)` uses the same model defaults as `quickNet()`.
`Stability(fit)` preserves the fitted setting. Backend records can recover gamma
from older objects with missing metadata; if the fitted setting cannot be
established, refitting the original data is required before resampling.

`NetCompare(data1, data2, binary.data = TRUE)` defaults to 0.25; raw Gaussian
comparisons default to 0.5. `NetCompare(fit1, fit2)` accepts two exploratory
cross-sectional `quicknet_fit` objects and preserves their estimation settings,
which must match. A conflicting gamma override is rejected. Bootnet objects
retain their estimator arguments; for custom estimators configure
`estimatorArgs`. The effective gamma is available in `result$info$call$gamma`;
`NULL` denotes an inactive or unknown gamma for a custom estimator.

NIRA records the fitted Ising gamma separately from `moderation_lambda = 0.25`,
which is the EBIC `lambdaGam` used for moderation. SymPerturb's
`propagation_gamma = 0.45` controls propagation decay and is a different parameter.

## Minimal Examples

Each analysis code block is a complete, independent example: load quickNet, construct the input data, run the analysis, and inspect the results. With the required packages installed, copy any complete block into a clean R session; no earlier example or external dataset is needed. Sample-size planning starts by defining its data-generating design and then generates simulated data inside the planning function. Simulations use fixed seeds and explicit small demonstration budgets; choose suitable budgets for formal analyses. See the [independent-example execution record](docs/workflow-validation.md).

### 1. EBICglasso Cross-Sectional Network

```r
library(quickNet)
set.seed(101)

precision <- diag(6)
precision[cbind(1:5, 2:6)] <- -0.25
precision <- precision + t(precision) - diag(diag(precision))
continuous_data <- as.data.frame(
  matrix(rnorm(300 * 6), 300, 6) %*% chol(solve(precision))
)
names(continuous_data) <- paste0("x", 1:6)
head(continuous_data)

fit <- quickNet(continuous_data, model = "EBICglasso", pie = FALSE)

summary(fit)
fit$edges
plot(fit)
```

Legacy convenience interface:

```r
library(quickNet)
set.seed(101)

precision <- diag(6)
precision[cbind(1:5, 2:6)] <- -0.25
precision <- precision + t(precision) - diag(diag(precision))
continuous_data <- as.data.frame(
  matrix(rnorm(300 * 6), 300, 6) %*% chol(solve(precision))
)
names(continuous_data) <- paste0("x", 1:6)
head(continuous_data)

fit <- EBICglassoNet(continuous_data)

summary(fit)
fit$graph
plot(fit)
```

### 2. Correlation Network

```r
library(quickNet)
set.seed(102)

precision <- diag(6)
precision[cbind(1:5, 2:6)] <- -0.25
precision <- precision + t(precision) - diag(diag(precision))
continuous_data <- as.data.frame(
  matrix(rnorm(300 * 6), 300, 6) %*% chol(solve(precision))
)
names(continuous_data) <- paste0("x", 1:6)
head(continuous_data)

fit <- quickNet(
  continuous_data, model = "correlation", cor_method = "pearson", pie = FALSE
)

summary(fit)
fit$graph
fit$nodes
```

### 3. Partial Correlation Network

```r
library(quickNet)
set.seed(103)

precision <- diag(6)
precision[cbind(1:5, 2:6)] <- -0.25
precision <- precision + t(precision) - diag(diag(precision))
continuous_data <- as.data.frame(
  matrix(rnorm(300 * 6), 300, 6) %*% chol(solve(precision))
)
names(continuous_data) <- paste0("x", 1:6)
head(continuous_data)

fit <- quickNet(
  continuous_data, model = "partial", cor_method = "pearson", pie = FALSE
)

summary(fit)
fit$graph
```

### 4. Ising Network for Binary Data

```r
library(quickNet)
set.seed(1)
ising_graph <- matrix(0, 4, 4)
ising_graph[cbind(1:3, 2:4)] <- 0.6
ising_graph <- ising_graph + t(ising_graph)
binary_data <- as.data.frame(IsingSampler::IsingSampler(
  n = 300, graph = ising_graph, thresholds = c(-0.8, -0.4, -0.2, -0.6)
))
names(binary_data) <- paste0("x", 1:4)

head(binary_data)

fit <- quickNet(binary_data, model = "ising", gamma = 0.25, pie = FALSE)

summary(fit)
fit$edges
fit$nodes
```

#### Ising Models After Total-Score Screening

Use `min_sum` when the inclusion rule sets a known lower bound on the unweighted sum of the modeled 0/1 items. This example keeps records with at least one endorsed item and uses the same cutoff when estimating the Ising network.

```r
library(quickNet)
set.seed(4)
ising_graph <- matrix(0, 4, 4)
ising_graph[cbind(1:3, 2:4)] <- 0.6
ising_graph <- ising_graph + t(ising_graph)
binary_data <- as.data.frame(IsingSampler::IsingSampler(
  n = 500, graph = ising_graph, thresholds = c(-0.8, -0.4, -0.2, -0.6)
))
names(binary_data) <- paste0("x", 1:4)
screened_data <- binary_data[rowSums(binary_data) >= 1, ]
head(screened_data)

fit <- quickNet(screened_data, model = "ising", min_sum = 1, DoNotPlot = TRUE)

summary(fit)
quicknet_report(fit)$selection$information
```

`ConfirmatoryNet(model = "ising")` also accepts `min_sum`. To record the item names or target population, use `selection = list(min_sum = 1, items = names(screened_data), population = "Target population")`. `Stability()` and `NetCompare()` retain the cutoff from supported fits. With raw binary data in `NetCompare()`, set `binary.data = TRUE` and supply the known cutoff. The correction requires the original selection rule and enough response variation after screening. Omitting the cutoff or setting `min_sum = -Inf` fits the uncorrected model.

### 5. Ordinal Network

```r
library(quickNet)
set.seed(1)
ordinal_data <- data.frame(
  x1 = sample(1:5, 120, replace = TRUE),
  x2 = sample(1:5, 120, replace = TRUE),
  x3 = sample(1:5, 120, replace = TRUE),
  x4 = sample(1:5, 120, replace = TRUE)
)

head(ordinal_data)

fit <- quickNet(
  ordinal_data,
  model = "ordinal",
  ordinal_method = "polychoric",
  pie = FALSE
)

summary(fit)
fit$graph
```

### 6. Mixed Graphical Model

```r
library(quickNet)
set.seed(1)
mixed_data <- data.frame(
  c1 = rnorm(120),
  c2 = rnorm(120),
  d1 = sample(1:2, 120, replace = TRUE),
  d2 = sample(1:2, 120, replace = TRUE)
)

head(mixed_data)

fit <- quickNet(
  mixed_data, model = "mgm",
  types = c("g", "g", "c", "c"), levels = c(1, 1, 2, 2),
  lambdaSel = "EBIC", gamma = 0.25, pie = FALSE
)

summary(fit)
fit$nodes
fit$graph
```

## Longitudinal Network Examples

### 7. Cross-Lagged Panel Network

`PanelNet()` expects wide-format panel data. By default, column names should follow the pattern `node_twave`, for example `x1_t1` and `x1_t2`.

```r
library(quickNet)
set.seed(12)
n <- 300
panel_data <- data.frame(id = seq_len(n))
intercepts <- matrix(rnorm(n * 3, sd = 0.7), n, 3)
state <- matrix(rnorm(n * 3), n, 3)
for (wave in 1:3) {
  if (wave > 1) state <- cbind(0.3 * state[, 1],
    0.4 * state[, 1] + 0.2 * state[, 2], 0.3 * state[, 3]) + matrix(rnorm(n * 3), n, 3)
  for (node in 1:3) panel_data[[paste0("x", node, "_t", wave)]] <- intercepts[, node] + state[, node]
}

head(panel_data)

panel_fit <- PanelNet(
  panel_data, nodes = c("x1", "x2", "x3"), waves = 1:3,
  id = "id", nfolds = 5, seed = 12
)

summary(panel_fit)
panel_fit$networks$default       # Autoregressive and cross-lagged paths
panel_fit$networks$cross_lagged  # Cross-lagged paths only
panel_fit$edges
```

### 8. psychonetrics Panel Models

The same wide panel format can be used for random-intercept CLPM and panel GVAR models.

```r
library(quickNet)
set.seed(12)
n <- 300
panel_data <- data.frame(id = seq_len(n))
intercepts <- matrix(rnorm(n * 3, sd = 0.7), n, 3)
state <- matrix(rnorm(n * 3), n, 3)
for (wave in 1:3) {
  if (wave > 1) state <- cbind(0.3 * state[, 1],
    0.4 * state[, 1] + 0.2 * state[, 2], 0.3 * state[, 3]) + matrix(rnorm(n * 3), n, 3)
  for (node in 1:3) panel_data[[paste0("x", node, "_t", wave)]] <- intercepts[, node] + state[, node]
}

head(panel_data)

ri_fit <- PanelNet(
  panel_data,
  nodes = c("x1", "x2", "x3"),
  waves = 1:3,
  model = "ri_clpm"
)

panel_gvar <- PanelNet(
  panel_data,
  nodes = c("x1", "x2", "x3"),
  waves = 1:3,
  model = "panel_gvar"
)

summary(ri_fit)
summary(panel_gvar)
ri_fit$networks$temporal
ri_fit$networks$random_intercept
panel_gvar$networks$within
panel_gvar$networks$between
```

#### Panel Stationarity

`PanelStationarity()` assesses whether a random-intercept panel model can share parameters across at least three waves. Supply a wide or long panel, or a saved RI-CLPM fit. Use `model = "ri_clpn"` for the GGM parameterization.

```r
library(quickNet)
set.seed(130)
n <- 400
beta <- matrix(c(0.35, 0.30, -0.08, 0.28), 2)
innovation <- matrix(c(1, 0.38, 0.38, 1), 2)
stationary_cov <- matrix(solve(diag(4) - kronecker(beta, beta),
                               as.vector(innovation)), 2)
person_mean <- matrix(rnorm(2 * n), n) %*% chol(matrix(c(0.7, 0.15, 0.15, 0.7), 2))
state <- matrix(rnorm(2 * n), n) %*% chol(stationary_cov)
panel_data <- do.call(rbind, lapply(1:4, function(wave) {
  if (wave > 1) {
    state <<- state %*% t(beta) + matrix(rnorm(2 * n), n) %*% chol(innovation)
  }
  values <- state + person_mean
  data.frame(id = seq_len(n), wave = wave, x = values[, 1], y = values[, 2])
}))
head(panel_data)

stationarity <- PanelStationarity(
  panel_data, nodes = c("x", "y"), idvar = "id",
  timevar = "wave", design = "long"
)

summary(stationarity)
stationarity$status
```

The table records the decision at each step. Rejection of equality for the lagged effects ends the search. Later steps can release constraints as the search proceeds. Select the decision rule with `criterion = "Chisq"`, `"AIC"`, or `"BIC"`.

### 9. graphicalVAR Intensive Longitudinal Network

`LongitudinalNet()` expects long-format data with a subject ID. The `day` and `beep` variables are optional; when supplied, they define day boundaries and measurement order. See the [data and time validation record](docs/data-time-validation.md) for backend-specific handling.

```r
library(quickNet)
set.seed(13)
simulate_esm <- function(cross_lag = 0.4, autoregressive = 0.3) do.call(rbind, lapply(1:8, function(person) {
  person_mean <- rnorm(3, sd = 0.7)
  do.call(rbind, lapply(1:3, function(day) {
    state <- matrix(0, 70, 3)
    for (i in 2:70) state[i, ] <- c(autoregressive * state[i - 1, 1],
      cross_lag * state[i - 1, 1] + 0.2 * state[i - 1, 2],
      autoregressive * state[i - 1, 3]) + rnorm(3)
    values <- sweep(state[41:70, ], 2, person_mean, "+")
    data.frame(id = person, day = day, beep = 1:30,
      x1 = values[, 1], x2 = values[, 2], x3 = values[, 3])
  }))
}))
esm_data <- simulate_esm()

head(esm_data)

gvar_fit <- LongitudinalNet(
  esm_data,
  vars = c("x1", "x2", "x3"),
  id = "id",
  day = "day",
  beep = "beep",
  model = "graphicalVAR", nLambda = 5, subjectNetworks = FALSE
)

summary(gvar_fit)
gvar_fit$networks$temporal
gvar_fit$networks$contemporaneous
gvar_fit$networks$between
```

### 10. psychonetrics GVAR Intensive Longitudinal Network

```r
library(quickNet)
set.seed(13)
simulate_esm <- function(cross_lag = 0.4, autoregressive = 0.3) do.call(rbind, lapply(1:8, function(person) {
  person_mean <- rnorm(3, sd = 0.7)
  do.call(rbind, lapply(1:3, function(day) {
    state <- matrix(0, 70, 3)
    for (i in 2:70) state[i, ] <- c(autoregressive * state[i - 1, 1],
      cross_lag * state[i - 1, 1] + 0.2 * state[i - 1, 2],
      autoregressive * state[i - 1, 3]) + rnorm(3)
    values <- sweep(state[41:70, ], 2, person_mean, "+")
    data.frame(id = person, day = day, beep = 1:30,
      x1 = values[, 1], x2 = values[, 2], x3 = values[, 3])
  }))
}))
esm_data <- simulate_esm()

head(esm_data)

psy_gvar <- LongitudinalNet(
  esm_data,
  vars = c("x1", "x2", "x3"),
  id = "id",
  day = "day",
  beep = "beep",
  model = "psychonetrics_gvar"
)

summary(psy_gvar)
psy_gvar$networks$temporal
psy_gvar$networks$contemporaneous
```

### 11. mlVAR Intensive Longitudinal Network

```r
library(quickNet)
set.seed(13)
simulate_esm <- function(cross_lag = 0.4, autoregressive = 0.3) do.call(rbind, lapply(1:8, function(person) {
  person_mean <- rnorm(3, sd = 0.7)
  do.call(rbind, lapply(1:3, function(day) {
    state <- matrix(0, 70, 3)
    for (i in 2:70) state[i, ] <- c(autoregressive * state[i - 1, 1],
      cross_lag * state[i - 1, 1] + 0.2 * state[i - 1, 2],
      autoregressive * state[i - 1, 3]) + rnorm(3)
    values <- sweep(state[41:70, ], 2, person_mean, "+")
    data.frame(id = person, day = day, beep = 1:30,
      x1 = values[, 1], x2 = values[, 2], x3 = values[, 3])
  }))
}))
esm_data <- simulate_esm()

head(esm_data)

mlvar_fit <- LongitudinalNet(
  esm_data,
  vars = c("x1", "x2", "x3"),
  id = "id",
  day = "day",
  beep = "beep",
  model = "mlVAR",
  temporal = "fixed",
  contemporaneous = "fixed",
  nCores = 1
)

summary(mlvar_fit)
mlvar_fit$edges
mlvar_fit$nodes
```

#### Diagnostics for Fitted mlVAR Models

`LongitudinalCheck()` aligns observed, predicted, and residual series for selected participants in an mlVAR fit. Set `simulate = TRUE` to request new trajectories from the fitted model.

```r
library(quickNet)
set.seed(130)
n <- 24L
time <- 45L
person_mean <- matrix(rnorm(n * 2, sd = 0.65), n)
person_slopes <- matrix(rnorm(n * 4, sd = 0.09), 4)
beta <- matrix(c(0.35, 0.30, -0.08, 0.28), 2)
innovation <- matrix(c(1, 0.38, 0.38, 1), 2)
esm_data <- do.call(rbind, lapply(seq_len(n), function(person) {
  slopes <- beta + matrix(person_slopes[, person], 2)
  values <- matrix(rnorm(2 * (time + 50)), ncol = 2) %*% chol(innovation)
  for (i in 2:nrow(values)) {
    values[i, ] <- drop(slopes %*% values[i - 1, ]) + values[i, ]
  }
  values <- sweep(tail(values, time), 2, person_mean[person, ], "+")
  data.frame(id = person, day = 1L, beep = seq_len(time),
             group = if (person %% 2L == 1L) "A" else "B",
             x = values[, 1], y = values[, 2])
}))
head(esm_data)

mlvar_fit <- LongitudinalNet(
  esm_data, vars = c("x", "y"), id = "id", day = "day", beep = "beep",
  model = "mlVAR", temporal = "orthogonal", contemporaneous = "orthogonal"
)
diagnostics <- LongitudinalCheck(mlvar_fit, subjects = 1, simulate = TRUE)

summary(diagnostics)
diagnostics$dynamic_stability
plot(diagnostics)
```

The summary reports in-sample errors. Use `dynamic_stability` to inspect participant-level stability and `plot()` to view the trajectories and residuals with VARcheck. Day boundaries and missing occasions remain separate segments.

### 12. Network Power and Sample Size Planning

`NetworkPower()` (alias `SampleSize()`) defaults to `method = "netSimulator"`,
which calls `bootnet::netSimulator()` using an explicit assumed population
partial-correlation matrix. This follows the a priori workflow in
[Epskamp and Fried (2018), Section 7.1](https://arxiv.org/html/1607.01367v9#S7.SS1):
compare edge recovery and centrality recovery across candidate sample sizes and
estimation settings. The result retains the native simulator object in `$fit`;
`summary()` preserves its condition-wise summaries and `plot()` delegates to its
plot method. This branch does not automatically recommend a sample size.

```r
library(quickNet)
set.seed(14)

# Assumed population partial correlations: a five-node chain.
true_graph <- matrix(0, 5, 5, dimnames = list(paste0("x", 1:5), paste0("x", 1:5)))
true_graph[cbind(1:4, 2:5)] <- 0.30
true_graph <- true_graph + t(true_graph)

# Three replications demonstrate the API; they cannot support a research conclusion.
plan <- NetworkPower(
  method = "netSimulator", model_matrix = true_graph,
  sample_sizes = c(40, 80), replications = 3, seed = 14,
  default = "EBICglasso",
  dataGenerator = bootnet::ggmGenerator(ordinal = TRUE, nLevels = 5),
  corMethod = "cor_auto", tuning = 0.5, nCores = 1
)

plan$true_network
summary(plan)
plot(plan)
plot(plan, yvar = c("strength", "closeness", "betweenness"))
quicknet_report(plan)$text
```

`sample_sizes` and `replications` map to native `nCases` and `nReps`.
Other named arguments in `...` retain the simulator's meaning: for example,
`tuning = c(0.25, 0.5)` compares two EBIC settings rather than averaging them.
Configure the data generator to match the planned measurements; the example
uses five-level ordinal data. For continuous data, use
`bootnet::ggmGenerator(ordinal = FALSE)`. Increase repetitions for research and
inspect sensitivity, specificity, edge-weight correlation and the centrality
measures relevant to the study. These are recovery measures conditional on the
assumed network, not power for a null-hypothesis test.

An adjacency matrix from a published study or pilot fit is an assumption with
uncertainty. Epskamp and Fried discuss `refit = TRUE` when obtaining a baseline
from EBICglasso, because regularization shrinks edge weights. Compare plausible
alternative structures and strengths instead of treating an estimated matrix
as known truth. Their PTSD example does not establish a universal minimum N.

For an automated GGM sample-size search, use `method = "powerly"`:

```r
library(quickNet)
set.seed(88021)

# Explicit population assumption; this block needs no objects from other examples.
true_graph <- matrix(0, 5, 5, dimnames = list(paste0("x", 1:5), paste0("x", 1:5)))
true_graph[cbind(1:4, 2:5)] <- 0.30
true_graph <- true_graph + t(true_graph)

# Small demonstration budget, not a research-grade recommendation.
powerly_plan <- NetworkPower(
  method = "powerly", model_matrix = true_graph,
  range_lower = 50, range_upper = 500,
  samples = 8, replications = 20, boots = 80, iterations = 1, tolerance = 50,
  cores = 1, verbose = FALSE, seed = 88021,
  target_metric = "sensitivity", target_value = 0.60, target_probability = 0.80
)

summary(powerly_plan)
powerly_plan$true_network
powerly_plan$recommendation
plot(powerly_plan)
quicknet_report(powerly_plan)$text
```

Powerly searches for the sample size at which the target recovery measure is
reached with the requested probability, retaining its native fit and sample-size
uncertainty. Its recommendation follows the bootstrap-median curve. With
`model_matrix`, `nodes` and `density` are inferred; otherwise supply both to
specify a generated assumed network. Native GGM generation uses five ordinal
levels by default. Repetitions per sample size, sampled candidate sizes and
bootstrap draws are separate budgets (`replications`, `samples`, `boots`).
Its public API exposes neither GGM `gamma` nor generated ordinal `levels`; the
native defaults are gamma = 0.5 and five levels. Unsupported overrides are
rejected. Powerly retains its native rule that undefined recovery measures are
replaced with zero.

Inspect `powerly_plan$recommendation$algorithm_converged`,
`algorithm_iterations` and `recommendation_interval_width`. A target-attaining
curve and a converged search are different conditions: an estimate from a search
that stopped before convergence remains provisional. The one-iteration example
above illustrates this limitation and requires a larger research budget.

Validate the recommendation using new simulations, as in this independent
example. `ValidateNetworkPower()` delegates to `powerly::validate()` and keeps
the native validation object in `$fit`. An omitted `replications` inherits the
installed native default (3000 in powerly 1.10.0). `sample = NULL` validates the
recommended N when its median curve attained the target; otherwise supply an
explicit `sample` or extend the search. An explicit `sample` validates that chosen N.

```r
library(quickNet)
set.seed(88021)

true_graph <- matrix(0, 5, 5, dimnames = list(paste0("x", 1:5), paste0("x", 1:5)))
true_graph[cbind(1:4, 2:5)] <- 0.30
true_graph <- true_graph + t(true_graph)
powerly_plan <- NetworkPower(
  method = "powerly", model_matrix = true_graph,
  range_lower = 50, range_upper = 500,
  samples = 8, replications = 20, boots = 80, iterations = 1, tolerance = 50,
  cores = 1, verbose = FALSE, seed = 88021,
  target_metric = "sensitivity", target_value = 0.60, target_probability = 0.80
)

# A new random stream; 20 repetitions only demonstrate validation.
validation <- ValidateNetworkPower(
  powerly_plan, replications = 20, seed = 88022, cores = 1, verbose = FALSE
)
summary(validation$fit)
plot(validation$fit)
quicknet_report(validation)$text
```

The documented planning workflows concern cross-sectional GGM recovery. They
do not provide sample-size formulas for group differences, bridge centrality,
CLPN, SEM panel models or ESM time series. Those questions require a matching
simulation design. After collecting data, assess edge accuracy and case-dropping
centrality stability with `Stability()`; recovery correlations from planning are
not CS coefficients. The native workflows and independent validation are
documented in [native sample-size planning](docs/native-network-power.md).

Saved-fit and platform checks are documented in the
[legacy-object audit](docs/legacy-object-validation.md) and
[platform compatibility record](docs/platform-compatibility-validation.md).
Reports recover historical settings from saved backend evidence; refitting
requires enough evidence to preserve the original estimation method.

### 13. Confirmatory, Latent, and Dynamic Networks

```r
library(quickNet)
set.seed(16)
factors <- matrix(rnorm(800), 400, 2) %*% chol(matrix(c(1, 0.4, 0.4, 1), 2))
continuous_data <- as.data.frame(sapply(1:6, function(j)
  0.8 * factors[, if (j <= 3) 1 else 2] + rnorm(400, sd = 0.6)))
names(continuous_data) <- paste0("x", 1:6)

head(continuous_data)

omega <- matrix(1, 6, 6)
diag(omega) <- 0
colnames(omega) <- rownames(omega) <- paste0("x", 1:6)

confirmatory <- ConfirmatoryNet(continuous_data, vars = paste0("x", 1:6), omega = omega)

confirmatory_cor <- ConfirmatoryNet(continuous_data, vars = paste0("x", 1:6), model = "cor")
confirmatory_precision <- ConfirmatoryNet(continuous_data, vars = paste0("x", 1:6), model = "precision")

summary(confirmatory)
confirmatory$graph
summary(confirmatory_cor)
confirmatory_cor$graph
summary(confirmatory_precision)
confirmatory_precision$graph
```

```r
library(quickNet)
set.seed(1)
ising_graph <- matrix(0, 4, 4)
ising_graph[cbind(1:3, 2:4)] <- 0.6
ising_graph <- ising_graph + t(ising_graph)
binary_data <- as.data.frame(IsingSampler::IsingSampler(
  n = 300, graph = ising_graph, thresholds = c(-0.8, -0.4, -0.2, -0.6)
))
names(binary_data) <- paste0("x", 1:4)

head(binary_data)

confirmatory_ising <- ConfirmatoryNet(binary_data, model = "ising")

summary(confirmatory_ising)
confirmatory_ising$networks$default
```

```r
library(quickNet)
set.seed(16)
factors <- matrix(rnorm(800), 400, 2) %*% chol(matrix(c(1, 0.4, 0.4, 1), 2))
continuous_data <- as.data.frame(sapply(1:6, function(j)
  0.8 * factors[, if (j <= 3) 1 else 2] + rnorm(400, sd = 0.6)))
names(continuous_data) <- paste0("x", 1:6)

head(continuous_data)

cfa_model <- "
Depression =~ d1 + d2 + d3
Anxiety    =~ a1 + a2 + a3
"

latent_data <- setNames(continuous_data, c("d1", "d2", "d3", "a1", "a2", "a3"))
latent <- LatentNet(latent_data, model = cfa_model)
summary(latent)
latent$networks$latent
latent$networks$residual
```

```r
library(quickNet)
set.seed(16)
factors <- matrix(rnorm(800), 400, 2) %*% chol(matrix(c(1, 0.4, 0.4, 1), 2))
continuous_data <- as.data.frame(sapply(1:6, function(j)
  0.8 * factors[, if (j <= 3) 1 else 2] + rnorm(400, sd = 0.6)))
names(continuous_data) <- paste0("x", 1:6)

head(continuous_data)

lambda <- matrix(0, 6, 2, dimnames = list(paste0("x", 1:6), c("Depression", "Anxiety")))
lambda[1:3, "Depression"] <- 1
lambda[4:6, "Anxiety"] <- 1

lnm <- LatentNet(continuous_data, model = "lnm", vars = paste0("x", 1:6), lambda = lambda)
lrnm <- LatentNet(continuous_data, model = "lrnm", vars = paste0("x", 1:6), lambda = lambda)

summary(lnm)
summary(lrnm)
lnm$networks$latent
lrnm$networks$residual
```

```r
library(quickNet)
set.seed(12)
n <- 300
panel_data <- data.frame(id = seq_len(n))
intercepts <- matrix(rnorm(n * 3, sd = 0.7), n, 3)
state <- matrix(rnorm(n * 3), n, 3)
for (wave in 1:3) {
  if (wave > 1) state <- cbind(0.3 * state[, 1],
    0.4 * state[, 1] + 0.2 * state[, 2], 0.3 * state[, 3]) + matrix(rnorm(n * 3), n, 3)
  for (node in 1:3) panel_data[[paste0("x", node, "_t", wave)]] <- intercepts[, node] + state[, node]
}

head(panel_data)

panel_sem <- PanelSEMNet(panel_data, nodes = c("x1", "x2", "x3"), waves = 1:3)

summary(panel_sem)
panel_sem$graph

set.seed(17)
time_data <- data.frame(x1 = as.numeric(arima.sim(list(ar = 0.3), n = 250)),
  x2 = as.numeric(arima.sim(list(ar = -0.2), n = 250)),
  x3 = sample(1:2, 250, replace = TRUE))

head(time_data)

mixed_var <- MixedVARNet(
  time_data,
  types = c("g", "g", "c"),
  levels = c(1, 1, 2),
  lags = 1
)

tv_mvar <- TimeVaryingNet(
  time_data,
  types = c("g", "g", "c"),
  levels = c(1, 1, 2),
  lags = 1,
  estpoints = c(0.25, 0.50, 0.75),
  bandwidth = 0.20
)

summary(mixed_var)
mixed_var$networks$temporal
summary(tv_mvar)
names(tv_mvar$networks)
tv_mvar$edges
```

### 14. Meta-Analytic Networks

`MetaNet()` estimates psychonetrics meta-analytic network models from multiple study correlation/covariance matrices or multi-study raw data.

```r
library(quickNet)
set.seed(18)
nobs <- c(150, 180, 220, 160, 190, 210)
population_cor <- matrix(c(1, 0.3, 0.1, 0.3, 1, 0.2, 0.1, 0.2, 1), 3)
cors <- lapply(nobs, function(n) {
  values <- matrix(rnorm(n * 3), n, 3) %*% chol(population_cor)
  colnames(values) <- c("x1", "x2", "x3")
  cor(values)
})

head(cors[[1]])
nobs

meta_ggm <- MetaNet(
  cors = cors,
  nobs = nobs,
  vars = c("x1", "x2", "x3"),
  model = "meta_ggm"
)

summary(meta_ggm)
meta_ggm$networks$default
quicknet_report(meta_ggm)$sample
```

For multi-study intensive longitudinal data: This small example fixes off-diagonal random-effect Cholesky terms to zero using the native `lowertri_randomEffects = "diag"` control.

```r
library(quickNet)
set.seed(19)

simulate_esm <- function(cross_lag = 0.4, autoregressive = 0.3) do.call(rbind, lapply(1:8, function(person) {
  person_mean <- rnorm(3, sd = 0.7)
  do.call(rbind, lapply(1:3, function(day) {
    state <- matrix(0, 70, 3)
    for (i in 2:70) state[i, ] <- c(autoregressive * state[i - 1, 1],
      cross_lag * state[i - 1, 1] + 0.2 * state[i - 1, 2],
      autoregressive * state[i - 1, 3]) + rnorm(3)
    values <- sweep(state[41:70, ], 2, person_mean, "+")
    data.frame(id = person, day = day, beep = 1:30,
      x1 = values[, 1], x2 = values[, 2], x3 = values[, 3])
  }))
}))

multi_study_esm <- do.call(rbind, lapply(1:20, function(study) {
  values <- simulate_esm(cross_lag = runif(1, 0.15, 0.55),
                         autoregressive = runif(1, 0.15, 0.45))
  values$study <- study
  values
}))
head(multi_study_esm)

meta_gvar <- MetaNet(
  data = multi_study_esm,
  studyvar = "study",
  vars = c("x1", "x2"),
  id = "id",
  day = "day",
  beep = "beep",
  model = "meta_gvar", lowertri_randomEffects = "diag"
)

summary(meta_gvar)
meta_gvar$networks$temporal
meta_gvar$networks$contemporaneous
```

## Common Follow-Up Analyses

### Centrality and Bridge Centrality

```r
library(quickNet)
set.seed(20)
n <- 300
shared <- rnorm(n)
data <- as.data.frame(replicate(6, 2 + 0.6 * shared + rnorm(n)))
names(data) <- paste0("x", 1:6)

fit <- quickNet(data, model = "EBICglasso", pie = FALSE)
centrality <- Centrality(fit)
centrality$node_table
print(centrality$centralityPlot)

bridge <- Bridge(fit, communities = list(group1 = 1:3, group2 = 4:6))
bridge$bridge_data
print(bridge$bridgePlot)
```

### Stability Analysis

Cross-sectional network:

```r
library(quickNet)
set.seed(20)
n <- 300
shared <- rnorm(n)
data <- as.data.frame(replicate(6, 2 + 0.6 * shared + rnorm(n)))
names(data) <- paste0("x", 1:6)

fit <- quickNet(data, model = "correlation", pie = FALSE)
set.seed(20)
stability <- Stability(fit, nboot = 5)
stability$edge_bootstrap_stability
stability$case_drop_centrality_stability
```

Longitudinal network:

```r
library(quickNet)
set.seed(12)
n <- 300
panel_data <- data.frame(id = seq_len(n))
intercepts <- matrix(rnorm(n * 3, sd = 0.7), n, 3)
state <- matrix(rnorm(n * 3), n, 3)
for (wave in 1:3) {
  if (wave > 1) state <- cbind(0.3 * state[, 1],
    0.4 * state[, 1] + 0.2 * state[, 2], 0.3 * state[, 3]) + matrix(rnorm(n * 3), n, 3)
  for (node in 1:3) panel_data[[paste0("x", node, "_t", wave)]] <- intercepts[, node] + state[, node]
}

panel_fit <- PanelNet(panel_data, nodes = c("x1", "x2", "x3"),
                      waves = 1:3, id = "id", nfolds = 5, seed = 12)
longitudinal_stability <- LongitudinalStability(panel_fit, nboot = 5, seed = 20)
longitudinal_stability$default
attr(longitudinal_stability, "resampling")
```

### Academic Reporting Parameters

Use `quicknet_report()` to extract report-ready sample information, estimation settings, network summaries, edge summaries, node-level indices, and model-specific parameters from any `quicknet_fit` object.

```r
library(quickNet)
set.seed(20)
n <- 300
shared <- rnorm(n)
data <- as.data.frame(replicate(6, 2 + 0.6 * shared + rnorm(n)))
names(data) <- paste0("x", 1:6)

fit <- quickNet(data, model = "EBICglasso", pie = FALSE)
report <- quicknet_report(fit)

report$sample          # Sample size and node count
report$estimation      # Estimator and tuning parameters
report$networks        # Density and edge-weight summary by network layer
report$edges           # Positive/negative/nonzero edge counts
report$nodes           # Node-level centrality and predictability
report$model_specific  # Model-specific report fields
report$text            # Short plain-language summary
```

### Virtual Perturbation and Intervention Simulation

Use `Perturbation()` to screen candidate targets and generate hypotheses about a fitted network. The model, perturbation and outcome differ across workflows. Evidence about real-world treatment effects requires an intervention design.

| Input | Method | What to inspect |
| --- | --- | --- |
| EBICglasso, correlation, partial correlation, or ordinal fit with original complete numeric data | `dosage`, `knockout`, `knockdown`, `edge_block`, `node_block`, `combination`, `sequence`, `symperturb` | State changes, network communication, pair increments, sequences, or the complete SymPerturb priorities |
| EBICglasso fit with its fitted precision matrix | `ggmnira` | KL divergence and signed mean changes for nodes or constructs |
| Ising fit | `ising_threshold` | Simulated activation changes after a specified threshold shift |
| Ising fit and a meaningful symptom sum score | `nira`, or `NIRA()` | Projected total-score changes, target ranks and their stability |

#### Continuous state and network perturbations

```r
library(quickNet)
set.seed(20)
n <- 300
shared <- rnorm(n)
data <- as.data.frame(replicate(6, 2 + 0.6 * shared + rnorm(n)))
names(data) <- paste0("x", 1:6)

fit <- quickNet(data, model = "partial", pie = FALSE)
dosage <- Perturbation(
  fit,
  method = "dosage",
  targets = c("x1", "x2"),
  dose = c(0.25, 0.50, 1.00),
  config = list(bounds = NULL)
)

dosage$metrics
dosage$rankings
quicknet_report(dosage)$text
plot(dosage)
print(get_perturbation_plot(dosage, type = "rank"))
print(get_perturbation_plot(dosage, type = "dose_response"))
print(get_perturbation_plot(dosage, type = "node_change", perturbation_id = 1))
```

Continuous methods implement the revised SymPerturb 0.1.0 algorithms. They estimate Gaussian means, ridge-regularized covariance and the intervention topology from `fit$data`. The edge threshold applies only to topology. Default bounds are `[0,4]`. These examples use `bounds = NULL` for their simulated unbounded continuous outcomes.

The input must retain at least three participants and three finite numeric symptom columns. Both `symperturb` and `sequence` require a named `modules` mapping covering every symptom and containing at least two modules. Complete analysis and sequence optimization use the same scored candidate table. An existing character/factor `groups` vector in the fit can supply the module mapping.

```r
library(quickNet)
set.seed(20)
n <- 300
shared <- rnorm(n)
data <- as.data.frame(replicate(6, 2 + 0.6 * shared + rnorm(n)))
names(data) <- paste0("x", 1:6)

fit <- quickNet(data, model = "partial", pie = FALSE)
modules <- c(x1 = "group1", x2 = "group1", x3 = "group1",
             x4 = "group2", x5 = "group2", x6 = "group2")
cfg <- list(bounds = NULL)

knockout <- Perturbation(fit, "knockout", targets = "x1", config = cfg)
knockout$metrics
knockdown <- Perturbation(fit, "knockdown", targets = "x1", dose = 0.50, config = cfg)
knockdown$metrics
blocked <- Perturbation(fit, "edge_block", targets = "x1", config = cfg)
blocked$metrics
node_block <- Perturbation(fit, "node_block", targets = "x1", config = cfg)
node_block$metrics
combination <- Perturbation(fit, "combination", targets = c("x1", "x2", "x3"), config = cfg)
combination$pair_scores
sequence <- Perturbation(fit, "sequence", targets = c("x1", "x2", "x3"),
                         steps = 2, modules = modules, config = cfg)
sequence$sequence
print(get_perturbation_plot(blocked, "edge_block"))
print(get_perturbation_plot(sequence, "sequence"))

result <- Perturbation(fit, "symperturb", modules = modules, seed = 20,
  config = list(bounds = NULL, sequence_length = 2,
                bootstrap_replicates = 5, bootstrap_top_k = 2))
result$target_scores    # Seven raw utilities, normalized utilities, VPPS and rank
result$pair_scores     # Signed increment beyond the better single target
result$scenario_ranks  # 13 sensitivity scenarios; robustness stays outside VPPS
result$bootstrap       # Complete-pipeline intervals and top-k probabilities
result$sequence        # Final beam candidates and their objective values
quicknet_report(result)
```

State interventions update both means and covariances. `remaining_strength` specifies the retained target location/scale fraction for knockdown, and `knockout` applies unit-dose state intervention. State results are ranked by `system_benefit`, the weighted standardized improvement over non-target outcomes; `burden_reduction` describes total change on the observed scale.

Combinations use unit-dose `incremental_pair_value`: joint benefit minus the better single-target benefit on the same non-target set. Edge/node blocking reports relative finite-step propagation loss as `communication_block`. Sequences use beam search to optimize discounted marginal benefit minus cost. See `?Perturbation` for the complete configuration and return fields.

The complete workflow combines seven utilities in the virtual perturbation
priority score (VPPS). They cover efficacy, dose efficiency, breadth,
cross-module reach, communication block, combination value and responsiveness.
VPPS depends on the candidate set used to normalize the utilities.
Use the sensitivity scenarios and participant bootstrap to assess the
robustness of the ranking.

The R implementation uses no Python runtime. Numerical regression fixtures are generated with the local Python reference. Bootstrap uses R's RNG; to compare exact bootstrap numbers across languages, supply identical one-based `bootstrap_indices`, rather than assuming equal integer seeds generate equal samples.

Validation: seven reference configurations and the supplied 12-node Python example agree within numerical tolerance. The example's seven result tables have a maximum absolute difference of `6.7e-13`, including 25 shared bootstrap resamples. At the earlier SymPerturb audit revision, the full package suite passed 1,552 assertions and `R CMD check --no-manual` reported no errors, warnings, or notes. Those counts describe that historical audit, rather than the current package-test total. See the [algorithm, interface, and validation record](docs/symperturb-validation.md) for scope and reproduction commands.

Reference: Zhu, Z., Yu, J., Hu, T., Yang, Z., & Wang, J. (2026). *SymPerturb converts symptom-network structure into testable intervention priorities*. arXiv:2607.28673v1; revised method specification and SymPerturb 0.1.0.

#### Ising threshold perturbations and NIRA

For Ising models, `ising_threshold` provides a lightweight single-chain
threshold sensitivity analysis:

```r
library(quickNet)
set.seed(1)
ising_graph <- matrix(0, 4, 4)
ising_graph[cbind(1:3, 2:4)] <- 0.6
ising_graph <- ising_graph + t(ising_graph)
binary_data <- as.data.frame(IsingSampler::IsingSampler(
  n = 300, graph = ising_graph, thresholds = c(-0.8, -0.4, -0.2, -0.6)
))
names(binary_data) <- paste0("x", 1:4)
ising_fit <- quickNet(binary_data, model = "ising", gamma = 0.25, pie = FALSE)

ising_result <- Perturbation(
  ising_fit,
  method = "ising_threshold",
  targets = c("x1", "x2"),
  threshold_shift = -0.5
)

ising_result$metrics
ising_result$rankings
print(get_perturbation_plot(ising_result, type = "rank"))
print(get_perturbation_plot(ising_result, type = "node_change", target = "x1"))
```

Use `NIRA()` or `Perturbation(method = "nira")` to evaluate one threshold
intervention per node. The default `engine = "auto"` uses Cui's exact
enumeration up to `exact_max_nodes = 20` and Wang's Monte Carlo workflow above
that limit. The example requests participant bootstrap to assess how refitting
the network affects target rankings. [Cui (2026)](https://doi.org/10.1177/25152459261495514)

```r
library(quickNet)
set.seed(1)
ising_graph <- matrix(0, 4, 4)
ising_graph[cbind(1:3, 2:4)] <- 0.6
ising_graph <- ising_graph + t(ising_graph)
binary_data <- as.data.frame(IsingSampler::IsingSampler(
  n = 300, graph = ising_graph, thresholds = c(-0.8, -0.4, -0.2, -0.6)
))
names(binary_data) <- paste0("x", 1:4)
ising_fit <- quickNet(binary_data, model = "ising", gamma = 0.25, pie = FALSE)

nira_result <- NIRA(
  ising_fit,
  perturbation_type = "alleviating",
  amount_of_SDs_perturbation = 2,
  moderation_nboot = 5,
  bootstrap_reps = 20,
  top_n = 2,
  seed = 2025
)

summary(nira_result)
nira_result$rankings
nira_result$stability$effect_summary
nira_result$references
quicknet_report(nira_result)
plot(nira_result, type = "effect")
plot(nira_result, type = "stability")

# Monte Carlo workflow with small demonstration budgets.
nira_mc <- Perturbation(
  ising_fit, method = "nira", engine = "literature",
  n_samples = 100, n_permutations = 99, stability_reps = 5,
  run_moderation = FALSE, top_n = 2, seed = 2025
)
nira_mc$permutation
nira_mc$stability
```

Printed results explain the actual Ising EBIC `gamma`, the quickNet Ising default
(0.25), and the example in Wang et al. (2026) (0.25) in ordinary sentences.
NIRA results and `quicknet_report(nira_result)` also explain moderation
statistics and the Cohen's d sign convention within the result text, followed
by the full reference. The explanation and reference are also available in
`summary(nira_result)$text` and `$references`. To match Table 4 of
Wang et al. (2026), use `-nira_result$interventions$raw_cohen_d`.

These examples use small resampling budgets for demonstration. The Monte Carlo
example skips the moderation screen for speed. Exact mode
reports equilibrium means and ranks. For exploratory Ising fits,
`bootstrap_reps` resamples participants and re-estimates the network on each
draw. Its percentile intervals apply to the projected directional effects.
Inspect `stability$valid_reps` and `stability$failure_records` along with the
rank frequencies. Set `engine = "literature"` for the IsingSampler workflow
with simulated-sample permutation tests and fixed-network rank stability.
`engine = "native"` selects the Gibbs sampler.

Stable moderation blocks NIRA by default because changing a threshold while
holding every edge fixed is then unsupported. Set
`proceed_on_moderation = TRUE` to continue with an explicit warning.

NIRA expects complete cross-sectional 0/1 data and a meaningful total score.
Point estimates describe projections conditional on the fitted network.
The audit documents the GAD-7 numerical comparison and participant bootstrap.
[Intervention audit](docs/intervention-reliability-validation.md)

#### GGMNIRA for EBICglasso networks

`Perturbation(method = "ggmnira")` uses the fitted EBICglasso precision matrix
to propagate an intercept shift through the Gaussian model at fixed
covariance. Use a single signed `dose` on the fitted model scale.
KL measures the magnitude of the distributional shift. Reversing the dose
reverses the signed node changes while leaving KL unchanged.

| `config$result_type` | Perturbation and outcome |
| --- | --- |
| `node_joint` | Shift one node and measure KL in the full network. |
| `cross_marginal` | Shift one source node and measure marginal KL in another construct. Ranks are calculated within each ordered source–destination pair. |
| `construct_joint` | Shift all nodes in one construct in a unit-norm direction and measure KL in the full network. A construct with `k` nodes receives an intercept shift of `dose / sqrt(k)` per node. |

Supply a named `modules` mapping covering every fitted node for construct
analyses. Select an ordered pair with `config$source_construct` and
`config$target_construct`. Use the KL tables within their own comparison
sets, especially when target constructs differ in dimension.

```r
library(quickNet)
data <- mtcars[, c("mpg", "disp", "hp", "wt", "qsec", "drat")]
fit <- quickNet(data, model = "EBICglasso", gamma = 0.5, pie = FALSE, DoNotPlot = TRUE)
modules <- c(mpg = "road", disp = "engine", hp = "engine",
             wt = "road", qsec = "road", drat = "engine")
check_input(model = "perturbation", fit = fit, method = "ggmnira")

node <- Perturbation(fit, method = "ggmnira", dose = -1)
cross <- Perturbation(
  fit, method = "ggmnira", dose = -1, modules = modules,
  config = list(result_type = "cross_marginal",
                source_construct = "engine", target_construct = "road"),
  bootstrap_reps = 5, top_n = 2, seed = 2026
)
construct <- Perturbation(
  fit, method = "ggmnira", dose = -1, modules = modules,
  config = list(result_type = "construct_joint")
)

summary(node)
summary(cross)
summary(construct)
cross$node_changes
cross$rank_gaps
cross$bootstrap$summary
cross$bootstrap$rank_gaps
cross$bootstrap$failures
quicknet_report(cross)
print(plot(cross, type = "rank"))
print(get_perturbation_plot(
  cross, type = "node_change", perturbation_id = cross$rankings$perturbation_id[1]
))
```

Bootstrap resamples participant rows and refits with the original EBICglasso
and correlation settings. Inspect the number of successful refits and failure
records together with top-rank and top-`n` frequencies. Five refits illustrate
the output fields. EBICglasso may warn that a dense network was selected in
the small `mtcars` example. For figures and tables, use `ggplot2::ggsave()` with the
returned plot, or `utils::write.csv()` with an individual report table.
The model and validation script follow the Gaussian NIRA preprint and its
reference implementation. [Wu et al. (2026)](https://arxiv.org/abs/2607.00915v2) ·
[Validation script](tools/validate-ggmnira.R)

### Network Comparison

#### Cross-Sectional Network Comparison

```r
library(quickNet)
set.seed(21)
n <- 300
shared1 <- rnorm(n)
shared2 <- rnorm(n)
group1 <- as.data.frame(replicate(6, 0.4 * shared1 + rnorm(n)))
group2 <- as.data.frame(replicate(6, 0.7 * shared2 + rnorm(n)))
names(group1) <- names(group2) <- paste0("x", 1:6)
net1 <- quickNet(group1, model = "EBICglasso", pie = FALSE)
net2 <- quickNet(group2, model = "EBICglasso", pie = FALSE)

comparison <- NetCompare(net1, net2, paired = FALSE, it = 9, test.edges = TRUE)
data.frame(
  statistic = c("Network structure", "Global strength"),
  observed = c(comparison$nwinv.real, comparison$glstrinv.real),
  p_value = c(comparison$nwinv.pval, comparison$glstrinv.pval)
)
comparison$einv.pvals
plots <- get_compare_plot(comparison, net1, output = FALSE)
plot(plots$diff_plot)
```

`paired = TRUE` follows `NetworkComparisonTest::NCT`; row i must identify the
same participant in both inputs. Method assumptions and permutation provenance
are recorded in `comparison$info$permutation`; see [source and validation](docs/paired-nct-validation.md).

#### Longitudinal Network Comparison With IVPP

`LongitudinalCompare(method = "ivpp")` compares temporal and contemporaneous parameters across panel groups or across individual time series. The example simulates two panel groups with different cross-lagged effects and follows the comparison with partial pruning.

```r
library(quickNet)
set.seed(42)
beta <- matrix(c(0.35, 0.30, -0.08, 0.28), 2)
innovation <- matrix(c(1, 0.38, 0.38, 1), 2)
simulate_panel <- function(n, beta, group, start_id = 0) {
  stationary_cov <- matrix(solve(diag(4) - kronecker(beta, beta),
                                 as.vector(innovation)), 2)
  person_mean <- matrix(rnorm(2 * n, sd = 0.65), n)
  state <- matrix(rnorm(2 * n), n) %*% chol(stationary_cov)
  do.call(rbind, lapply(1:4, function(wave) {
    if (wave > 1) {
      state <<- state %*% t(beta) + matrix(rnorm(2 * n), n) %*% chol(innovation)
    }
    values <- state + person_mean
    data.frame(id = start_id + seq_len(n), wave = wave, group = group,
               x = values[, 1], y = values[, 2])
  }))
}
group_a <- simulate_panel(180, beta, "A")
beta[2, 1] <- -0.35
panel_data <- rbind(group_a, simulate_panel(180, beta, "B", start_id = 180))
head(panel_data)

ivpp <- LongitudinalCompare(
  panel_data, vars = c("x", "y"), idvar = "id", timevar = "wave", groups = "group",
  design = "panel", method = "ivpp",
  control = list(target = "temporal", other_layer = "equal", partial_prune = TRUE)
)

summary(ivpp)
ivpp$primary
ivpp$status
```

The table identifies the constrained and unconstrained model for each comparison. For personal time series, use `design = "time_series"` and identify each series through `idvar`. Equality constraints use the raw lag coefficients in `beta`. PDC values use a different scale. Interpret locally released parameters as exploratory findings.

#### Individual Network Invariance With INIT

`LongitudinalCompare(method = "init")` compares models that share parameters across separate personal time series. Assign each series its own identifier and keep its measurement indices.

```r
library(quickNet)
set.seed(41)
simulate_series <- function(id, lagged_effect) {
  beta <- matrix(c(0.35, lagged_effect, 0, 0.28), 2)
  values <- matrix(rnorm(700), ncol = 2)
  for (i in 2:nrow(values)) {
    values[i, ] <- drop(beta %*% values[i - 1, ]) + values[i, ]
  }
  values <- tail(values, 300)
  data.frame(id = id, time = seq_len(nrow(values)), x = values[, 1], y = values[, 2])
}
series_data <- rbind(simulate_series(1, 0.3), simulate_series(2, -0.35))
head(series_data)

init <- LongitudinalCompare(
  series_data, vars = c("x", "y"), idvar = "id", timevar = "time",
  design = "time_series", method = "init"
)

summary(init)
init$primary
```

The saturated comparison defaults to AIC. With `control = list(structure = "pruned")`, the default is BIC on the shared edge support. For a single-layer comparison, set `control$target` to `"temporal"` or `"contemporaneous"`.

#### Fixed Effects in Two Intensive Longitudinal Groups

The experimental `LongitudinalCompare(method = "mnet")` workflow compares fixed lag-1 and contemporaneous coefficients in two known groups. For independent groups, permutation reassigns whole participants. With `control = list(paired = TRUE)`, it exchanges conditions within each participant.

```r
library(quickNet)
set.seed(130)
n <- 24L
time <- 45L
person_mean <- matrix(rnorm(n * 2, sd = 0.65), n)
person_slopes <- matrix(rnorm(n * 4, sd = 0.09), 4)
beta <- matrix(c(0.35, 0.30, -0.08, 0.28), 2)
innovation <- matrix(c(1, 0.38, 0.38, 1), 2)
esm_data <- do.call(rbind, lapply(seq_len(n), function(person) {
  slopes <- beta + matrix(person_slopes[, person], 2)
  values <- matrix(rnorm(2 * (time + 50)), ncol = 2) %*% chol(innovation)
  for (i in 2:nrow(values)) {
    values[i, ] <- drop(slopes %*% values[i - 1, ]) + values[i, ]
  }
  values <- sweep(tail(values, time), 2, person_mean[person, ], "+")
  data.frame(id = person, day = 1L, beep = seq_len(time),
             group = if (person %% 2L == 1L) "A" else "B",
             x = values[, 1], y = values[, 2])
}))
head(esm_data)

mnet_comparison <- LongitudinalCompare(
  esm_data, vars = c("x", "y"), idvar = "id", dayvar = "day", beepvar = "beep",
  groups = "group", design = "intensive", method = "mnet",
  control = list(permutations = 2, seed = 32)
)

summary(mnet_comparison)
mnet_comparison$status
```

The two permutations illustrate the interface. The table retains the backend's `p_native` and the Monte Carlo `p_mc`. A corrected p-value requires a valid statistic for every draw. Check `status` and the number of successful permutations before interpreting the differences.

### Relative Temperature in Binary Networks

`TemperatureNet()` estimates relative Ising temperature in two independent groups with identical binary coding. It fixes the reference group's inverse temperature to 1 and uses at least one shared nonzero parameter to identify the scale.

```r
library(quickNet)
set.seed(130)
states <- as.matrix(expand.grid(a = 0:1, b = 0:1, c = 0:1, d = 0:1))
ising_graph <- matrix(c(0, .72, 0, .4, .72, 0, -.5, 0,
                        0, -.5, 0, .7, .4, 0, .7, 0), 4)
thresholds <- c(-0.4, 0.3, -0.25, 0.1)
simulate_group <- function(beta, group) {
  log_weight <- beta * (drop(states %*% thresholds) +
    rowSums((states %*% ising_graph) * states) / 2)
  selected <- sample.int(nrow(states), 1200, replace = TRUE,
                         prob = exp(log_weight - max(log_weight)))
  data.frame(states[selected, ], group = group)
}
binary_data <- rbind(simulate_group(1, "A"), simulate_group(1.55, "B"))
head(binary_data)

temperature <- TemperatureNet(
  binary_data, vars = c("a", "b", "c", "d"), groups = "group", reference = "A"
)

summary(temperature)
temperature$comparisons
```

The summary reports inverse temperature `beta` and temperature `1 / beta`. The default dense model shares edges and leaves thresholds free across groups. Sparse and partially pruned estimates are experimental, and their output leaves post-selection p-values and intervals unavailable.

### Fit-Index Calibration for Gaussian Networks

`NetworkFitCalibration()` calibrates CFI, TLI, RMSEA, and SRMR under a continuous Gaussian network and a specified sample size. Each cutoff is assessed in separate simulation draws. Supply omitted edges to examine how often the index detects that type of misspecification.

```r
library(quickNet)
network <- matrix(c(0, 0.25, 0, 0.25, 0, 0.2, 0, 0.2, 0), 3)
dimnames(network) <- list(c("a", "b", "c"), c("a", "b", "c"))

calibration <- NetworkFitCalibration(
  network = network, n = 120, nsim = 10, seed = 24,
  misspecification = data.frame(from = "a", to = "c", weight = 0.25),
  control = list(design_source = "prespecified")
)

summary(calibration)
table(calibration$draws$scenario, calibration$draws$fit_success)
```

This small run illustrates the workflow. The cutoff, achieved specificity, and sensitivity depend on the specified network, sample size, and misspecification scenario. Use `draws` to inspect fitted replicates and failures.

### Stationary Score Distributions

`NetworkLandscape()` summarizes a model-implied score distribution. Small Ising networks use exact enumeration. Stable Gaussian VAR(1) models use the analytic within-person stationary distribution.

```r
library(quickNet)
ising_landscape <- NetworkLandscape(list(
  omega = matrix(0, 2, 2), tau = c(0, 0), beta = 1
), split = 1)
ising_landscape$table
plot(ising_landscape)

var_landscape <- NetworkLandscape(list(
  B = matrix(c(0.35, 0.30, -0.08, 0.28), 2),
  Sigma = matrix(c(1, 0.38, 0.38, 1), 2), nu = c(0.15, -0.20)
))
summary(var_landscape)
quicknet_report(var_landscape)
```

The Ising example has two independent Bernoulli(0.5) nodes, so the probabilities for totals 0, 1, and 2 are 0.25, 0.50, and 0.25. `split` defines score regions. For the Gaussian example, `nu` supplies the intercept and the function derives the stationary mean.

See the [methods and validation notes](docs/methods-integration.md) for study designs, comparison details, and reproducible checks.

### Export Plots and Tables

```r
library(quickNet)
set.seed(20)
n <- 300
shared <- rnorm(n)
data <- as.data.frame(replicate(6, 2 + 0.6 * shared + rnorm(n)))
names(data) <- paste0("x", 1:6)

fit <- quickNet(data, model = "EBICglasso", pie = FALSE)
export_dir <- tempfile("quicknet-example-")
dir.create(export_dir)
get_network_plot(fit, path = export_dir, prefix = "example")
utils::write.csv(get_edges_df(fit), file.path(export_dir, "edges.csv"), row.names = FALSE)
writeLines(quicknet_report(fit)$text, file.path(export_dir, "report.txt"))

globalCoeff(fit)
list.files(export_dir, full.names = TRUE)
head(utils::read.csv(file.path(export_dir, "edges.csv")))
cat(readLines(file.path(export_dir, "report.txt")), sep = "\n")
```

## References

If you use `quickNet` in academic work, cite the package and the method references relevant to the models or helper functions used:

- Cross-sectional psychological network estimation and visualization: Epskamp, S., Cramer, A. O. J., Waldorp, L. J., Schmittmann, V. D., & Borsboom, D. (2012). `qgraph`: Network visualizations of relationships in psychometric data. *Journal of Statistical Software, 48*(4), 1-18. https://doi.org/10.18637/jss.v048.i04
- Network estimation, accuracy, and stability: Epskamp, S., Borsboom, D., & Fried, E. I. (2018). Estimating psychological networks and their accuracy: A tutorial paper. *Behavior Research Methods, 50*, 195-212. https://doi.org/10.3758/s13428-017-0862-1
- EBIC model selection for Gaussian graphical models: Foygel, R., & Drton, M. (2010). Extended Bayesian information criteria for Gaussian graphical models. *Advances in Neural Information Processing Systems, 23*. https://proceedings.neurips.cc/paper/2010/hash/072b030ba126b2f4b2374f342be9ed44-Abstract.html
- Regularized generalized linear models used by panel-network backends: Friedman, J., Hastie, T., & Tibshirani, R. (2010). Regularization paths for generalized linear models via coordinate descent. *Journal of Statistical Software, 33*(1), 1-22. https://doi.org/10.18637/jss.v033.i01
- Binary Ising networks: van Borkulo, C. D., Borsboom, D., Epskamp, S., Blanken, T. F., Boschloo, L., Schoevers, R. A., & Waldorp, L. J. (2014). A new method for constructing networks from binary data. *Scientific Reports, 4*, 5918. https://doi.org/10.1038/srep05918
- Mixed Graphical Models: Haslbeck, J. M. B., & Waldorp, L. J. (2020). `mgm`: Estimating time-varying mixed graphical models in high-dimensional data. *Journal of Statistical Software, 93*(8), 1-46. https://doi.org/10.18637/jss.v093.i08
- Cross-sectional and time-series Gaussian graphical models, including graphicalVAR-style models: Epskamp, S., Waldorp, L. J., Mõttus, R., & Borsboom, D. (2018). The Gaussian graphical model in cross-sectional and time-series data. *Multivariate Behavioral Research, 53*(4), 453-480. https://doi.org/10.1080/00273171.2018.1454823
- Longitudinal psychopathology networks and vector autoregression: Bringmann, L. F., Vissers, N., Wichers, M., Geschwind, N., Kuppens, P., Peeters, F., Borsboom, D., & Tuerlinckx, F. (2013). A network approach to psychopathology: New insights into clinical longitudinal data. *PLOS ONE, 8*(4), e60188. https://doi.org/10.1371/journal.pone.0060188
- A priori simulation and regularized partial-correlation networks: Epskamp, S., & Fried, E. I. (2018). A tutorial on regularized partial correlation networks. *Psychological Methods, 23*(4), 617-634. [https://doi.org/10.1037/met0000167](https://doi.org/10.1037/met0000167)
- Automated network sample size planning: Constantin, M. A., Schuurman, N. K., & Vermunt, J. K. (2026; first published online in 2023). A general Monte Carlo method for sample size analysis in the context of network models. *Psychological Methods, 31*(3), 385-405. [https://doi.org/10.1037/met0000555](https://doi.org/10.1037/met0000555)
- Generalized network psychometrics and confirmatory network models: Epskamp, S., Rhemtulla, M., & Borsboom, D. (2017). Generalized network psychometrics: Combining network and latent variable models. *Psychometrika, 82*, 904-927. https://doi.org/10.1007/s11336-017-9557-x
- Random-intercept cross-lagged panel models: Hamaker, E. L., Kuiper, R. M., & Grasman, R. P. P. P. (2015). A critique of the cross-lagged panel model. *Psychological Methods, 20*(1), 102-116. https://doi.org/10.1037/a0038889
- Meta-analytic structural equation modeling: Jak, S., & Cheung, M. W.-L. (2020). Meta-analytic structural equation modeling with moderating effects on SEM parameters. *Psychological Methods, 25*(4), 430-455. https://doi.org/10.1037/met0000245
- SEM/CFA backend: Rosseel, Y. (2012). `lavaan`: An R package for structural equation modeling. *Journal of Statistical Software, 48*(2), 1-36. https://doi.org/10.18637/jss.v048.i02
- Predictability in network models: Haslbeck, J. M. B., & Waldorp, L. J. (2018). How well do network models predict observations? On the importance of predictability in network models. *Behavior Research Methods, 50*, 853-861. https://doi.org/10.3758/s13428-017-0910-x
- Bridge centrality: Jones, P. J., Ma, R., & McNally, R. J. (2021). Bridge centrality: A network approach to understanding comorbidity. *Multivariate Behavioral Research, 56*(2), 353-367. https://doi.org/10.1080/00273171.2019.1614898
- Network comparison testing: van Borkulo, C. D., van Bork, R., Boschloo, L., Kossakowski, J. J., Tio, P., Schoevers, R. A., Borsboom, D., & Waldorp, L. J. (2023). Comparing network structures on three aspects: A permutation test. *Psychological Methods, 28*(6), 1273-1285. https://doi.org/10.1037/met0000476
- Network Intervention Analysis: Blanken, T. F., van der Zweerde, T., van Straten, A., van Someren, E. J. W., Borsboom, D., & Lancee, J. (2019). Introducing Network Intervention Analysis to investigate sequential, symptom-specific treatment effects: A demonstration in co-occurring insomnia and depression. *Psychotherapy and Psychosomatics, 88*(1), 52-54. https://doi.org/10.1159/000495045
- Simulation-based intervention target evaluation: Lunansky, G., Naberman, J., van Borkulo, C. D., Chen, C., Wang, L., & Borsboom, D. (2022). Intervening on psychopathology networks: Evaluating intervention targets through simulations. *Methods, 204*, 29-37. https://doi.org/10.1016/j.ymeth.2021.11.006
- Single-network NIRA workflow, moderation prerequisite, permutation testing, and simulation stability: Wang, F., Wu, Y., Wu, Y., & Zhu, T. (2026). Simulation intervention for cross-sectional network models: Based on the R packages NodeIdentifyR and NIRApost. *Advances in Methods and Practices in Psychological Science*. https://doi.org/10.1177/25152459261452944
- Gaussian NIRA: Wu, Y., Wang, F., & Liu, H. (2026). GGMNIRA as a Gaussian Graphical Model Extension of the NodeIdentifyR Algorithm for Projected Node Importance. arXiv:2607.00915v2. https://arxiv.org/abs/2607.00915v2
- Literature-compatible Ising simulation engine: Epskamp, S. (2026). *IsingSampler: Sampling Methods and Distribution Functions for the Ising Model* (R package version 0.5.0). https://doi.org/10.32614/CRAN.package.IsingSampler
- Interpreting centrality cautiously: Bringmann, L. F., Elmer, T., Epskamp, S., Krause, R. W., Schoch, D., Wichers, M., Wigman, J. T. W., & Snippe, E. (2019). What do centrality measures measure in psychological networks? *Journal of Abnormal Psychology, 128*(8), 892-903. https://doi.org/10.1037/abn0000446

- Random-intercept panel stationarity. Epskamp, S., Park, H., Du, X., Majeed, N. M., & Isvoranu, A.-M. (2026). From RI-CLPM to panelGVAR: Evaluating stationarity in network modeling of panel data. *PsyArXiv preprint*. [DOI](https://doi.org/10.31234/osf.io/f4ypz_v1)
- Longitudinal VAR diagnostics. Haslbeck, J. M. B., Jongerling, J., Siepe, B. S., Epskamp, S., & Waldorp, L. J. (2026). Model checking for vector autoregressive models. *PsyArXiv preprint*. [DOI](https://doi.org/10.31234/osf.io/k6uz4_v3)
- Ising selection after total-score screening. Boot, J., de Ron, J., Haslbeck, J., & Epskamp, S. (2025). Correcting for selection bias after conditioning on a sum score in the Ising model. *Behavior Research Methods, 57*(12), 341. [DOI](https://doi.org/10.3758/s13428-025-02820-1)
- Panel and time-series network comparison with IVPP. Du, X., Urnes Johnson, S., & Epskamp, S. (2026). The invariance partial pruning approach to the network comparison in time-series and panel data. *Psychological Methods, 31*(4), 749–767. [DOI](https://doi.org/10.1037/met0000824)
- Individual Network Invariance Test. Hoekstra, R. H. A., Epskamp, S., Nierenberg, A. A., Borsboom, D., & McNally, R. J. (2026). Testing similarity in longitudinal networks: The Individual Network Invariance Test. *Psychological Methods, 31*(5), 844–870. [DOI](https://doi.org/10.1037/met0000638)
- Multilevel VAR group comparison. Haslbeck, J. M. B., Epskamp, S., & Waldorp, L. J. (2025). Testing for group differences in multilevel vector autoregressive models. *Behavior Research Methods, 57*(3), 100. [DOI](https://doi.org/10.3758/s13428-024-02541-x)
- Relative Ising temperature. Kong, Y., & Epskamp, S. (2026). Estimating network temperature through multi-group Ising modeling. *PsyArXiv preprint*. [DOI](https://doi.org/10.31234/osf.io/deu2p_v1)
- Simulation-based GGM fit cutoffs. Du, X., & Epskamp, S. (2026). Dynamical fit index cutoffs for Gaussian graphical models. *PsyArXiv preprint*. [DOI](https://doi.org/10.31234/osf.io/5wj2y_v2)
- Stationary landscapes for idiographic network models. Hoekstra, R. H. A., de Ron, J., Epskamp, S., Robinaugh, D. J., & Borsboom, D. (2026). Mapping the dynamics of idiographic network models to the network theory of psychopathology. *Behavior Research Methods, 58*(5), 130. [DOI](https://doi.org/10.3758/s13428-026-03009-w)
- Stability landscapes of Ising networks. Cui, J., Lunansky, G., Lichtwarck-Aschoff, A., Mendoza, N. B., & Hasselman, F. (2026). Quantifying the stability landscapes of psychological networks. *Behavior Research Methods, 58*(3), 68. [DOI](https://doi.org/10.3758/s13428-025-02917-7)

## Changelog

### Development version

- Added panel stationarity checks, mlVAR diagnostics, and longitudinal network comparison with IVPP, INIT, and experimental mnet fixed-effect tests.
- Added Ising total-score selection correction, two-group relative temperature, GGM fit-index calibration, and stationary score distributions.
- Introduced the unified `quicknet_fit` object for cross-sectional and longitudinal network models.
- Extended cross-sectional support to EBICglasso, correlation, partial correlation, Ising, ordinal, and MGM networks through a consistent `quickNet()` interface.
- Added longitudinal modeling interfaces: `PanelNet()` for cross-lagged panel networks and `LongitudinalNet()` for `graphicalVAR` and `mlVAR` models.
- Added model-agnostic edge tables, node tables, network summaries, centrality helpers, and stability summaries.
- `Perturbation()` implements SymPerturb state interventions, adjacency blocking, signed pair increments, beam-search sequences and seven-utility VPPS with separate robustness and bootstrap results.
- `NIRA()` provides moderation gating, exact Ising threshold analysis and
  participant bootstrap, and Monte Carlo permutation tests and rank stability.
- `Perturbation(method = "ggmnira")` provides three KL analyses for EBICglasso
  fits, with signed node changes and participant bootstrap rankings.
- Perturbation plots display rankings, dose responses, node-level changes, communication blocking and sequence paths.
- Added `NetworkPower()` / `SampleSize()` for simulation-based network sample size planning.
- Added confirmatory, latent, SEM-panel, mixed VAR, and time-varying mixed VAR network wrappers.
- Added psychonetrics-backed panel and longitudinal models: `PanelNet(model = "ri_clpm")`, `PanelNet(model = "panel_gvar")`, `PanelNet(model = "panel_var")`, and `LongitudinalNet(model = "psychonetrics_gvar")`.
- Added psychonetrics latent/residual network models through `LatentNet(model = "lvm")`, `"lnm"`, `"rnm"`, and `"lrnm"`.
- Added psychonetrics meta-analytic network models through `MetaNet(model = "meta_ggm")`, `"meta_cor"`, and `"meta_gvar"`.
- Extended `ConfirmatoryNet()` to psychonetrics confirmatory Ising, correlation, covariance, and precision-matrix models.
- Added model-specific input requirement helpers and automatic input validation for main fitting functions.
- Added essential method references for supported network models, stability, bridge centrality, network comparison, and perturbation analyses.
- Updated legacy helper functions so they work with the new `quicknet_fit` object.
- Added testthat coverage for cross-sectional and longitudinal workflows.
- Cleaned package documentation, examples, spelling, and R CMD check issues.
