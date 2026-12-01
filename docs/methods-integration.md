# Epskamp methods integration

Acceptance scenarios were fixed before implementation. Small test budgets
check determinism and interface behavior. Repeated simulation summaries
describe the tested designs and report failures separately.

| Workflow | Initial scope | Required checks |
| --- | --- | --- |
| Panel stationarity | RI-CLPM and RI-CLPN, ordinary ML or FIML | Stable, temporal violation, mean violation, innovation violation, nonstationary first wave and failed fits |
| Longitudinal diagnostics | mlVAR, in-sample diagnostics | Native aligned predictions and residuals, irregular schedules, fitted scale and native simulation |
| Ising selection | Known lower bound on a binary unweighted sum | No truncation, light and heavy truncation, boundary information and settings in resamples |
| IVPP | Long panel and individual VAR(1), ordinary FIML | Four distinct models and comparisons, both design adapters, union support, local search and orientation |
| mnet | Two observed ESM groups, fixed lagged and fixed contemporaneous coefficients | Independent and paired exchange, complete and partial nulls, imbalanced groups and failed draws |
| Relative temperature | Two independent binary groups | Same and different temperatures, structural heterogeneity, missing anchors and response coding |
| INIT | Individual or disjoint series, overall and layer comparisons | Homogeneous and heterogeneous data, saturated AIC and common-support BIC |
| GGM calibration | Continuous Gaussian model, explicit omitted edges | Actual N of 80, 120 and 500, separate cutoff and validation draws, different omitted strengths |
| Landscape | Exact binary and stationary within-person Gaussian VAR(1) | Reference probabilities, response recoding, Lyapunov residual and unstable roots |

Prioritize native parameters and keep estimation, model selection and inference
separate. In repeated validation, count attempts, successful fits, defined
statistics and available decisions. Compute binomial uncertainty across
independent repetitions. Treat unsupported backend behavior as unavailable.

## Use the workflows

The following examples use only synthetic data. The installation includes the
data generators under `validation/`. See each help page for dependencies.

```r
library(quickNet)
source(system.file("validation", "epskamp-fixtures.R", package = "quickNet"))
set.seed(130)

# Four waves with shared dynamics and a stationary initial distribution.
stationarity <- PanelStationarity(qn_panel(), qn_nodes, design = "long", timevar = "time")
stationarity$table

# Training-sample fit of stationary multilevel VAR observations.
d <- qn_series(24, 45, mnet = TRUE)
ml <- LongitudinalNet(d, qn_nodes, day = "day", beep = "time", model = "mlVAR",
  temporal = "orthogonal", contemporaneous = "orthogonal")
diagnostics <- LongitudinalCheck(ml, subjects = 1, simulate = TRUE)
quicknet_report(diagnostics)

# The known recruitment rule required at least one symptom.
screened <- qn_ising(600)
screened <- screened[rowSums(screened) >= 1, ]
fit <- quickNet(screened, model = "ising", min_sum = 1, DoNotPlot = TRUE)
quicknet_report(fit)$selection$information

# The simulated groups differ only in their lagged structure.
p <- qn_panel_groups(scenario = "temporal")
ivpp <- LongitudinalCompare(p, qn_nodes, "id", timevar = "time", groups = "group",
  control = list(target = "temporal", other_layer = "equal", partial_prune = TRUE))
ivpp$table

# The two simulated ESM groups have equal fixed effects.
# Two permutations demonstrate the API and give a coarse null distribution.
mnet <- LongitudinalCompare(d, qn_nodes, "id", "time", groups = "group",
  design = "intensive", method = "mnet", control = list(permutations = 2, seed = 32))
mnet$table

# Two personal trajectories generated with the same coefficients.
init <- LongitudinalCompare(qn_series(), qn_nodes, "id", timevar = "time",
  design = "time_series", method = "init")
init$table

# The second group has inverse temperature 1.55 relative to the first.
cases <- rbind(transform(qn_ising(), group = "A"), transform(qn_ising(beta = 1.55), group = "B"))
temperature <- TemperatureNet(cases, letters[1:4], groups = "group", reference = "A")
temperature$comparisons

# Base model omits a–c. Validate each cutoff under a known true a–c edge.
calibration <- NetworkFitCalibration(network = qn_ggm(), n = 120, nsim = 10,
  misspecification = data.frame(from = "a", to = "c", weight = .25),
  control = list(design_source = "prespecified"))
calibration$table

# Independent Bernoulli(0.5) nodes yield (1, 2, 1) / 4.
binary <- NetworkLandscape(list(omega = matrix(0, 2, 2), tau = c(0, 0), beta = 1))
normal <- NetworkLandscape(list(B = qn_beta(), Sigma = qn_sigma(), nu = c(.15, -.2)))
binary$table
normal$table
```

## Implementation and interpretation

### A. Panel stationarity

`PanelStationarity()` starts from an unconstrained RI-CLPM (covariance) or
RI-CLPN (GGM). It calls the public `psychonetrics::ri_clpm_search()` release
route with an explicit criterion and alpha. Temporal rejection ends the
search. Later releases are recorded separately. First-wave stationarity is
eligible only after temporal, contemporaneous and innovation constraints are
retained. Intercepts may vary. Long observations retain their ordered wave
mapping and incomplete observations use FIML. The output contains the native
verdicts and inspected fits. A retained constraint is a conditional model
decision. AIC and BIC decisions have no common nominal error rate.
[Stationarity study](https://doi.org/10.31234/osf.io/f4ypz_v1).

### B. Clinical and intensive VAR diagnostics

`LongitudinalCheck()` dispatches only on fitted mlVAR models. It aligns native
point predictions and residuals by the original participant and measurement
keys. Missing occasions and day boundaries split simulation segments.
Original and standardized variables use the matching prediction scale.
Reported RMSE and R² concern fitted observations. The matrices, warning
messages, numerical fit and companion roots are separately available.
Native resimulation errors leave those segments unavailable. VARcheck is
optional until plotting and displays gaps as breaks. Contemporaneous residual
association can be part of the fitted model.
[VAR checking paper](https://doi.org/10.31234/osf.io/k6uz4_v3),
[VARcheck code](https://github.com/bsiepe/VARcheck).

### C. Binary total-score selection

Use `min_sum` or `selection = list(min_sum = ..., items = ..., population = ...)`.
The cutoff is the known recruitment or inclusion rule. The default `-Inf`
gives the existing uncorrected fit. With a finite cutoff, IsingFit counts
eligible rows in each response category for every conditional regression.
The confirmatory psychonetrics fit uses joint likelihood. Its category
counts describe the observed joint sample. `lowerbound.lambda` configures
the penalty path. Stability and comparison refits use the original binary
cutoff. Raw NCT uses the same cutoff when `binary.data = TRUE`.
Different fitted cutoffs are rejected. A common cutoff does not establish
label exchangeability. The adjustment requires a known unweighted
0/1 lower bound on exactly the modeled items.
[Boot et al., selection correction](https://doi.org/10.3758/s13428-025-02820-1).

### D. IVPP

The work flow uses `psychonetrics::ml_gvar()` on the long panel design and
`psychonetrics::gvar()` for personal series. It fits `free`, `temporal_equal`,
`contemporaneous_equal` and `both_equal`. Each likelihood ratio and information
criterion difference comes from its own pair on the same data. IVPP 1.1.2
reports the `free` comparison's LR, df and p in its `vs_bothEq` table.
To reproduce the discrepancy, fit data with both temporal and
contemporaneous differences, then compare the two rows separately against
`2 * (logLik_free - logLik_constrained)`. The regression test uses the
conditions `free -> temporal_equal` and `contemporaneous_equal -> both_equal`.
[IVPP paper](https://doi.org/10.1037/met0000824),
[audited IVPP source](https://github.com/xinkaidupsy/IVPP/tree/ccb0b69f6b800bf1f012d778f5be0d51b7e1826c).

Sparse comparisons first prune and reopen supported parameters in all
groups before applying equality. `parameter_states` uses fitted parameter
IDs. Beta is the constrained coefficient. PDC is a different scale and is
transposed from the verified native layout to row target and column source.
The local search needs `other_layer = "equal"` for a one-layer target.
`on_global = "always"` executes that search regardless of the global
decision, and `"if_rejected"` gates it on the selected criterion.
The pruning alpha applies to parameters compared with zero. Local releases
carry no per-edge error control. Search output is conditional on the
available native trajectory. The supported API starts with psychonetrics
0.17.8 and uses its explicit joint MI and pruned-release controls when
available. It does not reproduce the older 0.13.2 search numerically.

### E. Fixed-effect mnet

`LongitudinalCompare(method = "mnet", design = "intensive")` wraps
`mnet::mlVAR_GC()`. An isolated serial R process keeps the caller's
foreach registration and random stream intact. Independent tests relabel
whole participants. Paired tests swap conditions within participant.
`model_control$scale = FALSE` keeps a common measurement scale. The
symmetric contemporaneous statistic averages the two nodewise fixed
regression coefficients. Temporal effects use raw lag-1 coefficients.
`p_native` reports the strict exceedance calculation. `p_mc` includes
ties and the observed statistic in the finite Monte Carlo denominator.
Permutations are sampled, with replacement across draws. Corrected
p-values require a valid statistic in every draw. Singular fits and failed
or unavailable permutation draws appear in the diagnostics.
Per-edge conclusions are experimental, including under the partial null.
Random and between-person results are available only as native diagnostics.
[mnet paper](https://doi.org/10.3758/s13428-024-02541-x),
[mnet CRAN manual](https://cran.r-project.org/package=mnet).

### F. Relative temperature

The two groups must be independent and share the binary coding.
`TemperatureNet()` fixes reference beta to one and uses the open shared
parameters as anchors. By default omega is shared and tau stays free.
Use `control$shared` to declare different structural assumptions.
The auxiliary structural comparison uses the strongest available
anchor by absolute fitted value and is descriptive. Dense conditional
log-scale intervals are available. Sparse and partial fits expose beta
and information criterion changes as experimental results, with
post-selection p-values and intervals unavailable. When the structure
contains no nonzero free shared anchor, status is `unidentified`.
[Kong and Epskamp preprint](https://osf.io/preprints/psyarxiv/deu2p_v1),
[author code tutorial](https://sachaepskamp.com/APS2026/).

### G. INIT-style comparison

The scope is overall or single-layer equality for adequately long disjoint
series. Use a distinct series key for each person or disjoint period and
retain the measurement indices. No dates are joined across series.
The saturated comparison defaults to AIC and the shared-support pruned
comparison defaults to BIC. The implementation uses public psychonetrics
model operations with no dependency on the original INIT package.
[INIT paper](https://doi.org/10.1037/met0000638),
[original INIT code](https://github.com/RiaHoekstra/INIT).

### H. GGM fit calibration

In netDFI 1.2.0's audited source, `ggm_dt_sim()` calls the generator with
`n = 500` regardless of its argument. Sourcing the upstream function and
calling it with `iter = 1`, `par_fun = lapply`, and N set to 80, 120 and
500 produced 500 rows each time. quickNet uses the public bootnet
Gaussian generator with the requested N and checks the generated row count
immediately. The generating model may contain specified extra true edges.
The fitted support stays fixed in every batch. Use a predicted or fitted
GGM only with its corresponding design assumptions. Set
`design_source` to record discovery-data selection.
Reported type-1 quantiles use full-precision fits and include
order-statistic uncertainty. Separate simulated data evaluate specificity
and sensitivity per index. Complex missingness, ordinal data and joint
decision rules are outside the supported scope.
[Calibration paper](https://doi.org/10.31234/osf.io/5wj2y_v2),
[audited netDFI source](https://github.com/xinkaidupsy/netDFI/tree/0c9cc5b8f651d5268d94c04d8b26da40217a8451).

### I. Deterministic landscapes

For Ising models, the microstate log weights include thresholds, each
undirected pair once, the supplied inverse temperature and the original
response values. The default maximum is 20 nodes. Raising the limit to
24 still requires enumerating every state. Score regions use an open left
and closed right boundary. Modes and barriers are defined along attainable
scores. `neglogp` and `beta_scaled` represent `-log(P)` and `-log(P)/beta`.
With two independent zero-threshold nodes and beta one, the exact
probabilities are (1, 2, 1)/4. The upstream Isinglandr distribution simulation
under review tends toward (3, 8, 3)/14 in this case. The implementation uses
no macrostate transition kernel.

For a stable Gaussian VAR(1), the within-person score is Gaussian.
The covariance solves `V = B V B' + Sigma`. A supplied or extracted
conditional intercept is converted using `mu = solve(I - B, nu)`.
Centered graphicalVAR results use the fitted intercept and slope columns.
For supported psychonetrics var1 fits, the two mean slices yield the
conditional intercept. The Lyapunov residual and spectral radius are
returned with the moments. A score potential or stationary density concerns
the statistical model.
[Idiographic dynamics paper](https://doi.org/10.3758/s13428-026-03009-w),
[Ising landscape paper](https://pmc.ncbi.nlm.nih.gov/articles/PMC12923465/).

## Run validation

After installing the package and its optional dependencies, run the
following commands in a clean directory or point the scripts at a dedicated
validation directory. Each validation module writes its own replayable
checkpoints. Use a separate output directory after a code revision.

```sh
Rscript --vanilla -e 'testthat::test_local(".")'
R CMD build .
R CMD check --no-manual quickNet_0.0.0.9001.tar.gz
Rscript --vanilla inst/validation/validate-epskamp.R all validation-output
```

Run an individual module by changing `all` to its letter. The validation
script fixes seeds by module, scenario and repetition. Decision rates
use the available decisions as the denominator, with attempts, fit
successes, valid statistics, decisions and exact binomial intervals
reported separately. For mnet the number of repeated data sets and the
permutations per data set are separate. Replicate-level outcomes for
different edges share a data set.

## Observed validation

The repeated runs used Linux under WSL, R 4.5.3, psychonetrics 0.17.8,
mlVAR 0.7.3, mnet 0.1.4, VARcheck 0.1.1, bootnet 1.9.1, IsingFit 0.4
and graphicalVAR 0.4.1. The [validation CSV](epskamp-validation-summary.csv)
records per-endpoint numerators, denominators and uncertainty.
The new workflow test file also ran against development psychonetrics 0.18
at `e17e7f0ec9ac6134fc65d477dfa5238b1ee2aa8b`.

| Module | Repeated designs and results |
| --- | --- |
| A | 40 repetitions per design. All 40 large temporal violations stopped at the first step. The means constraint was released in 38/38 eligible mean-shift runs. The first-wave constraint was rejected in 32/32 eligible first-wave violations. In the stationary scenario 3/40 rejected temporal equality. |
| B | Eight repetitions each for high noise, trend and heteroskedasticity. All 24 kept the time break. Rounding-size reconstruction errors were below 1e-14. |
| C | 40 repetitions per cutoff. With no truncation the two estimates agreed. Under heavy truncation mean edge RMSE was 0.297 with correction and 0.956 without. Both paths failed at the extreme boundary where all recorded responses were ones. |
| D | 24 repetitions per scenario. The large temporal, contemporaneous and combined differences each led to 24/24 overall BIC selections for the heterogeneous model. The tested equal scenarios, including incomplete and imbalanced panels, each selected equality in 24/24. Local state recovery had scenario means of 0.78–0.99. These are BIC selection rates. |
| E | Eight data sets per scenario with 19 permutations per set. There were 729/760 accepted permutation fits and only 19/40 data sets with all corrected p-values available. The altered lag was detected in 3/3 available independent data sets and 5/5 available paired data sets. In the paired full-null scenario only 1/8 data sets had available decisions. Fixed-effect inference remains experimental. |
| F | 40 repetitions per scenario. All 40 no-anchor designs were flagged. Under the dense shared structure with beta two set to 1.55, the mean beta bias was +0.057. An altered group structure at equal true beta produced large positive bias from dense equality. One of 40 partial-search replications was unidentified. |
| G | 30 repetitions per design. Under equal generating parameters, saturated AIC selected different networks 6/30 times and pruned BIC 0/30 times. Both selected differences in the 30 intentionally heterogeneous series. |
| H | 120 attempts per sample size and batch, with requested N of 80, 120 or 500. The independent CFI specificity estimates were 115/120, 114/120 and 115/120. CFI sensitivity to the strong omitted edge was 47/120, 60/120 and 120/120. All fits in these scenarios succeeded. |
| I | Zero error for the two-node reference distribution, recoding error at floating-point precision, Lyapunov residual below 1e-14 and an explicit unstable-root rejection. |

For example, stationary temporal rejection in A was 0.075 with Monte Carlo
SE 0.042 and a 95% exact interval of about 0.016–0.204. The 6/30
saturated INIT choices have Monte Carlo SE 0.073 and a 95% interval of
about 0.077–0.386. With 19 mnet draws the smallest corrected p-value is
0.05. The small mnet repetition count and unavailable decisions give
especially wide intervals. The estimates characterize the simulated
designs and their documented assumptions.

## Later work

Bayesian GGMs, unknown subgroups via scGVAR, mixture and latent
longitudinal searches, Blume–Capel, macrostate simulation and animation,
additional mnet targets, multi-group or repeated-measure temperature
inference, and DFI methods for time-series estimators remain outside this
integration.
