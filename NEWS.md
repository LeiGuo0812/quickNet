# quickNet 0.0.0.9001

## Network methods integration

- Added `PanelStationarity()` for RI-CLPM and RI-CLPN searches, and
  `LongitudinalCheck()` for native mlVAR in-sample diagnostics.
- Added `LongitudinalCompare()` for panel and personal IVPP, the INIT-style
  overall comparison of individual series, and experimental mnet comparisons
  of fixed temporal and contemporaneous effects. IVPP computes every
  conditional likelihood comparison using its own model pair.
- Formalized known binary lower sum-score selection in Ising fits. The same
  cutoff is used in fitting, bootstrap, case dropping and eligible
  label permutations.
- Added relative two-group Ising temperature with explicit identification
  checks, design-specific continuous GGM fit calibration with the requested
  simulation N, and exact Ising and analytic Gaussian VAR landscapes.
- The [integration guide](docs/methods-integration.md) records fitted
  parameter scales, backend versions, validation results and experimental scope.

# quickNet 0.0.0.9000

## Virtual perturbation documentation

- The English and Chinese guides now cover every `Perturbation()` method,
  including standalone examples for SymPerturb, Ising threshold perturbation,
  Ising NIRA, and the three GGMNIRA analyses. The examples demonstrate how to
  inspect rankings, visualize effects, and extract reporting tables.
- Removed the standalone time-series coupling test, its export, and its
  dedicated help, examples, and validation files.

## GGMNIRA for EBICglasso networks

- `Perturbation(method = "ggmnira")` calculates the joint KL for single-node
  and whole-construct shifts and the marginal KL for cross-construct shifts.
  It reports signed changes in model-implied means alongside KL rankings.
  `summary()`, `plot()`, and `quicknet_report()` support the new results.
  The implementation follows equations 9–16 and Section 4 of Wu, Y., Wang, F.,
  and Liu, H. (2026), *GGMNIRA as a Gaussian Graphical Model Extension of the
  NodeIdentifyR Algorithm for Projected Node Importance*.
  [arXiv:2607.00915v2](https://arxiv.org/abs/2607.00915v2)
- Participant bootstrap preserves the original EBICglasso and correlation
  settings. It reports rank frequencies, gaps between the first two KL values,
  and failed refits.
- On the authors' Rest Intolerance data (745 participants, eight items), a
  unit shift ranked NF2 first for full-network KL (7.88503). All three analyses
  matched the rankings from the authors' implementation at commit `9b3583a`.
  quickNet averages the fitted precision matrix with its transpose before
  calculation. With a shared symmetric matrix, the maximum absolute KL
  difference across the three analyses was below `2e-14`.
- All five participant bootstrap refits succeeded with `cor_auto`, `gamma = 0`,
  and seed `2026`. The cross-construct KL values agreed with independent refits
  of the same resampled rows within `2e-14`. Changing either the gamma or the
  correlation method changed the fitted precision matrix in the comparison.
  These resamples verify the refit settings and calculations.
  [Reproducible check](tools/validate-ggmnira.R)

## Exact NIRA for binary Ising networks

- `NIRA()` and `Perturbation(method = "nira")` now compute exact equilibrium
  means, intervention effects, and target ranks by default up to 20 binary
  Ising nodes. The `exact_max_nodes` setting controls the cutoff for automatic
  selection of Monte Carlo. Exact results, reports, plots, and help cite the
  method. [Cui (2026)](https://doi.org/10.1177/25152459261495514)
- In exact mode, `bootstrap_reps` optionally resamples the original
  participants and refits the exploratory Ising model with its original
  settings. It reports effect intervals, standard errors, rank frequencies,
  and refit failures. The fixed-edge moderation check applies to both engines.
- On Wang et al.'s seven-node GAD-7 example (2,404 rows), exact enumeration
  reproduced the ranking in Cui's Figure 1. All eight condition means agreed
  with independent state-probability calculations within `1e-12`. The largest
  difference from the 5,000-chain Monte Carlo comparison was 0.06194 symptoms.
  All 200 participant refits succeeded. ASH, RES, and UW ranked first in
  89.5%, 7.0%, and 3.5% of draws, respectively. These comparisons used a
  fixed edge matrix. [Wang et al. (2026)](https://doi.org/10.1177/25152459261452944)
- `R CMD check --no-manual` passed with 3,062 test assertions under R 4.5.3
  in WSL. The updated NIRA README example ran independently.
  [Validation and reproduction](docs/intervention-reliability-validation.md#exact-nira-audit-on-2026-11-21)

## Native network recovery and sample-size planning

- `NetworkPower()` now defaults to `bootnet::netSimulator()` with an explicit
  assumed network. Native recovery measures, conditions, errors, summaries and
  plots are retained; this descriptive method does not automatically select N.
- The `powerly` method preserves the native Monte Carlo, monotone-spline and
  stratified-bootstrap search, sample-size interval and convergence state.
  Curve attainment, convergence and independent validation are reported separately.
- `ValidateNetworkPower()` wraps `powerly::validate()` and adds Monte Carlo
  standard errors and exact-binomial intervals to the native validation output.
- Removed the custom `monte_carlo` planning method, its network generator,
  adaptive grid, recovery metrics and selection rule. Removed the legacy
  `estimator` and `powerly_args` controls and the custom numerical edge threshold;
  native netSimulator estimator controls, including `threshold`, pass through `...`.
  `SampleSize()` forwards directly to the native planning entry point.
- Missing bootstrap-median curves no longer fall back to a point-curve
  recommendation. Unsupported powerly generator or estimator controls fail
  explicitly. Recovery planning remains conditional on the assumed network.

## Stability interfaces and validation

- Fixed powerly input checks that rejected generic missing-data settings or
  partially matched `measure_value` and `statistic_value` as metric names.
- `Stability()` rejects unsupported fitted models before resampling.
  `get_stability_plot()` exports available custom edge and case-drop tables and
  reports unavailable output explicitly; custom case-drop tables are not CS coefficients.
- The workflow validator now checks and saves independent powerly validation objects.
- On 2026-10-07, complete `R CMD check --no-manual`, including help-page examples,
  passed in Linux/WSL with R 4.5.3. All 3013 test assertions passed without failures,
  warnings or skips; all 37 independent README analysis blocks and 24 PDF/SVG
  graphics checks passed. The bilingual executable code matches.
  See `docs/package-functional-check.md` for scope and evidence.

## Independent documentation examples

- Every analysis code block in both READMEs constructs its own input data or
  simulation design and displays its results. Examples can run individually
  from a fresh R session, including input checks and downstream analyses.
- Workflow validation executes each documented block in a separate R process
  and compares the English and Chinese code. Installation commands are excluded
  from analysis execution.

## Result consistency and validation

- Centrality and bridge statistics use the fitted network matrix. Directed
  matrices use rows as outcomes and columns as sources; named matrix axes and
  study sample sizes are aligned explicitly. Meta-GVAR preserves its past and
  current time blocks. Comparisons reject incompatible edge direction meanings.
- Longitudinal inputs distinguish omitted time indices from explicit time keys,
  retain original row mappings, and record the actual observations and subjects
  used in lagged, node-specific and local estimates. Reports separate these
  counts from input rows and backend sample sizes.
- Fit diagnostics retain backend convergence, inadmissibility and parameter
  checks, with unknown status when evidence is unavailable. Native warnings are
  saved in reports. Nonfatal glmnet partial paths retain source-returned solutions.
- Resampling results record failed/undefined repetitions and available failure
  reasons. Whole-subject longitudinal resampling preserves trajectories and
  rejects incomplete network layers. Percentile intervals describe the source
  estimator and are not presented as calibrated edge-significance tests.
- NIRA infers its moderation rule from the fitted Ising backend and distinguishes
  fixed-network Monte Carlo uncertainty from participant uncertainty. SymPerturb
  states its tie convention and complete participant-bootstrap procedure.
- Reproducible validation includes direct source-package comparisons, hand
  calculations, exact Ising states, Gaussian integration, exhaustive small
  sequence searches and finite-simulation coverage/ranking assessments.
- Both READMEs contain executable demonstration workflows with explicit small
  simulation budgets. CI executes both languages. Cairo PDF export supports
  multilingual labels, and undefined centrality values receive a plot caption.
  Workflow and small/medium serial/parallel performance measurements are recorded
  separately from statistical evidence.

## Saved models and backend compatibility

- Historical EBIC settings are recovered from saved estimator defaults and
  arguments for reports and downstream refits. Reports distinguish CLPN data
  preprocessing from glmnet standardization and omit inapplicable correlations.
- Longitudinal psychonetrics controls follow the installed backend interface;
  unsupported explicit within-person centering receives a clear diagnostic.
- Reproducible compatibility checks cover historical serialized fits, complete
  and minimal dependency environments. CI defines Windows, Linux and macOS
  checks with a recorded dependency snapshot and current dependencies.

## Dependence tests

- Paired network comparison follows NetworkComparisonTest's within-pair
  label swaps and records its exchangeability assumptions and permutation
  details. Participant row positions are retained during swaps. Paired binary
  inputs satisfy the same category-count restriction as their conditional
  permutation samples.
- Validation includes official NCT numerical comparisons, independent paired
  swap enumeration, and reproducible null simulations for paired data.

## Model parameters

- Model arguments are supplied directly through function parameters and `...`.
  Backend controls inherit source defaults; invalid or conflicting arguments
  fail explicitly. Fit metadata records backend versions and effective settings.
- MGM and mixed VAR use CV by default, with AND regularization for MGM;
  time-varying VAR uses EBIC. MGM requires variable types and levels; dynamic
  MGM requires lags, and time-varying models require estimation points and bandwidth.
- EBICglasso honors correlation and missing-data controls. Ordinal association
  estimation preserves psych's smoothing and category guard. Correlation models
  do not silently replace undefined correlations or repair the correlation matrix.
- mlVAR inherits its default effect structures, graphicalVAR estimates subject
  networks, and psychonetrics inherits estimator, covariance and missing-data defaults.
  CLPN forwards glmnet controls and records grouped CV folds and actual fold counts.
- LatentNet forwards lavaan estimators and uses its identification defaults.
  Panel SEM accepts native lavaan controls while retaining explicit residual syntax.
- Powerly uses its native simulation counts and accepts arguments directly.
  NetCompare, Bridge and netCor use the source defaults for testing and normalization.
- Stability and comparison preserve fitted model controls; observation-specific
  controls requiring manual resampling alignment are rejected clearly.

## EBIC settings

- `gamma = NULL` selects 0.5 for EBICglasso/graphicalVAR and 0.25 for
  Ising and EBIC-selected MGM/mixed VAR/time-varying mixed VAR. Explicit values in [0,1] are
  validated and retained. Non-EBIC estimation and CV record inactive gamma
  as NULL. NetworkPower's netSimulator method accepts gamma as a native tuning
  alias; powerly's public API cannot change its internal gamma.
- Stability and network comparison preserve fitted estimation settings.
  `NetCompare()` accepts two exploratory cross-sectional `quicknet_fit`
  objects with matching settings and records its effective gamma.
- Reports and NIRA provenance use backend evidence or recorded metadata for
  existing fits. Resampling requires a known original EBIC gamma. Console
  explanations and bilingual documentation describe the model defaults.

## Virtual perturbation

- Continuous `Perturbation()` methods implement the SymPerturb 0.1.0 method
  specification. Gaussian means and ridge-regularized covariance are estimated
  from finite participant data in `fit$data`; topology uses thresholded partial
  correlations. Default outcome bounds are [0,4], with `bounds = NULL` available
  for unbounded outcomes.
- `dosage`, `knockout` and `knockdown` apply target location/scale maps and update
  the complete mean and covariance. `remaining_strength` expresses the retained
  target state fraction. State rankings use `system_benefit`, the weighted
  standardized improvement over non-target outcomes.
- `edge_block` and `node_block` attenuate adjacency edges and report
  `communication_block`, the relative loss of finite-step propagation.
- `combination` evaluates unit-dose target pairs on a common non-target outcome
  set. `incremental_pair_value` is joint benefit minus the better single-target
  benefit, retaining signed values.
- `sequence` uses beam search with discounted marginal benefits and costs,
  retaining candidate sequences and their stepwise paths. It shares its scored
  candidate table with the complete `symperturb` workflow.
- `symperturb` reports seven-utility VPPS, 13 separate robustness scenarios,
  scenario ranks and complete-pipeline bootstrap intervals, rank draws and
  top-k probabilities. Both full analysis and sequence optimization require
  a module mapping covering all symptoms and containing at least two modules.
- Perturbation results support summary, ranking, dose-response, node-change,
  communication-block and sequence plots, plus structured reports. Node-change
  plots display one selected condition. Documentation includes configuration,
  result fields, numerical validation and reproduction commands.

## Ising threshold intervention

- `ising_threshold` provides single-chain Gibbs threshold sensitivity analysis.
- `NIRA()` and `Perturbation(method = "nira")` implement the single-network
  workflow described by Wang et al. (2026): moderation prerequisite assessment,
  baseline and per-node simulations, adjusted plus-one permutation tests,
  and repeated-simulation rank stability.
- NIRA supports cross-platform parallel execution with reproducible
  L'Ecuyer-CMRG task streams and literature-compatible or native simulation
  engines. The `quicknet_nira` object supports print, summary, plot and
  `quicknet_report()` methods.
- Printed results and reports explain Ising EBIC settings, moderation
  statistics and Cohen's d sign conventions, with references at the end.
- Virtual perturbation results represent model-implied projections for
  hypothesis generation and candidate screening, not causal treatment effects.
