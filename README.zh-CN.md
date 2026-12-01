![QuickNet](https://github.com/LeiGuo0812/quickNet/assets/50766698/240de5bc-e4a9-41ef-b04e-97e4e6b9878b)

# quickNet

[English version](README.md)

`quickNet` 提供一组快速估计、绘制、汇总和比较心理网络的 R 接口。主要建模函数返回 `quicknet_fit` 对象，旧接口名称仍可使用，同时支持横断面网络、横滞后面板网络和密集纵向网络。

## 安装

### 在线安装

```r
if (!require(devtools)) {
  install.packages("devtools")
}

devtools::install_github("LeiGuo0812/quickNet")
```

### 本地安装

点击 `Code -> Download ZIP` 下载源码压缩包，并将 R 工作目录切换到压缩包所在位置。

```r
if (!require(devtools)) {
  install.packages("devtools")
}

devtools::install_local("quickNet-main.zip")
```

部分模型依赖可选后端包：`PanelNet(model = "clpn")` 需要 `glmnet`，`PanelNet(model = "ri_clpm" / "panel_gvar" / "panel_var")` 需要 `psychonetrics`，`LongitudinalNet(model = "graphicalVAR")` 需要 `graphicalVAR`，`LongitudinalNet(model = "mlVAR")` 需要 `mlVAR`，`LongitudinalNet(model = "psychonetrics_gvar")` 需要 `psychonetrics`。
其他扩展模块会使用可选后端包：`powerly`、`psychonetrics`、`lavaan` 和 `MASS` 分别用于样本量规划、验证性网络、潜变量/残差网络和 SEM 面板网络。

分析接口也使用可选后端。`PanelStationarity()` 需要 psychonetrics 0.17.5 或更新版本，
IVPP 和 INIT 需要 0.17.8 或更新版本，`TemperatureNet()` 需要 0.15.9 或更新版本。
`NetworkFitCalibration()` 也使用 psychonetrics。`LongitudinalCheck()` 需要
mlVAR 0.7.3 或更新版本，绘图使用 VARcheck。实验性 mnet 比较需要 mnet 0.1.4
或更新版本、mlVAR 0.7.3 或更新版本及 callr。

## 统一输出对象

主要建模函数返回 `quicknet_fit` 对象。常用字段包括：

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

fit$graph             # 默认网络矩阵
fit$networks          # 网络层
fit$edges             # 边表
fit$nodes             # 节点指标表
summary(fit)
plot(fit)
```

使用 `model_registry()` 可以查看包级模型注册表，包括模型家族、后端、
分析类型、网络层、可报告结果、关键参考文献和已知限制。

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

`quicknet_report(fit)` 返回面向学术汇报的结果表。对于基于
psychonetrics 的模型，报告会在常规样本、网络、边和节点摘要之外，
额外包含 `fit_indices`、`parameters`、`modification_indices` 和
`constraints`。

`PanelStationarity()`、`LongitudinalCheck()`、`LongitudinalCompare()`、
`TemperatureNet()`、`NetworkFitCalibration()` 和 `NetworkLandscape()` 返回
`quicknet_analysis` 对象。用 `summary()` 查看主要结果表，用 `$status` 检查分析状态，
用 `quicknet_report()` 提取汇报结果。各节示例还展示了对应分析的其他常用字段。

## 可用模型

| 数据类型 | 函数 | 模型名称 | 说明 |
| --- | --- | --- | --- |
| 横断面连续数据 | `quickNet()` | `"EBICglasso"` | 基于 EBICglasso 的高斯图模型，默认模型 |
| 横断面连续数据 | `quickNet()` | `"correlation"` | 相关网络 |
| 横断面连续数据 | `quickNet()` | `"partial"` | 偏相关网络 |
| 横断面二分类数据 | `quickNet()` | `"ising"` | Ising 网络 |
| 横断面有序分类数据 | `quickNet()` | `"ordinal"` | 多分相关/有序变量网络 |
| 横断面混合数据 | `quickNet()` | `"mgm"` | Mixed Graphical Model |
| 宽格式面板数据 | `PanelNet()` | `"clpn"` | 横滞后面板网络，返回有向网络 |
| 宽格式面板数据 | `PanelNet()` | `"ri_clpm"` | 基于 `psychonetrics` 的随机截距横滞后面板模型，用于区分个体内动态和稳定个体间差异 |
| 宽格式面板数据 | `PanelNet()` | `"panel_gvar"` | 基于 `psychonetrics::panelgvar()` 的 panel graphical VAR，返回 temporal、within 和 between 网络层 |
| 宽格式面板数据 | `PanelNet()` | `"panel_var"` | 基于 `psychonetrics::panelvar()` 的 panel VAR，返回 temporal 和协方差型 within/between 网络层 |
| 宽格式面板数据 | `PanelSEMNet()` | `"panel_sem"` | 基于 lavaan 的 SEM 横滞后面板网络，并返回模型拟合指标 |
| 长格式密集纵向数据 | `LongitudinalNet()` | `"graphicalVAR"` | 基于 `graphicalVAR::mlGraphicalVAR()` 的 temporal、contemporaneous、between 网络 |
| 长格式密集纵向数据 | `LongitudinalNet()` | `"mlVAR"` | 基于 `mlVAR::mlVAR()` 的 temporal、contemporaneous、between 网络 |
| 长格式密集纵向数据 | `LongitudinalNet()` | `"psychonetrics_gvar"` | 基于 `psychonetrics::gvar()` 的 lag-1 graphical VAR，返回 temporal 和 contemporaneous 网络 |
| 时间序列混合数据 | `MixedVARNet()` | `"mixedVAR"` | 适用于连续和分类变量混合时间序列的 mixed VAR 网络 |
| 时间序列混合数据 | `TimeVaryingNet()` | `"time_varying_mvar"` | 在用户指定时间点估计 time-varying mixed VAR 网络 |
| 横断面连续数据 | `ConfirmatoryNet()` | `"confirmatory_ggm"` | 用户指定自由边/固定零边的验证性高斯图模型 |
| CFA/SEM 数据 | `LatentNet()` | `"latent_network"` | CFA 后的潜变量相关网络和可选项目残差网络 |
| CFA/SEM 数据 | `LatentNet()` | `"lvm"` | psychonetrics 潜变量模型，返回潜变量和残差协方差层 |
| CFA/SEM 数据 | `LatentNet()` | `"lnm"` | psychonetrics latent network model，潜变量网络以 GGM 估计 |
| CFA/SEM 数据 | `LatentNet()` | `"rnm"` | psychonetrics residual network model，项目残差网络以 GGM 估计 |
| CFA/SEM 数据 | `LatentNet()` | `"lrnm"` | psychonetrics latent-and-residual network model，同时返回潜变量和残差 GGM 层 |
| 元分析相关/协方差数据 | `MetaNet()` | `"meta_ggm"` | 基于 psychonetrics 的元分析高斯图模型，可使用多个研究的相关/协方差矩阵或研究层原始数据 |
| 元分析相关/协方差数据 | `MetaNet()` | `"meta_cor"` | 基于 psychonetrics 的元分析合并相关网络 |
| 元分析密集纵向数据 | `MetaNet()` | `"meta_gvar"` | 基于 psychonetrics 的单阶段元分析 GVAR，返回 temporal 和 contemporaneous 网络层 |
| 验证性横断面数据 | `ConfirmatoryNet()` | `"confirmatory_ising"` | 基于 psychonetrics 的验证性 Ising 模型，适用于二分类变量 |
| 验证性横断面数据 | `ConfirmatoryNet()` | `"confirmatory_cor"` | 基于 psychonetrics 的验证性相关模型 |
| 验证性横断面数据 | `ConfirmatoryNet()` | `"confirmatory_covariance"` | 基于 psychonetrics 的验证性协方差模型 |
| 验证性横断面数据 | `ConfirmatoryNet()` | `"confirmatory_precision"` | 基于 psychonetrics 的验证性精度矩阵模型 |

样本量规划使用单独的 `quicknet_power` 对象，由 `NetworkPower()` 或别名 `SampleSize()` 返回。默认的原生 netSimulator 流程比较各模拟条件的恢复情况；powerly 还可搜索推荐样本量，并通过 `ValidateNetworkPower()` 进行独立验证。

`EBICglassoNet()` 是保留的便捷接口，等价于估计 `model = "EBICglasso"` 的横断面网络。

在论文或学术汇报中使用本包时，应根据实际使用的模型和分析类型引用相应方法文献。必要参考文献见 [参考文献](#参考文献)。

## 输入格式要求

每个模型都有明确的输入检查。可以使用 `input_requirements()` 查看某个模型的输入格式，也可以在拟合前用 `check_input()` 诊断数据。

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

主要建模函数内部也会调用同一套校验器。明确的格式错误会提前停止；样本量过小、二分类变量极度不平衡等风险情况会以 warning 提醒。

## 模型参数与源软件默认值

参数直接写在函数调用中，不需要构建参数对象：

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

额外的建模参数通过 `...` 传给所选后端，未指定的参数继承后端默认值。
`quickNet()` 中同时属于估计器和绘图的参数（如 `threshold`）优先用于估计；
绘图设置可在 `plot(fit, threshold = ...)` 中指定。后端不支持的参数会报错。

- EBICglasso 继承 bootnet 的相关估计和缺失处理；显式的 `cor_method` 会传到估计器。
  相关网络默认使用 Pearson 相关；缺失处理需明确指定。有序网络保留 psych 的平滑与类别数限制。
- MGM 必须指定 `types` 和 `levels`。Mixed VAR、时变 VAR 必须指定 `lags`；
  时变 VAR 还必须指定 `estpoints` 和 `bandwidth`，这些参数没有源软件默认值。
- mlVAR 继承 `default` 估计器与效应结构；graphicalVAR 默认估计个体网络。
  `day`、`beep` 可省略。psychonetrics 默认不标准化数据，RI-CLPM 默认使用协方差结构。
- CLPN 的 `standardize` 控制 glmnet 内部标准化；`standardize_data = FALSE`
  控制可选的逐波预处理。按受试者分组的 CV 和相邻波次合并属于该面板方法的规则。
- 验证性与潜变量模型继承对应后端的估计器、缺失处理和识别设置。
  `LatentNet(..., estimator = "MLR")` 可直接配置 lavaan；其 `std.lv` 默认为 FALSE。
- `NetworkPower()` 默认调用原生 `bootnet::netSimulator()`，需明确指定
  `model_matrix`、候选 `sample_sizes` 和 `replications`；用 `default` 配置估计器，
  `tuning` 配置 EBIC，`dataGenerator` 配置测量模型。
  Powerly 默认使用 sensitivity、30 个样本量点、30 次重复和 10000 次 bootstrap；
  提供 `model_matrix`（或 `nodes`、`density`），并指定 `range_lower`、`range_upper`。
- `NetCompare()` 默认 100 次置换，逐边和中心性检验默认关闭；
  `Bridge()` 默认不归一化，`netCor()` 默认 999 次置换且不绘图。

实际设置、后端版本和方法预设分别记录在 `fit$meta$backend_settings`、
`backend_version`、`method_presets` 中。稳定性和网络比较保留原有估计参数；
无法自动对应到重抽样行的权重或折分参数会明确报错。
NIRA 和 SymPerturb 使用各自方法要求的预设，详见对应章节。
完整核查范围和来源见 [参数核查记录](docs/backend-parameter-audit.md)。

## EBIC 参数设置

`gamma = NULL` 按模型解析 EBIC 超参数。显式指定 [0,1] 内的数值时优先使用
该值，其中 0 表示 BIC。

| 模型／函数 | 实际默认 gamma |
|---|---:|
| `quickNet(model = "EBICglasso")`、`EBICglassoNet()` | 0.5 |
| `quickNet(model = "ising")`；采用 `lambdaSel = "EBIC"` 的 MGM | 0.25 |
| `LongitudinalNet(model = "graphicalVAR")` | 0.5 |
| `MixedVARNet()`／`TimeVaryingNet()`，且 `lambdaSel = "EBIC"` | 0.25 |
| `NetworkPower(method = "netSimulator", default = "EBICglasso")` | 使用原生 `tuning = 0.5` |
| correlation、partial、ordinal、mlVAR，或 `lambdaSel = "CV"` 的 mixed VAR | 不适用 |

MGM 和 Mixed VAR 继承源软件的 CV 默认值；MGM 使用 AND 规则。时变 VAR
默认使用 EBIC。使用 `lambdaSel = "EBIC"` 时，MGM 家族的默认 gamma 为 0.25。
采用 CV 或不使用 EBIC 选模时，gamma 不参与估计，`fit$meta$gamma` 为 `NULL`，
报告不展示该参数。
原生 netSimulator 的 EBIC 设置通过 `...` 中的 `tuning` 配置。
Powerly 的参数直接写入函数调用，例如 `samples = 30, boots = 10000`。
其内部 GGM 估计器的 gamma 默认值为 0.5，单独记录为 `backend_gamma`；
显式提供非 `NULL` 的顶层 `gamma` 会报错。Powerly 公共接口也不支持配置
序数级数 `levels`；需要改变测量生成设置时，使用 netSimulator 的 `dataGenerator`。
当前 ordinal 接口估计关联网络，
不进行 EBIC 选模。验证性模型、潜变量模型和元分析接口也不使用此 EBIC 参数。

`Stability(raw_data, model = ...)` 与 `quickNet()` 使用相同的模型默认值。
`Stability(fit)` 保留拟合时的实际设置。旧对象缺少元数据时，可从后端拟合结果
恢复 gamma；若无法确定原始值，需先重新拟合原始数据，再进行重抽样。

`NetCompare(data1, data2, binary.data = TRUE)` 默认使用 0.25；原始高斯数据
比较默认使用 0.5。`NetCompare(fit1, fit2)` 支持两个探索性横断面
`quicknet_fit` 对象，保留两者一致的估计设置，拒绝冲突的 gamma 覆盖值。
Bootnet 对象沿用其估计参数；自定义估计器通过 `estimatorArgs` 配置。
比较结果的实际 gamma 存储于 `result$info$call$gamma`；自定义估计器中不适用
或无法确定的 gamma 记为 `NULL`。

NIRA 分别记录 Ising 建网 gamma 和调节分析的 `moderation_lambda = 0.25`，
后者传给 MGM 的 EBIC `lambdaGam`。SymPerturb 的 `propagation_gamma = 0.45`
控制传播衰减，是另一个参数。

## 最小使用示例

每个分析代码块都是可独立运行的完整示例：加载 quickNet、构造输入数据、执行分析，最后查看结果。安装好所需依赖后，可将任意完整代码块复制到干净 R 会话中运行，无需先执行其他示例或准备外部数据。样本量规划先定义数据生成设计，再由规划函数生成模拟数据。随机模拟使用固定种子和明确的小规模演示预算，正式分析时请设置适合的预算。执行记录见[独立示例核验](docs/workflow-validation.md)。

### 1. EBICglasso 横断面网络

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

也可以使用旧接口名称：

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

### 2. 相关网络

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

### 3. 偏相关网络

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

### 4. Ising 二分类网络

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

#### 总分筛选后的 Ising 网络

研究按建模条目的 0/1 未加权总分筛选样本时，用 `min_sum` 指定已知的纳入下限。下面保留至少有一项取值为 1 的观测，并在估计 Ising 网络时使用同一阈值。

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

`ConfirmatoryNet(model = "ising")` 也接受 `min_sum`。要同时记录条目名称或目标总体，可使用 `selection = list(min_sum = 1, items = names(screened_data), population = "目标总体")`。`Stability()` 和 `NetCompare()` 会沿用支持的拟合对象中记录的阈值。对原始二分类数据调用 `NetCompare()` 时，设置 `binary.data = TRUE` 并给出已知阈值。修正依赖原始筛选规则和筛选后各条目的有效变异。省略筛选下界或设为 `min_sum = -Inf` 时，使用未修正的估计。

### 5. 有序分类网络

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

### 6. 混合图模型 MGM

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

## 纵向网络示例

### 7. 横滞后面板网络 CLPN

`PanelNet()` 使用宽格式数据。列名默认格式为 `节点名_t波次`，例如 `x1_t1`、`x1_t2`。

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
panel_fit$networks$default       # 包含自回归和横滞后路径
panel_fit$networks$cross_lagged  # 仅横滞后路径
panel_fit$edges
```

### 8. psychonetrics 面板模型

相同的宽格式面板数据也可以用于随机截距 CLPM 和 panel GVAR。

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

#### 面板网络平稳性检验

`PanelStationarity()` 检查至少三个波次的随机截距面板模型能否跨波次共享参数。可以传入宽格式面板、长格式面板或已保存的 RI-CLPM 拟合对象。同期结构采用 GGM 参数化时，设置 `model = "ri_clpn"`。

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

结果表记录每一步的判断。滞后效应的跨波次等值约束被拒绝时，搜索停止。后续步骤可根据结果释放相应约束并继续。可通过 `criterion = "Chisq"`、`"AIC"` 或 `"BIC"` 选择比较准则。

### 9. graphicalVAR 密集纵向网络

`LongitudinalNet()` 使用长格式数据，需要个体 ID。`day` 和 `beep` 可选，提供时用于确定日期边界和测量顺序。各后端的处理方式见[数据与时间核验](docs/data-time-validation.md)。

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

### 10. psychonetrics GVAR 密集纵向网络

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

### 11. mlVAR 密集纵向网络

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

#### mlVAR 拟合诊断

`LongitudinalCheck()` 按受试者和测量时点对齐 mlVAR 拟合对象的观测值、预测值与残差。设置 `simulate = TRUE` 可基于拟合模型生成新轨迹。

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

汇总表给出样本内预测误差。`dynamic_stability` 记录个体动态的稳定性，`plot()` 通过 VARcheck 展示轨迹和残差。跨日和缺测造成的断点会保留在时间序列分段中。

### 12. 网络统计功效和样本量规划

`NetworkPower()`（别名 `SampleSize()`）默认使用 `method = "netSimulator"`，
将明确指定的总体偏相关假设矩阵传给 `bootnet::netSimulator()`。
这对应 [Epskamp 与 Fried（2018）第 7.1 节](https://arxiv.org/html/1607.01367v9#S7.SS1)
的事前规划流程：比较不同候选样本量与估计设置下的边恢复和中心性恢复。
原生模拟对象保存在 `$fit`，`summary()` 保留逐条件汇总，`plot()` 调用原生绘图方法。
该分支不自动推荐样本量。

```r
library(quickNet)
set.seed(14)

# 明确指定总体偏相关假设：五节点链式网络。
true_graph <- matrix(0, 5, 5, dimnames = list(paste0("x", 1:5), paste0("x", 1:5)))
true_graph[cbind(1:4, 2:5)] <- 0.30
true_graph <- true_graph + t(true_graph)

# 每个条件重复3次仅演示接口，不能据此作正式研究结论。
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

`sample_sizes` 和 `replications` 分别对应原生参数 `nCases` 和 `nReps`。
`...` 中其他具名参数保留原生含义，例如 `tuning = c(0.25, 0.5)`
用于比较两种 EBIC 设置，不会将其合并或取平均。
数据生成机制应匹配计划使用的测量资料；上例使用五级序数数据，连续数据可用
`bootnet::ggmGenerator(ordinal = FALSE)`。正式研究应增加重复次数，同时检查
灵敏度、特异度、边权重相关以及研究关心的中心性恢复。这些是给定网络假设下的
恢复指标，不是零假设检验的统计功效。

已发表研究或预调查得到的邻接矩阵仍是假设，具有不确定性。
Epskamp 与 Fried 提到，可用 `refit = TRUE` 获取 EBICglasso 的模拟基线，
减轻正则化对边权重的压缩。还应比较多种合理的网络结构和边强度，
不能把估计矩阵当作已知总体真值；文中的 PTSD 示例也不是通用最低样本量规定。

需要自动搜索 GGM 样本量时，使用 `method = "powerly"`：

```r
library(quickNet)
set.seed(88021)

# 明确的总体假设；此代码块不依赖其他示例中的对象。
true_graph <- matrix(0, 5, 5, dimnames = list(paste0("x", 1:5), paste0("x", 1:5)))
true_graph[cbind(1:4, 2:5)] <- 0.30
true_graph <- true_graph + t(true_graph)

# 小规模演示预算，不能据此给出正式研究的样本量建议。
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

Powerly 搜索使恢复指标达到目标值、且达标概率达到指定要求的样本量，
保留原生拟合对象和样本量不确定区间；推荐值依据 bootstrap 中位曲线。
传入 `model_matrix` 时自动推断 `nodes`、`density`；否则需要同时给出这两项，
指定随机生成的假设网络。原生 GGM 生成器默认使用五级序数数据。
每个样本量的重复次数、候选样本量点数和 bootstrap 次数分别由
`replications`、`samples`、`boots` 控制。公共接口不提供 GGM `gamma` 或
序数级数 `levels` 设置：原生默认 gamma = 0.5、五级序数，无法支持的覆盖参数会报错。
Powerly 保留源软件将无定义恢复指标替换为零的规则。

应检查 `powerly_plan$recommendation$algorithm_converged`、
`algorithm_iterations` 和 `recommendation_interval_width`。
曲线达到目标与搜索收敛是两个不同条件；达到迭代上限仍未收敛的推荐值仅是暂定值。
上例只允许一次迭代，正是这种演示限制，正式研究需增加预算。

选定样本量后，应使用新的模拟进行独立验证。下面的代码块可独立运行。
`ValidateNetworkPower()` 调用 `powerly::validate()`，原生验证对象保存在 `$fit`。
省略 `replications` 时继承已安装后端的默认值（powerly 1.10.0 中为 3000）。
`sample = NULL` 在推荐值的中位曲线达标时验证推荐 N；否则应显式指定
`sample` 或扩大搜索范围。显式指定 `sample` 则验证该样本量。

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

# 使用新的随机数流；20次重复仅演示验证流程。
validation <- ValidateNetworkPower(
  powerly_plan, replications = 20, seed = 88022, cores = 1, verbose = FALSE
)
summary(validation$fit)
plot(validation$fit)
quicknet_report(validation)$text
```

以上规划流程针对横断面 GGM 恢复，不提供组间差异、桥中心性、CLPN、
SEM 面板模型或 ESM 时间序列的通用样本量公式；这些问题需要匹配的模拟设计。
数据收集后，可用 `Stability()` 检查边准确性和 case-drop 中心性稳定性，
事前模拟的恢复相关并不是 CS 系数。原生流程与独立验证见
[原生样本量规划说明](docs/native-network-power.md)。

保存对象与运行环境的核验分别见[历史对象核验](docs/legacy-object-validation.md)和
[平台兼容性记录](docs/platform-compatibility-validation.md)。报告依据保存的后端证据
恢复历史设置；重拟合需要足够证据来保留原始估计方法。

### 13. 验证性、潜变量和动态网络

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

### 14. 元分析网络

`MetaNet()` 可基于多个研究的相关/协方差矩阵或多研究原始数据估计 psychonetrics 元分析网络模型。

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

对于多研究密集纵向数据： 此处用源软件参数 `lowertri_randomEffects = "diag"` 将随机效应 Cholesky 非对角元素固定为零，作为这个小型演示的模型设定。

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

## 常用后续分析

### 中心性和桥接中心性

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

### 稳定性分析

横断面网络：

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

纵向网络：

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

### 学术汇报参数

可以使用 `quicknet_report()` 从任意 `quicknet_fit` 对象中提取适合论文或学术汇报的样本信息、估计设置、网络摘要、边摘要、节点指标和模型特异参数。

```r
library(quickNet)
set.seed(20)
n <- 300
shared <- rnorm(n)
data <- as.data.frame(replicate(6, 2 + 0.6 * shared + rnorm(n)))
names(data) <- paste0("x", 1:6)

fit <- quickNet(data, model = "EBICglasso", pie = FALSE)
report <- quicknet_report(fit)

report$sample          # 样本量和节点数
report$estimation      # 估计器和调参信息
report$networks        # 各网络层的密度和边权摘要
report$edges           # 正边、负边和非零边数量
report$nodes           # 节点中心性和预测性
report$model_specific  # 模型特异汇报字段
report$text            # 简短文字摘要
```

### 虚拟扰动与干预模拟

使用 `Perturbation()` 在拟合网络中比较候选靶点。根据数据类型及研究问题选择方法。这些模拟结果可用于形成后续研究的干预假设。

| 研究问题 | 方法 | 主要结果 |
| --- | --- | --- |
| 连续量表上的状态变化、传播阻断与多靶点筛选 | `dosage`、`knockout`、`knockdown`、`edge_block`、`node_block`、`combination`、`sequence`、`symperturb` | 非目标改善、传播损失、组合增量、序列得分和 VPPS |
| 二分类 Ising 网络中的固定阈值偏移 | `ising_threshold` | 节点激活概率变化 |
| 二分类 Ising 网络中的逐节点总分效应 | `NIRA()` 或 `method = "nira"` | 总分效应、靶点排名及其稳定性 |
| EBICglasso 高斯网络的条件均值扰动 | `ggmnira` | 联合或边际 KL 散度、带符号的均值变化和排名 |

#### 连续状态与网络扰动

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

连续干预按 SymPerturb 0.1.0 修订规范实现。算法从 `fit$data` 估计原始均值和加岭正则的协方差。拓扑边阈值与状态协方差分别处理。量表边界默认为 `[0,4]`；这些示例生成无界连续数据，因此设置 `bounds = NULL`。

输入须保留至少 3 名参与者、3 个数值型症状变量，且不含缺失值或无穷值。`symperturb` 和 `sequence` 都需要覆盖全部症状、至少包含两个模块的命名向量 `modules`，以使用相同的评分和候选表。原拟合对象中的字符型／因子型 `groups` 向量也可提供模块映射。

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

状态干预同时更新均值与协方差。敲降参数 `remaining_strength` 表示目标位置／尺度的保留比例，`knockout` 执行单位剂量的状态干预。结果按 `system_benefit`（非目标加权标准化改善）排序；`burden_reduction` 描述观测量纲上的总变化。

组合指标 `incremental_pair_value` 在共同非目标集合上，计算单位剂量联合改善减去较优单靶点改善。边／节点阻断以 `communication_block` 报告有限步传播量的相对损失。序列采用束搜索，优化带折扣的边际获益减去成本。完整参数及返回字段见 `?Perturbation`。

七维 VPPS 包括 efficacy、dose efficiency、breadth、cross-module、communication block、combination value、responsiveness；稳健性单独报告。每次 bootstrap 都重新估计网络、计算效用并在候选集合内标准化和排名。

R 实现不依赖 Python 运行环境。数值回归数据由本地 Python 参考包生成。bootstrap 使用 R 的随机数发生器；跨语言逐值比较时应传入相同的 `bootstrap_indices`（从 1 开始），不能假定相同整数种子产生相同样本。

验证结果：七组参考配置及 Python 包提供的 12 节点示例均在数值容差内一致。示例的七张结果表最大绝对差约为 `6.7e-13`，其中包含 25 次共享索引的 bootstrap。在此前 SymPerturb 专项核验对应的版本中，全包 1,552 项测试断言通过，`R CMD check --no-manual` 为 0 errors、0 warnings、0 notes；这些数字是该次历史核验的记录，并非当前全包测试总数。检验范围、接口说明及复现命令见[算法与验证记录](docs/symperturb-validation.md)。

参考文献：Zhu, Z., Yu, J., Hu, T., Yang, Z., & Wang, J. (2026). *SymPerturb converts symptom-network structure into testable intervention priorities*. arXiv:2607.28673v1；采用修订方法规范及 SymPerturb 0.1.0。

#### Ising 阈值扰动与 NIRA

`ising_threshold` 提供单链 Gibbs 阈值敏感性分析。`NIRA()` 逐节点评估阈值变化所对应的总分效应，并提供精确枚举和蒙特卡洛模拟选项。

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

用 `NIRA()` 或 `Perturbation(method = "nira")` 逐节点评估阈值干预。
默认 `engine = "auto"` 在 `exact_max_nodes = 20` 以内使用 Cui 的精确枚举，
超过上限用 Wang 等的蒙特卡洛流程。以下示例同时对原始受试者做 bootstrap，
考察重新拟合网络后靶点排名如何变化。[Cui（2026）](https://doi.org/10.1177/25152459261495514)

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

打印结果时，会在普通说明句中交代实际 EBIC `gamma`、quickNet 的 Ising 默认值
（0.25）和 Wang 等（2026）的示例值（0.25）。NIRA 结果及
`quicknet_report(nira_result)` 还会在结果文字中说明调节效应统计方式与
Cohen's d 的符号约定，并在末尾列出完整参考文献题录。说明文字和题录
也可通过 `summary(nira_result)$text` 和 `$references` 获取。若需与 Wang 等（2026）表 4
的效应量符号一致，可使用 `-nira_result$interventions$raw_cohen_d`。

示例采用少量重复来演示接口。蒙特卡洛示例为缩短运行时间关闭调节效应检验。
精确模式报告稳态均值与靶点排名。
对探索性 Ising 拟合，设置 `bootstrap_reps` 后每次重抽受试者、重新拟合网络，
再计算方向性效应的百分位区间及排名频率。解读时可同时查看
`stability$valid_reps` 和 `stability$failure_records`。指定
`engine = "literature"` 可运行 IsingSampler 的模拟样本置换和固定网络排名稳定性流程，
指定 `engine = "native"` 可使用 Gibbs 抽样。

若检测到稳定 moderation，默认会阻断 NIRA，因为此时“只改变阈值、所有
边保持固定”的假设缺少支持。设置 `proceed_on_moderation = TRUE` 可在
明确警告下继续。

NIRA 要求完整的横断面 0/1 数据和有意义的总分。效应点估计取决于拟合网络。
GAD-7 数值对照和受试者重抽样结果见[虚拟干预核验](docs/intervention-reliability-validation.md)。

#### EBICglasso 网络的 GGMNIRA

`Perturbation(method = "ggmnira")` 使用 EBICglasso 拟合的精度矩阵，
对节点的条件均值施加指定幅度的偏移，并计算扰动前后分布的 KL 散度。
正负同幅度的剂量具有相同的 KL 散度。结果中的 `node_changes$mean_change`
保留各节点带符号的均值变化。

- `node_joint` 逐一扰动源节点，以全网联合分布的 KL 散度进行排序。
- `cross_marginal` 逐一扰动源构念的节点，计算另一个构念的边际分布 KL 散度。
  每个有序的源构念—目标构念组合分别排名。可在 `config` 中用
  `source_construct` 和 `target_construct` 指定比较方向。
- `construct_joint` 同时扰动同一构念内的节点，以该构念的节点数平方根
  对每节点剂量进行缩放，再计算全网联合分布的 KL 散度。

提供覆盖全部节点的 `modules` 可计算构念相关结果。`config$result_type`
指定用于 `summary()`、绘图和排名的主要结果表。设置 `bootstrap_reps`
后，每次重抽受试者并沿用原设置重新拟合 EBICglasso，从有效重复汇总
靶点的中位排名、第一名频率和进入前 `top_n` 名的频率。不同构念的变量数可以不同，
应在各自的比较集合内解释 KL。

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

示例使用 5 次重拟合来展示字段。查看排名频率、相邻排名的 KL 差异时，
同时核对 `bootstrap$n_successful` 和 `bootstrap$failures`。
可使用 `ggplot2::ggsave()` 保存图，或用 `utils::write.csv()` 导出报告中的单张表。
[Wu、Wang 与 Liu（2026）预印本 v2](https://arxiv.org/abs/2607.00915v2) ·
[数值核验脚本](tools/validate-ggmnira.R)

### 网络比较

#### 横断面网络比较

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

`paired = TRUE` 沿用 `NetworkComparisonTest::NCT`；两组第 i 行必须为同一受试者。
方法适用条件和置换来源保存在 `comparison$info$permutation`，
详细来源及验证见 [配对 NCT 核验](docs/paired-nct-validation.md)。

#### 使用 IVPP 比较纵向网络

`LongitudinalCompare(method = "ivpp")` 比较面板组或个人时间序列的滞后与同期参数。下面模拟两个具有不同横滞后效应的面板组，并在模型比较后进行部分剪枝。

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

结果表列出每项比较对应的受约束模型和无约束模型。比较个人时间序列时，使用 `design = "time_series"`，并用 `idvar` 标识各序列。等值约束施加在原始滞后系数 `beta` 上，PDC 采用另一种尺度。部分剪枝释放的参数用于探索组间差异。

#### 使用 INIT 比较个人网络

`LongitudinalCompare(method = "init")` 比较不同个人时间序列能否共享网络参数。每条序列使用独立的标识，并保留原测量时点。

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

饱和模型默认按 AIC 比较。设置 `control = list(structure = "pruned")` 后，默认在共同边集合上按 BIC 比较。仅比较一个网络层时，可将 `control$target` 设为 `"temporal"` 或 `"contemporaneous"`。

#### 两组密集纵向数据的固定效应比较

实验性接口 `LongitudinalCompare(method = "mnet")` 比较两个已知组的一阶滞后和同期固定效应。独立组按受试者整体置换组别，设置 `control = list(paired = TRUE)` 后则在受试者内交换条件。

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

示例仅用两次置换演示接口。结果表同时保留后端的 `p_native` 和蒙特卡洛修正后的 `p_mc`。计算修正 p 值要求每次置换都得到有效统计量。解读组间差异前，先查看 `status` 和成功置换数。

### 二分类网络的相对温度

`TemperatureNet()` 估计两个独立组的相对 Ising 温度。两组必须采用相同的二分类编码。参照组的逆温度固定为 1，尺度识别至少需要一个两组共享的非零参数。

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

汇总表给出逆温度 `beta` 和温度 `1 / beta`。默认稠密模型约束两组边权相等，各组阈值分别估计。稀疏和部分剪枝结果属于实验性分析，选择后的 p 值和区间留空。

### 高斯网络拟合指标校准

`NetworkFitCalibration()` 按连续高斯网络和指定样本量校准 CFI、TLI、RMSEA 和 SRMR。各指标的阈值在独立模拟样本中验证。可指定拟合模型遗漏的边，检查各指标识别该类误设的频率。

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

小规模模拟用于演示操作流程。阈值、实际特异度和灵敏度取决于所指定的网络、样本量及误设情形。可在 `draws` 中查看逐次拟合及失败记录。

### 网络总分的稳态分布

`NetworkLandscape()` 汇总模型隐含的总分分布。小型 Ising 网络用精确枚举求解，稳定的一阶高斯 VAR 使用个体内稳态分布的解析结果。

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

示例中的两个 Ising 节点相互独立，取值为 1 的概率均为 0.5，因此总分 0、1、2 的概率依次为 0.25、0.50、0.25。`split` 用于划分总分区间。高斯示例中的 `nu` 是截距，函数据此计算稳态均值。

相关方法、比较细节和复现记录见[方法与验证说明](docs/methods-integration.md)。

### 导出图和表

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

## 参考文献

如果在学术工作中使用 `quickNet`，请引用本包，并根据实际使用的模型或辅助函数引用对应方法文献：

- 横断面心理网络估计和可视化：Epskamp, S., Cramer, A. O. J., Waldorp, L. J., Schmittmann, V. D., & Borsboom, D. (2012). `qgraph`: Network visualizations of relationships in psychometric data. *Journal of Statistical Software, 48*(4), 1-18. https://doi.org/10.18637/jss.v048.i04
- 网络估计、准确性和稳定性：Epskamp, S., Borsboom, D., & Fried, E. I. (2018). Estimating psychological networks and their accuracy: A tutorial paper. *Behavior Research Methods, 50*, 195-212. https://doi.org/10.3758/s13428-017-0862-1
- 高斯图模型的 EBIC 模型选择：Foygel, R., & Drton, M. (2010). Extended Bayesian information criteria for Gaussian graphical models. *Advances in Neural Information Processing Systems, 23*. https://proceedings.neurips.cc/paper/2010/hash/072b030ba126b2f4b2374f342be9ed44-Abstract.html
- 面板网络后端使用的正则化广义线性模型：Friedman, J., Hastie, T., & Tibshirani, R. (2010). Regularization paths for generalized linear models via coordinate descent. *Journal of Statistical Software, 33*(1), 1-22. https://doi.org/10.18637/jss.v033.i01
- 二分类 Ising 网络：van Borkulo, C. D., Borsboom, D., Epskamp, S., Blanken, T. F., Boschloo, L., Schoevers, R. A., & Waldorp, L. J. (2014). A new method for constructing networks from binary data. *Scientific Reports, 4*, 5918. https://doi.org/10.1038/srep05918
- 混合图模型：Haslbeck, J. M. B., & Waldorp, L. J. (2020). `mgm`: Estimating time-varying mixed graphical models in high-dimensional data. *Journal of Statistical Software, 93*(8), 1-46. https://doi.org/10.18637/jss.v093.i08
- 横断面和时间序列高斯图模型，包括 graphicalVAR 类模型：Epskamp, S., Waldorp, L. J., Mõttus, R., & Borsboom, D. (2018). The Gaussian graphical model in cross-sectional and time-series data. *Multivariate Behavioral Research, 53*(4), 453-480. https://doi.org/10.1080/00273171.2018.1454823
- 纵向心理病理网络和向量自回归：Bringmann, L. F., Vissers, N., Wichers, M., Geschwind, N., Kuppens, P., Peeters, F., Borsboom, D., & Tuerlinckx, F. (2013). A network approach to psychopathology: New insights into clinical longitudinal data. *PLOS ONE, 8*(4), e60188. https://doi.org/10.1371/journal.pone.0060188
- 事前模拟与正则化偏相关网络：Epskamp, S., & Fried, E. I. (2018). A tutorial on regularized partial correlation networks. *Psychological Methods, 23*(4), 617-634. [https://doi.org/10.1037/met0000167](https://doi.org/10.1037/met0000167)
- 自动化网络样本量规划：Constantin, M. A., Schuurman, N. K., & Vermunt, J. K.（2026 年正式刊出，2023 年在线发表）. A general Monte Carlo method for sample size analysis in the context of network models. *Psychological Methods, 31*(3), 385-405. [https://doi.org/10.1037/met0000555](https://doi.org/10.1037/met0000555)
- 广义网络心理计量和验证性网络模型：Epskamp, S., Rhemtulla, M., & Borsboom, D. (2017). Generalized network psychometrics: Combining network and latent variable models. *Psychometrika, 82*, 904-927. https://doi.org/10.1007/s11336-017-9557-x
- 随机截距横滞后面板模型：Hamaker, E. L., Kuiper, R. M., & Grasman, R. P. P. P. (2015). A critique of the cross-lagged panel model. *Psychological Methods, 20*(1), 102-116. https://doi.org/10.1037/a0038889
- 元分析结构方程模型：Jak, S., & Cheung, M. W.-L. (2020). Meta-analytic structural equation modeling with moderating effects on SEM parameters. *Psychological Methods, 25*(4), 430-455. https://doi.org/10.1037/met0000245
- SEM/CFA 后端：Rosseel, Y. (2012). `lavaan`: An R package for structural equation modeling. *Journal of Statistical Software, 48*(2), 1-36. https://doi.org/10.18637/jss.v048.i02
- 网络模型预测性：Haslbeck, J. M. B., & Waldorp, L. J. (2018). How well do network models predict observations? On the importance of predictability in network models. *Behavior Research Methods, 50*, 853-861. https://doi.org/10.3758/s13428-017-0910-x
- 桥接中心性：Jones, P. J., Ma, R., & McNally, R. J. (2021). Bridge centrality: A network approach to understanding comorbidity. *Multivariate Behavioral Research, 56*(2), 353-367. https://doi.org/10.1080/00273171.2019.1614898
- 网络比较检验：van Borkulo, C. D., van Bork, R., Boschloo, L., Kossakowski, J. J., Tio, P., Schoevers, R. A., Borsboom, D., & Waldorp, L. J. (2023). Comparing network structures on three aspects: A permutation test. *Psychological Methods, 28*(6), 1273-1285. https://doi.org/10.1037/met0000476
- Network Intervention Analysis：Blanken, T. F., van der Zweerde, T., van Straten, A., van Someren, E. J. W., Borsboom, D., & Lancee, J. (2019). Introducing Network Intervention Analysis to investigate sequential, symptom-specific treatment effects: A demonstration in co-occurring insomnia and depression. *Psychotherapy and Psychosomatics, 88*(1), 52-54. https://doi.org/10.1159/000495045
- 基于模拟的干预靶点评估：Lunansky, G., Naberman, J., van Borkulo, C. D., Chen, C., Wang, L., & Borsboom, D. (2022). Intervening on psychopathology networks: Evaluating intervention targets through simulations. *Methods, 204*, 29-37. https://doi.org/10.1016/j.ymeth.2021.11.006
- 单网络 NIRA、moderation prerequisite、置换检验和模拟稳定性：Wang, F., Wu, Y., Wu, Y., & Zhu, T. (2026). Simulation intervention for cross-sectional network models: Based on the R packages NodeIdentifyR and NIRApost. *Advances in Methods and Practices in Psychological Science*. https://doi.org/10.1177/25152459261452944
- Ising NIRA 精确枚举方法见 [Cui（2026）](https://doi.org/10.1177/25152459261495514)。
- GGMNIRA 条件均值扰动见 Wu, Y., Wang, F., & Liu, H. (2026). *GGMNIRA as a Gaussian graphical model extension of the NodeIdentifyR algorithm for projected node importance*. [arXiv:2607.00915v2](https://arxiv.org/abs/2607.00915v2)
- 文献兼容 Ising 模拟引擎：Epskamp, S. (2026). *IsingSampler: Sampling Methods and Distribution Functions for the Ising Model*（R package version 0.5.0）。https://doi.org/10.32614/CRAN.package.IsingSampler
- 中心性解释的谨慎边界：Bringmann, L. F., Elmer, T., Epskamp, S., Krause, R. W., Schoch, D., Wichers, M., Wigman, J. T. W., & Snippe, E. (2019). What do centrality measures measure in psychological networks? *Journal of Abnormal Psychology, 128*(8), 892-903. https://doi.org/10.1037/abn0000446


- 随机截距面板模型的平稳性。Epskamp, S., Park, H., Du, X., Majeed, N. M., & Isvoranu, A.-M. (2026). From RI-CLPM to panelGVAR: Evaluating stationarity in network modeling of panel data. *PsyArXiv preprint*. [DOI](https://doi.org/10.31234/osf.io/f4ypz_v1)
- 纵向 VAR 的拟合诊断。Haslbeck, J. M. B., Jongerling, J., Siepe, B. S., Epskamp, S., & Waldorp, L. J. (2026). Model checking for vector autoregressive models. *PsyArXiv preprint*. [DOI](https://doi.org/10.31234/osf.io/k6uz4_v3)
- 总分筛选后的 Ising 修正。Boot, J., de Ron, J., Haslbeck, J., & Epskamp, S. (2025). Correcting for selection bias after conditioning on a sum score in the Ising model. *Behavior Research Methods, 57*(12), 341. [DOI](https://doi.org/10.3758/s13428-025-02820-1)
- 面板和时间序列网络的 IVPP 比较。Du, X., Urnes Johnson, S., & Epskamp, S. (2026). The invariance partial pruning approach to the network comparison in time-series and panel data. *Psychological Methods, 31*(4), 749–767. [DOI](https://doi.org/10.1037/met0000824)
- 个人网络不变性检验。Hoekstra, R. H. A., Epskamp, S., Nierenberg, A. A., Borsboom, D., & McNally, R. J. (2026). Testing similarity in longitudinal networks: The Individual Network Invariance Test. *Psychological Methods, 31*(5), 844–870. [DOI](https://doi.org/10.1037/met0000638)
- 多层 VAR 网络的组间比较。Haslbeck, J. M. B., Epskamp, S., & Waldorp, L. J. (2025). Testing for group differences in multilevel vector autoregressive models. *Behavior Research Methods, 57*(3), 100. [DOI](https://doi.org/10.3758/s13428-024-02541-x)
- Ising 网络相对温度。Kong, Y., & Epskamp, S. (2026). Estimating network temperature through multi-group Ising modeling. *PsyArXiv preprint*. [DOI](https://doi.org/10.31234/osf.io/deu2p_v1)
- 基于模拟的 GGM 拟合阈值。Du, X., & Epskamp, S. (2026). Dynamical fit index cutoffs for Gaussian graphical models. *PsyArXiv preprint*. [DOI](https://doi.org/10.31234/osf.io/5wj2y_v2)
- 个人网络的稳态景观。Hoekstra, R. H. A., de Ron, J., Epskamp, S., Robinaugh, D. J., & Borsboom, D. (2026). Mapping the dynamics of idiographic network models to the network theory of psychopathology. *Behavior Research Methods, 58*(5), 130. [DOI](https://doi.org/10.3758/s13428-026-03009-w)
- Ising 网络的稳定性景观。Cui, J., Lunansky, G., Lichtwarck-Aschoff, A., Mendoza, N. B., & Hasselman, F. (2026). Quantifying the stability landscapes of psychological networks. *Behavior Research Methods, 58*(3), 68. [DOI](https://doi.org/10.3758/s13428-025-02917-7)

## 版本更新

### 开发版本

- 新增面板平稳性检验和 mlVAR 拟合诊断，以及 IVPP、INIT 和实验性 mnet 固定效应比较。
- 新增 Ising 总分筛选修正、两组相对温度估计、GGM 拟合指标校准和网络总分稳态分布。
- 新增统一的 `quicknet_fit` 对象，用于横断面和纵向网络模型。
- 扩展横断面模型支持，通过一致的 `quickNet()` 接口支持 EBICglasso、相关网络、偏相关网络、Ising、有序分类网络和 MGM。
- 新增纵向网络接口：`PanelNet()` 用于横滞后面板网络，`LongitudinalNet()` 用于 `graphicalVAR` 和 `mlVAR` 模型。
- 新增模型通用的边表、节点表、网络摘要、中心性辅助结果和稳定性汇总。
- `Perturbation()` 实现 SymPerturb 状态干预、邻接边阻断、有符号组合增量、束搜索序列和七维 VPPS，并单独报告稳健性及 bootstrap 结果。
- `NIRA()` 支持调节检验、Ising 阈值精确枚举与蒙特卡洛模拟，以及受试者
  bootstrap、排名稳定性、绘图和报告。
- `Perturbation(method = "ggmnira")` 支持 EBICglasso 节点与构念的条件均值
  扰动、带符号的节点均值变化、KL 排名和受试者 bootstrap。
- 扰动绘图支持排名、剂量响应、节点变化、通信阻断和序列路径。
- 新增 `NetworkPower()` / `SampleSize()`，用于基于模拟的网络样本量规划。
- 新增验证性网络、潜变量网络、SEM 面板网络、mixed VAR 和 time-varying mixed VAR 封装接口。
- 新增 psychonetrics 后端的面板和纵向模型：`PanelNet(model = "ri_clpm")`、`PanelNet(model = "panel_gvar")`、`PanelNet(model = "panel_var")` 和 `LongitudinalNet(model = "psychonetrics_gvar")`。
- 通过 `LatentNet(model = "lvm")`、`"lnm"`、`"rnm"` 和 `"lrnm"` 新增 psychonetrics 潜变量/残差网络模型。
- 通过 `MetaNet(model = "meta_ggm")`、`"meta_cor"` 和 `"meta_gvar"` 新增 psychonetrics 元分析网络模型。
- 扩展 `ConfirmatoryNet()`，新增 psychonetrics 验证性 Ising、相关、协方差和精度矩阵模型。
- 新增模型特异输入格式提醒和主要建模函数的自动输入校验。
- 新增支持模型、稳定性、桥接中心性、网络比较和扰动分析的必要方法参考文献。
- 更新旧辅助函数，使其兼容新的 `quicknet_fit` 对象。
- 添加横断面和纵向网络工作流的 testthat 测试。
- 清理包文档、示例、拼写问题和 R CMD check 问题。
