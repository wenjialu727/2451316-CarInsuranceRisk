# AutoInsure: 车险定价与风险分层

同济大学《统计分析与建模》课程期末项目（2026 秋）。

**仓库地址**：<https://github.com/wenjialu727/2451316-CarInsuranceRisk>

基于法国车险公开基准 freMTPL2，构建「赔付频率 × 赔付强度 → 纯保费报价 + 风险分层」的交互式决策支持系统。项目定位为同课程「上海二手房置业决策」的上位替代：领域、模型链路与交互形态均不重合。

## 模型链路

- **频率（计数回归）**：已决赔案数 ÷ 暴露期，Poisson GLM（课程基线）→ 负二项 GLM（处理过离散，扩展）；`offset(log(Exposure))` 统一进入线性预测器。
- **强度（右偏回归）**：单次已决赔付金额，Gamma GLM（课程基线）→ log-normal（对比）。选择规则预先固定为“赔案级 MAE 为主、RMSE 为次，log score 只作尾部诊断”。
- **出险（二分类）**：是否报案，logistic 回归（课程基线）→ complementary log-log + `offset(log(Exposure))`。主模型用 offset 版本做排序，概率输出在 OOF 上做 Platt 校准。
- **纯保费**：期望频率 × 期望强度（主体/缩尾目标），再乘大额赔款附加（原始目标）；Tweedie 同时用缩尾与原始两套目标作对照，不混口径比较。
- **风险分层**：按 OOF 频率分数五分位划分 A–E 五档；纯保费保持连续定价，档位映射为核保动作，不直接乘费率。
- **贝叶斯扩展**：Poisson–Gamma 共轭可信度，对地区效应做部分池化，作为小样本稳定性的改进。

## 数据口径

`freMTPL2` 的 `ClaimNb` 是已决赔案数，而「是否报案」需从赔付表反推。全量 34,060 张报案保单中有 9,116 张（26.8%）没有已决记录。若混用两者，频率会被系统性高估。因此：

- 定价频率使用 `paid_claim_n`（已决赔案数）。
- 分类与 EDA 使用 `claim_occurred`（是否报案）。
- 金额模型使用 99% 缩尾的 `ClaimAmount_win`；聚合校准时另用原始 `total_claim` 估计大额附加。

详见 `docs/adr/ADR-0002`、`docs/data-dictionary.md`。

## 仓库结构

```
data/raw         freMTPL2freq / freMTPL2sev（ARFF，原始下载）
data/processed   分层抽样后的保单与赔案样本（CSV，合计 8.58 MB）
code/            预处理、EDA、建模、评估、贝叶斯、CV 分层脚本
app/             Shiny 交互原型（app.R + R/pricing.R）
results/         模型对象、指标表、预测结果、日志
figures/         EDA、评估与分层图
report/          报告与答辩材料（评估确认后制作）
docs/            ADR、数据字典、术语表、截图
video/           演示视频素材
CONTEXT.md       领域术语表
```

## 数据来源

法国车险 freMTPL2（约 67.8 万保单）：

- OpenML 41214（freMTPL2freq，风险特征 + 已决赔案数）、41215（freMTPL2sev，赔案金额）
- 基准出处：Noll, Salzmann & Wüthrich (2020)

全量 ARFF 约 36.7 MB，超出课程 10 MB 上限；项目按 Region × 报案状态分层抽样至 99,979 张保单（8.13 MB）+ 3,878 条赔案（0.45 MB）。全量只用于抽样代表性检验与口径审计，不随仓库提交。

## 复现

要求 R ≥ 4.6。

```r
install.packages(c("tidyverse","MASS","pROC","shiny","bslib","bsicons","DT","plotly",
                   "rmarkdown","car","corrplot","mgcv","boot","scales","patchwork"))
```

1. `code/01_preprocess.R` — 读 ARFF → 清洗 → 分层抽样 → `data/processed`
2. `code/02_eda.R` — 探索性可视化 → `figures/01-09`
3. `code/03_modeling.R` — 频率/强度/出险/纯保费模型 → `results/models_train.rds`
4. `code/04_validation.R` — 70/30 切分、5 折 CV、bootstrap、稳健性、全样本重拟合 → `results/`
5. `code/05_bayesian.R` — 地区与交叉单元的经验贝叶斯收缩 → `results/bayes_*`
6. `code/06_cv_stratification.R` — 用 OOF 预测重做分层，避免单次切分被极端赔款放大 → `results/tier_table_cv.csv`（旧组合口径，保留作对照）
7. `code/07_ranking_comparison.R` — 比较频率、组合、Tweedie、仅出险概率的 Gini 与 Top10% 捕获 → `results/ranking_comparison.csv`（旧口径，保留作对照）
8. `code/08_model_search.R` — 在训练集上拟合候选模型，统一指标口径，输出 `results/model_search_*.csv`；频率 Gini 以 `paid_claim_n` 为目标，纯保费校准拆 `cal_body` / `cal_raw_trainload` / `cal_raw_full`
9. `code/09_finalize_v2.R` — 固化 v2 结论：body/raw 双校准、曝光加权排序、频率分层、分类 OOF offset、Platt 校准、全样本最终模型 → `results/models_v2.rds` 与 `results/v2_*.csv`
10. `code/10_stability_value.R` — 3 次重复 5 折 CV + 分类 Top-k 复核价值 → `results/v2_repeated_cv*`、`v2_review_*`
11. `code/11_review_value.R` — 复核价值的独立复核脚本（与 10 互为校验）
12. `code/12_make_app_model.R` — 从 `models_v2.rds` 提取 49 KB 轻量模型 `models_app.rds`，供 Shiny 与提交包直接启动
13. `shiny::runApp("app")` — 启动原型系统；`Rscript app/smoke_test.R` — 报价引擎冒烟测试（不启动界面）

`data/raw` 因超过课程 10MB 限制不随仓库提交；按 `docs/data-dictionary.md` 与 README 的数据来源说明重新下载后，从 `01_preprocess.R` 开始即可复现。

## 当前评估结论（v2，2026-12-03）

- **频率**：NB 基线在测试集案件数上的曝光加权 Gini 0.2862，GAM-NB 0.2859，NB 交互 0.2777；复杂化没有带来实质增益，保留可解释的 NB。
- **强度**：Gamma 基线测试 MAE 1,259.7 元、RMSE 2,750.9 元；Gamma 全变量 MAE 1,299.4 元、GAM-Gamma 1,301.6 元、log-normal 1,316.2 元。Gamma 基线在预先固定的 MAE/RMSE 规则下胜出；Pearson dispersion 2.274 仍偏高，推断需 overdispersion 校正。
- **分类**：logistic 基线测试 AUC 0.6055；`cloglog + offset(log(Exposure))` AUC 0.6339，OOF AUC 0.6324 vs 基线 0.5957，Top5 精确率 12.7% vs 10.5%。offset 是唯一实质增益；原始概率校准斜率仅 0.469，经 OOF Platt 校准后斜率 1.007、Brier 0.04713，AUC 不变。
- **纯保费**：组合 NB×Gamma 测试原始目标 Gini 0.4689（保单等权）/0.4659（曝光加权），曝光加权 Top10 捕获 48.9%；Tweedie 缩尾目标 0.4535/0.4346，Tweedie 原始 0.4410/0.4049。Tweedie `p` 在 1.2–1.8 网格扫描，最优 p=1.2 的曝光加权 Gini 0.4419，仍低于组合，故不替换主模型。
- **OOF 排序**：组合纯保费 0.2975（保单等权）/0.2810（曝光加权）；频率分数对主体赔款 0.2804，对案件数 0.2526；Tweedie 原始 0.2837/0.2181。Tweedie 的保单等权 Gini 被明显抬高，主表必须同时给两套权重。
- **主体校准**：OOF 组合主体赔款十分位总量比 1.006；测试集第 10 档预测 354.6 元、实际 342.8 元，比 0.967。主体强度模型不是主要问题。
- **尾部校准**：测试集原始/缩尾赔款比 2.190；全样本附加 1.497 下原始覆盖 0.670，训练集附加 1.196 下仅 0.535。再乘 1.35 保费附加，全样本附加覆盖 0.904，仍不足；这是压力情景，不应包装成“已充足”。
- **频率分层**：OOF A 84.0 / B 108.9 / C 137.8 / D 160.8 / E 489.1 元/保单年，E/A 5.82，E 档占赔付 44.4%；测试集 A 75.5 / B 78.6 / C 106.2 / D 361.5 / E 904.5，E/A 11.99，E 档占 53.7%。频率分层严格单调，优于旧组合分层的 D<C。
- **档位规则**：A 标准承保/续保折扣，B 标准，C 常规核保，D 加强核保并考虑免赔额，E 人工复核或高加载；档位只做核保动作与沟通，不直接乘纯保费。纯保费保持连续，避免用五档粗分替代定价。
- **旧口径对照**：单次 70/30 组合 Gini 0.469 受测试集单笔极端赔款影响，bootstrap 区间 [0.199, 0.651]，只作对照；旧组合分层 OOF D<C 的非单调问题已由频率分层替代。

## 团队

闻家陆（2451316）。过程管理证据：git 提交历史、架构决策记录（`docs/adr/`）、AI 协作工作流日志。

## 许可

代码、图与文档：Apache License 2.0。数据：freMTPL2 公开基准，出处见 NOTICE。
