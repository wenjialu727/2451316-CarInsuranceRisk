# 数据字典

## 数据来源

法国车险 freMTPL2 公开基准（OpenML 41214 `freMTPL2freq`、41215 `freMTPL2sev`），基准出处 Noll, Salzmann & Wüthrich (2020)。

- 全量：678,013 份机动车第三者责任险保单 + 26,639 条已决赔案。
- 建模样本：剔除 Exposure > 1 后按 Region × 报案状态分层抽样，得到 99,979 张保单（`freq_sample.csv`，8.13 MB）+ 3,878 条已决赔案（`claims_sample.csv`，0.45 MB），合计 8.58 MB，满足课程 10 MB 上限。
- 抽样仅用于降低体积；全量审计结果记录在 `data/processed/preprocess_log.txt`。

## 关键口径

`freMTPL2` 的 `ClaimNb` 记录的是「已决赔案数」，而「是否报案」需要从赔付表反推。两者并不等价：

- 全量 34,060 张有报案记录的保单中，9,116 张（26.75%）没有任何已决赔案记录。
- 若用 `ClaimNb > 0` 作为出险标签，会把「报了案但未形成已决赔案」的保单排除在外，导致频率被低估、分类目标偏移。

因此项目采用双口径（详见 ADR-0002）：

- **定价频率**：`paid_claim_n`（已决赔案数），以 `log(Exposure)` 为 offset。
- **分类/EDA**：`claim_occurred`（是否报案，赔付表能匹配到记录即为 1）。
- **金额**：`ClaimAmount_win`（99% 缩尾）用于强度模型；`total_claim`（原始实付）仅用于组合校准与分层评估。
- **body 校准**：缩尾主体赔款 `total_claim_win`，回答“主体强度模型是否校准”。
- **raw 校准**：原始实付 `total_claim`，回答“含大额附加的纯保费是否覆盖尾部”。
- **大额附加**：`load_full = 1.4972`（全样本 raw/win），`load_train = 1.1958`（训练集 raw/win）；测试复算 raw/win 为 2.190，作为压力情景。

## freq_sample.csv（保单级，99,979 行）

| 变量 | 类型 | 含义 |
| --- | --- | --- |
| IDpol | 数值 | 保单编号（与赔案表关联） |
| ClaimNb | 计数 | 已决赔案数，缩尾到 0–4 |
| paid_claim_n | 计数 | 由赔案表聚合的已决赔案数（定价频率目标） |
| paid_occurred | 0/1 | 是否存在已决赔案 |
| claim_occurred | 0/1 | 是否报案（分类目标） |
| Exposure | 数值 | 暴露期（年），0 < Exposure ≤ 1 |
| Area | 分类 | 地区编码 A–F（城乡梯度） |
| VehPower | 有序分类 | 车辆马力档位 4–15 |
| VehAge | 数值 | 车龄（年） |
| DrivAge | 数值 | 驾驶人年龄（18–100） |
| BonusMalus | 数值 | 奖惩系数 50–230（100 为中性） |
| VehBrand | 分类 | 车辆品牌（B1–B14） |
| VehGas | 分类 | 燃油类型 Regular / Diesel |
| Density | 数值 | 居住地人口密度 |
| Region | 分类 | 地区（R11–R94，22 类） |
| log_density | 数值 | log(Density)，缓解右偏 |
| malus | 0/1 | 是否处于惩罚段（BonusMalus > 100） |
| driv_age_group | 分类 | 驾驶人年龄分组（<25 / 25-35 / 35-45 / 45-55 / 55-65 / 65+） |
| veh_age_group | 分类 | 车龄分组（0-2 / 2-5 / 5-8 / 8-12 / 12-20 / 20+） |
| bm_group | 分类 | 奖惩系数分组（<=50 … 150+，9 档） |
| total_claim | 数值 | 保单原始实付赔款总额（元，无赔付为 0），用于 raw 校准与尾部评估 |
| total_claim_win | 数值 | 由赔案表按保单聚合的 99% 缩尾主体赔款（`09_finalize_v2.R` 派生，非原始 CSV 字段），用于 body 校准与强度模型 |

## claims_sample.csv（赔案级，3,878 行）

| 变量 | 类型 | 含义 |
| --- | --- | --- |
| IDpol | 数值 | 保单编号 |
| ClaimAmount | 数值 | 单次已决赔付金额（元，右偏） |
| ClaimAmount_win | 数值 | 99% 分位缩尾后的赔付金额（20,611.67 元封顶） |
| Area / VehPower / … | — | 关联的保单特征（同上） |

## 预处理规则（详见 preprocess_log.txt）

1. 剔除 Exposure > 1 的 1,224 行；剩余 676,789 行。
2. ClaimNb > 4 的 9 行缩尾到 4。
3. 按 Region × 报案状态分层抽样（比例约 0.1478），得到 99,979 张保单；报案率 5.02%，与全量 5.03% 一致。
4. 赔案表按 IDpol 左连接保单特征；195 个赔案 IDpol 不在保单表，按设计丢弃。
5. 赔付金额 99% 缩尾：阈值 20,611.67 元，缩尾 39 条（1.01%）。
6. `total_claim` 保留原始实付金额，供大额赔款与聚合校准使用；强度模型只使用 `ClaimAmount_win`。
