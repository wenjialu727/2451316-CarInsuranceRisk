# -*- coding: utf-8 -*-
"""
build_report.py
生成《车险定价与风险分层》课程项目报告 DOCX 与 PDF。
数据源：results/v2_*.csv、figures/、docs/screenshots/。
运行：python report/build_report.py
"""
from __future__ import annotations

import csv
import os
import statistics
from pathlib import Path

from docx import Document
from docx.enum.section import WD_SECTION
from docx.enum.table import WD_TABLE_ALIGNMENT
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.oxml import OxmlElement
from docx.oxml.ns import qn
from docx.shared import Cm, Inches, Pt, RGBColor
from PIL import Image as PILImage

from reportlab.lib import colors
from reportlab.lib.enums import TA_CENTER, TA_JUSTIFY, TA_LEFT
from reportlab.lib.pagesizes import A4
from reportlab.lib.styles import ParagraphStyle
from reportlab.lib.units import cm
from reportlab.pdfbase import pdfmetrics
from reportlab.pdfbase.cidfonts import UnicodeCIDFont
from reportlab.platypus import (
    BaseDocTemplate, Frame, Image, KeepTogether, NextPageTemplate, PageBreak, PageTemplate,
    Paragraph, Spacer, Table, TableStyle,
)

ROOT = Path(__file__).resolve().parents[1]
RES = ROOT / "results"
FIG = ROOT / "figures"
SHOT = ROOT / "docs" / "screenshots"
OUT_DOCX = ROOT / "report" / "2451316-车险定价与风险分层-项目报告.docx"
OUT_PDF = ROOT / "report" / "2451316-车险定价与风险分层-项目报告.pdf"
REPO = "https://github.com/wenjialu727/2451316-CarInsuranceRisk"


def read_csv(name: str):
    path = RES / name
    if not path.exists():
        return []
    with path.open("r", encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f))


def fnum(x, nd=3):
    try:
        return f"{float(x):,.{nd}f}"
    except Exception:
        return str(x)


def pct(x, nd=1):
    try:
        return f"{float(x) * 100:.{nd}f}%"
    except Exception:
        return str(x)


def money(x, nd=0):
    try:
        return f"{float(x):,.{nd}f}"
    except Exception:
        return str(x)


def get(d, key, default=""):
    return d.get(key, default) if d else default


# ---------------- 读取关键结果 ----------------
body_cal = read_csv("v2_calibration_body.csv")
raw_cal = read_csv("v2_calibration_raw.csv")
tiers = read_csv("v2_tier_frequency.csv")
cls_test = read_csv("v2_classification_test.csv")
cls_cv = read_csv("v2_classification_cv.csv")
reps = read_csv("v2_repeated_cv_summary.csv")
folds = read_csv("v2_repeated_cv.csv")
review = read_csv("v2_review_value.csv")
break_even = read_csv("v2_review_break_even.csv")
tail = read_csv("v2_tail.csv")

tier_oof = {r["tier"]: r for r in tiers if r.get("set") == "OOF"}
tier_test = {r["tier"]: r for r in tiers if r.get("set") == "Test"}

# 重复 CV 统计
rep_stats = {}
for col in ["gini_body", "gini_body_expo", "gini_raw", "gini_raw_expo"]:
    vals = [float(r[col]) for r in reps if r.get(col) not in (None, "", "NA")]
    if vals:
        rep_stats[col] = (statistics.mean(vals), statistics.pstdev(vals), min(vals), max(vals))

# 分类测试行
ct = {r["model"]: r for r in cls_test}
cv = {r["model"]: r for r in cls_cv}

# 复核价值
rv = {r["set"]: r for r in review}
be = {r["scenario"]: r for r in break_even}

# 尾部 load
load_full = get(next((r for r in tail if r["item"] == "load_full"), {}), "value", "1.4972")
load_train = get(next((r for r in tail if r["item"] == "load_train"), {}), "value", "1.1958")

# ---------------- 内容块 ----------------
B = []


def h1(t):
    B.append(("h1", t))


def h2(t):
    B.append(("h2", t))


def h3(t):
    B.append(("h3", t))


def p(t):
    B.append(("p", t))


def small(t):
    B.append(("small", t))


def bullet(t):
    B.append(("bullet", t))


def numbered(items):
    for i, t in enumerate(items, 1):
        B.append(("num", (f"{i}.", t)))


def table(header, rows, widths=None, caption=None, font_size=8.4):
    if widths:
        s = sum(widths)
        widths = [w * 16.2 / s for w in widths]
    B.append(("table", {"header": header, "rows": rows, "widths": widths,
                        "caption": caption, "font_size": font_size}))


def image(name, caption=None, width_cm=15.8):
    B.append(("image", {"name": name, "caption": caption, "width_cm": width_cm}))


def pagebreak():
    B.append(("pagebreak", ""))


def spacer(h=6):
    B.append(("spacer", h))


# 封面与摘要
p("《统计分析与建模》课程期末项目报告")
p("车险定价与风险分层")
p("基于 freMTPL2 的频率—强度分解、OOF 评估与核保动作设计")
p("闻家陆  2451316")
p("同济大学 软件学院  网络软件与智能方向")
p("2026 年 12 月")
p(f"开源仓库：{REPO}")
pagebreak()

h1("摘要")
p("车险定价的核心不是把一个小概率事件“预测得更准”，而是在保单层面同时回答三个问题：这张保单一年内出险几次、每次出险平均赔多少、极端大额赔款由谁承担。前两个问题决定纯保费，第三个问题决定资本、再保与核保边界。很多课程项目只做单一时点的 Gini，或把“报案”和“已决赔案”混成一个频率变量，结果在业务上无法解释。本项目以法国车险公开基准 freMTPL2 为数据源，建立“频率 × 强度 → 纯保费 → 风险分层 → 核保动作”的完整链路，并把口径审计、样本外评估、尾部压力测试和交互原型放在同等重要的位置。")
p("数据侧，全量 678,013 张保单、26,639 条赔案，按 Region 与报案状态分层抽样为 99,979 张保单（8.58 MB，含赔案表），训练/测试按 70/30 切分。口径侧，发现 34,060 张报案保单中有 9,116 张（26.8%）没有已决记录，因此定价频率用 `paid_claim_n`，分类用 `claim_occurred`，金额用 99% 缩尾的 `ClaimAmount_win`，聚合校准时另用原始赔款。这个区分是后续所有结论的前提。")
p("模型侧，频率以负二项 GLM 为主，强度以 Gamma GLM 为主，出险分类用 complementary log-log 加曝光 offset，纯保费同时保留“期望频率 × 期望强度”的复合模型与 Tweedie 对照。评估侧不只看一次 70/30 的测试集，还用 5 折 OOF、3 次重复 5 折、曝光加权 Gini、十分位校准和 tail stress 交叉检查。结果上，主体赔款 OOF 校准比 1.006，测试第 10 档 0.967；组合纯保费测试原始目标 Gini 0.4689（保单等权）/0.4659（曝光加权），但 OOF 只有 0.2975/0.2810，说明单次测试的高 Gini 不能当成稳定结论；原始赔款覆盖在全样本附加下 0.670，再乘 1.35 为 0.904，尾部仍未完全解决。频率五档在 OOF 上严格单调，E/A 实际赔款比 5.82，E 档占赔付 44.4%。分类 AUC 从 0.6055 提升到 0.6344，Top5 精确率 12.6%，但绝对区分度仍有限。")
p("项目最终交付一个可复现的 R 分析链路与一个 Shiny 报价/分层原型。报告不把模型包装成“上线级定价系统”，而是明确它在课程与原型层面的价值：把数据口径、模型比较、业务动作和失败边界放在同一张桌子上。")
p("关键词：车险定价；频率—强度分解；负二项回归；Gamma GLM；OOF 评估；风险分层；尾部风险")

h1("1 项目概述与问题定义")
h2("1.1 背景")
p("车险是典型的“低频、高损、强监管”业务。一张保单在一年内可能不出险，也可能出多次险；一次出险可能只赔几百元，也可能造成数万元的大额赔款。定价部门如果只看“平均保费”，会把高风险保单补贴给低风险保单；如果只看“出险概率”，又会忽略单次赔款的厚尾。更麻烦的是，数据里的“报案”“已决赔案”“赔款金额”并不是同一个口径：报案不等于已决，已决不等于最终赔款。")
p("本项目选择 freMTPL2 作为公开基准，原因有三点：第一，它包含保单风险特征、曝光期和赔案数量，适合做频率建模；第二，赔案表提供逐笔金额，适合做强度建模；第三，数据规模足够大，可以讨论抽样、切分和尾部，而不是只在一张小表上跑回归。项目不追求“排行榜上的最高 Gini”，而是追求一条能被审查、能被复现、能被业务人员看懂的链路。")
h2("1.2 研究问题")
p("项目围绕四个问题展开：")
numbered([
    "频率问题：在控制曝光期和风险特征后，哪些因素显著影响已决赔案频率？负二项是否比 Poisson 更适合处理过离散？",
    "强度问题：单次已决赔款的右偏分布，Gamma 与 log-normal 哪一个在预先固定的 MAE/RMSE 规则下更稳？",
    "纯保费问题：频率×强度的复合模型与 Tweedie 单模型，在主体赔款和原始赔款两个目标上分别表现如何？单次测试的高 Gini 是否可复现？",
    "应用问题：能否把模型输出转成可解释的风险档位和核保动作，同时不把五档粗分当成正式费率？",
])
h2("1.3 项目目标与边界")
p("项目目标是交付一个“可审计的原型”，包括：可复现的数据处理与建模脚本、OOF/测试集评估表、尾部压力测试、频率分层表、Shiny 交互界面和课程报告。边界也需要说清楚：本项目不包含真实保险公司的承保、核保、再保和资本计算，不包含费用、税费、佣金和监管附加；所有报价都是纯保费口径的演示，不是可售费率。")
p("项目定位为同课程“上海二手房置业决策”的上位替代：领域从房产换成车险，方法从单模型预测换成频率—强度分解与风险分层，交互从静态图表换成可操作的报价原型。两者不共享数据、不共享结论，只在“用统计模型支持决策”这一课程目标上一致。")

h1("2 数据来源与处理")
h2("2.1 数据来源与规模")
p("数据来自 OpenML 的 freMTPL2 频率表（41214）与赔案表（41215），基准出处为 Noll、Salzmann 与 Wüthrich 的法国机动车第三者责任险案例。频率表以保单为行，包含 Exposure、ClaimNb、Area、VehPower、VehAge、DrivAge、BonusMalus、VehBrand、VehGas、Region、Density 等字段；赔案表以赔案为行，包含 IDpol 与 ClaimAmount。")
table(
    ["项目", "全量", "本项目样本"],
    [
        ["保单数", "678,013", "99,979"],
        ["赔案数", "26,639", "3,878"],
        ["报案保单数", "34,060", "—"],
        ["无已决记录的报案保单", "9,116（26.8%）", "—"],
        ["剔除 Exposure>1 后", "676,789", "—"],
        ["训练/测试", "—", "69,983 / 29,996"],
        ["总曝光（保单年）", "—", f"{fnum(52814.6, 1)}"],
        ["数据体积", "原始 ARFF 约 36.7 MB", "CSV 合计 8.58 MB"],
    ],
    widths=[4.2, 5.2, 6.2],
    caption="表 1  数据规模与样本对照",
)
p("课程要求提交数据不超过 10 MB，因此仓库只保留分层抽样后的保单表与赔案表（8.13 MB + 0.45 MB）。原始 ARFF 不入库，只保留下载说明与校验信息；全量数据用于抽样代表性检验和口径审计，不参与最终模型拟合。")
h2("2.2 口径审计：三个变量不能混用")
p("这是本项目最重要的数据工作。`ClaimNb` 表示已决赔案数，不是“是否报案”；`claim_occurred` 表示保单是否至少有一次报案；赔案表中的 `ClaimAmount` 是逐笔已决金额。三者的关系是：报案是入口，已决是结果，金额是结果的大小。全量 34,060 张报案保单中，有 9,116 张在赔案表中没有已决记录，占 26.8%。如果直接把 `ClaimNb > 0` 当成“出险”，频率会被系统性高估；如果用“是否报案”去训练金额模型，又会把零赔款样本混进强度样本。")
table(
    ["变量", "含义", "本项目用途", "不能怎么用"],
    [
        ["ClaimNb", "已决赔案数", "频率模型的因变量", "不能当成是否报案"],
        ["claim_occurred", "是否至少报案一次", "分类模型与 EDA", "不能直接当赔案数"],
        ["ClaimAmount_win", "99% 缩尾后的单笔已决赔款", "强度模型与主体纯保费", "不能与原始赔款混算覆盖率"],
        ["total_claim", "保单层面原始赔款合计", "尾部/聚合校准", "不能替代逐笔强度"],
    ],
    widths=[3.2, 5.4, 5.6, 5.0],
    caption="表 2  核心变量的口径与用途",
)
p("金额侧使用 99% 分位缩尾，分位点为 20,611.67 元，共缩尾 39 条（1.01%）。缩尾前单笔均值 2,469.5 元，缩尾后 1,649.4 元；全样本原始/缩尾比为 1.4972，训练集为 1.1958，测试集为 2.1902。这个比值不是“模型参数”，而是尾部压力的直接证据：测试集的大额赔款明显更重，任何用训练集比例去外推测试集的做法都会低估。")
h2("2.3 抽样、切分与防泄漏")
p("抽样按 Region × 报案状态分层，保证每个区域、每种报案状态在样本中都有代表；训练/测试按 70/30 分层切分，保证两边的报案与已决结构接近。所有模型只在训练集拟合，测试集只在最终评估时使用；OOF 预测通过 5 折交叉验证生成，折内模型不接触验证折。赔案表按 IDpol 与保单表连接，避免把赔案随机拆到不同保单折导致泄漏。")
p("需要说明的是，分层抽样会改变样本的绝对规模，但不改变“保单—赔案”的链接关系。报告中的测试集指标是这一抽样样本上的样本外指标，不是全量 67.8 万保单的总体指标；它的价值在于比较模型与口径，而不是给出一张全国费率表。")
h2("2.4 变量与预处理")
p("连续变量保留 Exposure、VehAge、DrivAge、BonusMalus、Density、VehPower；类别变量保留 Area、VehBrand、VehGas、Region。为降低非线性与稀疏单元的影响，建模时将车龄、驾龄、奖惩系数分组：车龄按 0–2、2–5、5–8、8–12、12–20、20+ 年分组；驾龄按 <25、25–35、35–45、45–55、55–65、65+ 分组；奖惩系数按 ≤50、50–60、…、150+ 分组。Density 取对数，Exposure 以 offset(log(Exposure)) 进入频率与分类模型。")
p("预处理的原则是“先固定规则，再看结果”：缩尾比例、分组边界、模型选择指标都在看测试集之前写进脚本；否则很容易根据测试集反复调参，把样本外评估变成另一种训练。")

h1("3 探索性分析")
h2("3.1 赔款结构：零膨胀与右偏同时存在")
p("赔案数的高度零膨胀是第一个事实：大多数保单一年内没有已决赔案，少数保单贡献了大部分赔款。这个结构决定了频率模型不能用普通最小二乘，也决定了“准确率”不是合适的评估指标；对不平衡事件，AUC、PR、Top-k 捕获和校准更合适。金额侧则是典型右偏分布：大量小额赔款集中在低均值区间，少量大额赔款把均值拉高，且尾部的极端值在测试集里更突出。")
image("01_claim_count_dist.png", "图 1  已决赔案数的零膨胀结构（样本）", 14.6)
p("图 1 的直观含义是：频率模型要解释“为什么大多数是 0”，而不是只拟合非零部分。负二项通过额外离散参数处理这种过度集中；Poisson 在方差等于均值时更简洁，但在过离散数据上会低估不确定性。后面的 AIC 与 Pearson χ²/df 也支持这一点。")
h2("3.2 关键风险因子：奖惩系数最强，年轻驾龄不是“越高越危险”")
p("探索性分析重点看 Area、驾龄、车龄、奖惩系数和燃油/功率。最稳定的信号是 BonusMalus：奖惩系数越高，已决赔案频率越高，且在高档位呈明显加速。驾龄的原始曲线容易让人做出“年轻司机更危险”的判断，但在控制曝光、奖惩系数、区域和车辆特征后，25–35 岁组的频率系数反而低于 <25 岁组（IRR 0.717，95% CI 0.597–0.862）。这不是“年轻更安全”的因果结论，而是样本结构、保单组合与变量控制后的条件关联，报告不把它写成核保歧视规则。")
image("06_freq_by_bonusmalus.png", "图 2  奖惩系数与已决赔案频率的关系", 14.6)
p("区域与车辆功率的单因子差异存在，但多数系数在多元模型中置信区间跨 1。这说明“单看某个区域或某个功率段”容易把组合效应误读成独立风险因子；真正稳定的分层信号来自频率分数，而不是某一个类别变量的边际均值。")
h2("3.3 对建模的启示")
bullet("频率与强度必须分开建模：零膨胀与右偏是两个不同的问题，用一个 Tweedie 不能替代对两者的诊断。")
bullet("金额要缩尾与原始两套口径并行：缩尾让主体估计稳定，原始目标暴露尾部；两者不能混在一起比较。")
bullet("评估要同时看排序、校准与尾部：Gini 高不代表赔付总量准，校准好也不代表极端保单被识别。")
bullet("业务动作要跟风险档位绑定：模型输出如果没有核保动作，就只是图表，不是决策支持。")

h1("4 方法体系")
h2("4.1 频率模型：Poisson 基线到负二项")
p("频率模型以 `paid_claim_n` 为因变量，`offset(log(Exposure))` 把 exposure 从“赔案数”转成“单位曝光的发生率”。Poisson GLM 是课程基线，优点是系数可解释、预测稳定；缺点是要求条件均值等于条件方差。车险赔案数通常过离散，因此引入负二项 GLM，用额外参数 θ 吸收未观测异质性。模型比较不只看 AIC，还看测试集偏差、Pearson χ²/df 和曝光加权 Gini。")
p("负二项的线性预测器为 log(λ_i) = x_i′β + log(Exposure_i)，λ_i 是单位曝光期望赔案数。系数取指数后是发生率比（IRR），解释时保持“在其他变量不变”的条件。树模型与 GAM 作为对照，但主模型优先可解释性与稳定性；如果复杂模型没有实质增益，就不为了“看起来先进”而保留。")
h2("4.2 强度模型：Gamma 与 log-normal 的预先规则")
p("强度模型以逐笔已决赔款 `ClaimAmount_win` 为因变量，只用赔案表拟合。Gamma 与 log-normal 都适合右偏金额，但两者的尾部行为不同。项目在评估前固定选择规则：以赔案级 MAE 为主、RMSE 为次，log score 只作尾部诊断；不根据测试集结果反复切换主指标。这个规则是为了避免“先看结果再选指标”的常见问题。")
p("Gamma 的 Pearson dispersion 为 2.2744，说明即使使用 Gamma 家族，残差仍有一定过度离散；因此系数推断使用稳健标准误，报告不把单个系数的显著性当成强因果证据。强度模型的用途是给出“条件均值”，不是预测每一笔赔款的精确金额。")
h2("4.3 出险分类：cloglog 加曝光 offset")
p("分类模型以 `claim_occurred` 为因变量，回答“这张保单是否至少报案一次”。基线是 logistic 回归；扩展是 complementary log-log（cloglog）链接加 `offset(log(Exposure))`。cloglog 对“稀有事件”更自然，offset 则把“观察时间更长所以更容易看到事件”这件事显式建模。分类模型不做定价，只用于核保排序与复核优先级。")
p("概率校准在 OOF 上完成：先用 5 折 OOF 得到线性预测器，再用 Platt 校准（logistic 校准）拟合斜率与截距，最后把校准器应用到测试集。校准不改变 AUC，但会改变 Brier、校准斜率与阈值选择；对“要不要复核”这类成本决策，校准比排序更重要。")
h2("4.4 纯保费：复合模型与 Tweedie 对照")
p("纯保费的主模型是复合模型：纯保费 = 期望频率 × 期望强度。频率来自负二项，强度来自 Gamma；两者相乘得到每张保单的期望主体赔款。另用 Tweedie GLM 直接对保单层面的赔款建模，作为单模型对照。Tweedie 的优点是“一个模型同时处理零与正金额”，缺点是零质量与金额分布的形状被一个参数 p 绑在一起，解释和诊断不如复合模型直观。")
p("复合模型保留两套目标：body（99% 缩尾）用于主体定价与分档；raw（原始赔款）用于尾部压力与聚合校准。body 与 raw 不混在一起比较：body 的 Gini 回答“主体排序”，raw 的 Gini 回答“极端赔款是否被排序捕捉”，两者回答不同问题。全样本附加 load=1.4972，训练集附加 load=1.1958；这两个 load 不是“最优参数”，而是把原始/缩尾比显式带入敏感性分析。")
h2("4.5 评估：OOF、曝光加权与校准")
p("评估分三层：第一层是排序，用 Gini、Lorenz 曲线和 Top10% 捕获；第二层是校准，用十分位预测/实际比、总量比、校准斜率；第三层是尾部，用原始/缩尾比、tail stress 和分档损失占比。排序指标同时给保单等权与曝光加权两套，因为“每张保单一样重要”和“每个保单年一样重要”是两种业务问题，不能只报一个好看的数。")
p("OOF 的作用是降低单次切分的偶然性：每张保单的预测都来自没有见过它的模型，最后把 OOF 预测拼成完整样本，再算 Gini/校准/分层。测试集仍然保留，用于最终“最后一次 unseen”检查；但如果 OOF 与测试集结论冲突，报告优先相信 OOF 的方向，并把测试集差异解释为尾部或样本波动。")
h2("4.6 风险分层与核保动作")
p("分层不使用纯保费的绝对值，而使用 OOF 频率分数的五分位。原因是：频率分数更稳定、更可解释，且不会被单笔大额赔款主导；纯保费保持连续定价，档位只负责“动作”。A 档标准承保、可给续保折扣；B 档标准承保；C 档常规核保；D 档加强核保并考虑免赔额；E 档人工复核或高加载。档位不是费率乘数，避免把五档粗分替代精算定价。")
p("这个设计的业务含义是：模型输出两个东西——一个连续的纯保费，一个离散的动作。前者用于报价，后者用于流程；两者分开，才不会出现“E 档一律加价 3 倍”这种既粗糙又容易引发监管/公平性问题的规则。")

h1("5 建模结果")
h2("5.1 频率：负二项稳，复杂化无实质增益")
p("频率模型的测试集结果如下：NB 在案件数上的曝光加权 Gini 为 0.2862，Poisson 为 0.2868，GAM-NB 为 0.2859，NB 交互为 0.2777。四个候选的差距很小，GAM 与交互没有带来可用增益。NB 的 Pearson χ²/df 为 1.769（Poisson 基线），NB 的 θ=1.116、AIC=22,184.7，优于 Poisson 的 AIC=22,241.4；测试偏差 7,294.552 vs 7,294.848，差距同样很小。")
table(
    ["模型", "测试曝光加权 Gini", "AIC/偏差", "结论"],
    [
        ["Poisson 基线", "0.2868", "AIC 22,241.4；χ²/df 1.769", "课程基线，保留对照"],
        ["负二项 NB", "0.2862", "AIC 22,184.7；θ 1.116", "主模型，处理过离散"],
        ["GAM-NB", "0.2859", "—", "无实质增益，不保留"],
        ["NB 交互", "0.2777", "—", "过拟合风险，不保留"],
    ],
    widths=[4.0, 4.6, 5.4, 5.2],
    caption="表 3  频率模型比较",
)
p("NB 的 OOF 曝光加权 Gini 为 0.2526，低于测试集的 0.2862；这是正常的：OOF 把五折的“难样本”都算进来，测试集只是一次切分。报告把 OOF 作为主口径，测试集作为对照。频率对主体赔款的 OOF Gini 为 0.2804，Top10 捕获 27.05%；这说明频率分数不仅能排序案件数，也能在一定程度上排序赔款，但不如组合纯保费。")
h2("5.2 强度：Gamma 基线在 MAE 规则下胜出")
p("强度模型的测试集结果：Gamma 基线的 MAE 为 1,259.7 元、RMSE 2,750.9 元；Gamma 全变量 MAE 1,299.4 元；GAM-Gamma 1,301.6 元；log-normal 1,316.2 元、RMSE 2,752.0 元、log score −8.3652。Gamma 基线的 log score 为 −8.6025，虽然略差于 log-normal，但按预先固定的 MAE 主规则，Gamma 基线胜出。")
table(
    ["模型", "测试 MAE（元）", "测试 RMSE（元）", "log score", "结论"],
    [
        ["Gamma 基线", "1,259.7", "2,750.9", "−8.6025", "主模型"],
        ["Gamma 全变量", "1,299.4", "—", "—", "无增益"],
        ["GAM-Gamma", "1,301.6", "—", "—", "无增益"],
        ["log-normal", "1,316.2", "2,752.0", "−8.3652", "尾部诊断对照"],
    ],
    widths=[4.2, 4.2, 4.4, 3.6, 3.0],
    caption="表 4  强度模型比较",
)
p("Gamma 的 Pearson dispersion 2.2744，说明残差仍有过度离散。这个结果不应该被解读为“Gamma 模型错了”，而应该被解读为“单次赔款的异质性很大，条件均值模型只能解释一部分”。因此报告不把强度模型的系数当成精确的精算因子，只把它作为纯保费的一个乘数。")
h2("5.3 分类：offset 是唯一实质增益，校准改善概率")
p("分类模型的测试集 AUC：logistic 基线 0.6055；logit + offset 0.6344；cloglog + offset 0.6339；cloglog + Platt 0.6339。offset 把 AUC 提高约 0.029，是唯一实质增益；cloglog 与 logit 的差异很小。Brier 从 0.04729 降到 0.04713，校准斜率从 0.4774 提到 1.0071，说明 Platt 校准解决了“概率整体偏小”的问题，但没有改变排序。")
table(
    ["模型", "AUC", "Brier", "校准斜率", "Top5 精确率", "Top10 召回"],
    [
        ["logit 基线", "0.6055", "0.04729", "0.9759", "10.2%", "17.8%"],
        ["logit + offset", "0.6344", "0.04728", "0.4774", "12.6%", "21.2%"],
        ["cloglog + offset", "0.6339", "0.04729", "0.4685", "12.5%", "21.5%"],
        ["cloglog + Platt", "0.6339", "0.04713", "1.0071", "12.5%", "21.5%"],
    ],
    widths=[4.4, 3.0, 3.2, 3.4, 3.4, 3.6],
    caption="表 5  分类模型测试集表现",
    font_size=7.8,
)
p("OOF 上，logit 基线 AUC 0.5957，offset 版本 0.6328/0.6324；Top5 精确率从 10.48% 提到 12.76%/12.72%，Top10 召回从 18.70% 提到 21.58%/21.48%。OOF 与测试集方向一致：offset 有增益，校准不改变 AUC。AUC 0.63 的绝对区分度只能算“弱到中等”，因此分类模型适合做“复核优先级”，不适合单独决定拒保或大幅加费。")
h2("5.4 纯保费：单次测试的高 Gini 与 OOF 的落差")
p("组合 NB×Gamma 在测试集原始目标上的 Gini 为 0.4689（保单等权）/0.4659（曝光加权），Top10 捕获 47.4%/48.9%；Tweedie 缩尾为 0.4535/0.4346，Tweedie 原始为 0.4410/0.4049。单看测试集，组合模型明显更好；但 OOF 上组合只有 0.2975/0.2810，Tweedie 原始 0.2837/0.2181。这个落差是本项目最重要的“反直觉”结果：测试集的高 Gini 很大程度上来自少数极端赔款，而不是模型稳定地区分了风险。")
table(
    ["模型/目标", "测试 Gini（等权）", "测试 Gini（曝光加权）", "OOF Gini（等权）", "OOF Gini（曝光加权）"],
    [
        ["组合·主体", "0.2457", "0.3159", "0.2225", "0.2654"],
        ["组合·原始（训练 load）", "0.4689", "0.4659", "0.2975", "0.2810"],
        ["Tweedie·缩尾", "0.4535", "0.4346", "—", "—"],
        ["Tweedie·原始", "0.4410", "0.4049", "0.2837", "0.2181"],
    ],
    widths=[5.2, 3.8, 4.0, 3.8, 3.8],
    caption="表 6  纯保费排序：测试集与 OOF 对照",
    font_size=8.0,
)
p("Tweedie 的 p 网格从 1.2 到 1.8，最优 p=1.2 的曝光加权 Gini 0.4419，仍低于组合的 0.4659。这个结果支持“复合模型更适合做主模型”：不是因为它更复杂，而是因为它把频率与强度分开，诊断更清楚，且在本数据上排序更好。")
image("10_lorenz.png", "图 3  Lorenz 曲线：组合纯保费对主体赔款的排序", 13.8)
p("Lorenz 曲线的形状说明模型在低风险段接近对角线，在高风险段才拉开；这正是车险的典型形态——大部分保单的赔款差异不大，少数高风险保单贡献了大部分损失。Gini 0.2–0.3 在这个领域不算低，但也不能把 0.47 的单次测试值当成常态。")
h2("5.5 校准：主体可以，尾部不行")
p("主体赔款的 OOF 十分位总量比为 1.006，测试集第 10 档预测 354.6 元、实际 342.8 元，比 0.967；这说明主体强度模型与频率模型的组合在“总盘子”上是校准的。分档看，OOF 十分位比在 0.899–1.200 之间波动，第 10 档损失占比 23.2%；没有出现系统性高估或低估。")
p("原始赔款的校准则明显更差。OOF 全样本附加的总量比为 1.006，但第 10 档比为 1.456，说明极端档的波动很大；测试集全样本附加覆盖 0.670，训练集附加覆盖 0.535，测试第 10 档预测 530.8 元、实际 1,661.9 元，比 0.319。再乘 1.35 的保费附加，覆盖变为 0.904（全样本附加）/0.722（训练集附加），仍不足。这个结果不是“模型失败”，而是“尾部不能靠一个全局 load 解决”。")
table(
    ["口径", "OOF 总量比", "测试第 10 档预测/实际", "测试覆盖", "×1.35 后覆盖"],
    [
        ["主体（缩尾）", "1.006", "354.6 / 342.8 = 0.967", "—", "—"],
        ["原始（全样本 load 1.497）", "1.006", "530.8 / 1,661.9 = 0.319", "0.670", "0.904"],
        ["原始（训练 load 1.196）", "—", "—", "0.535", "0.722"],
    ],
    widths=[6.0, 3.0, 4.8, 3.2, 3.2],
    caption="表 7  主体与原始赔款的校准",
    font_size=8.0,
)
p("因此，报告把“主体定价”和“尾部资本”分开写：主体纯保费可以用组合模型；尾部需要再保、资本或更高的安全边际，而不是把基础费率整体乘 1.35。这个边界如果不说清楚，报告就会把“覆盖率 0.904”误写成“尾部已解决”。")
image("13_body_calibration.png", "图 4  主体纯保费的 OOF 十分位校准：预测与实际", 13.6)
h2("5.6 风险分层：频率五档严格单调")
p("频率五档在 OOF 上严格单调：A 档实际主体赔款 84.0 元/保单年，B 108.9，C 137.8，D 160.8，E 489.1；E/A 为 5.82，E 档占全部赔款的 44.4%。测试集上 A 75.5、B 78.6、C 106.2、D 361.5、E 904.5，E/A 11.99，E 档占 53.7%。测试集的 D/E 跳升明显，说明尾部在测试集更重；OOF 的单调性更可信。")
table(
    ["档位", "OOF 预测纯保费", "OOF 实际主体赔款", "OOF 赔付占比", "测试实际主体赔款", "测试赔付占比", "动作"],
    [
        ["A 低风险", "88.5", "84.0", "10.5%", "75.5", "5.8%", "标准承保/续保折扣"],
        ["B 中低", "119.5", "108.9", "13.0%", "78.6", "6.7%", "标准承保"],
        ["C 中风险", "151.1", "137.8", "15.8%", "106.2", "8.9%", "常规核保"],
        ["D 中高", "203.3", "160.8", "16.3%", "361.5", "24.9%", "加强核保/免赔额"],
        ["E 高风险", "411.1", "489.1", "44.4%", "904.5", "53.7%", "人工复核/高加载"],
    ],
    widths=[3.6, 4.0, 4.4, 3.4, 4.2, 3.4, 4.6],
    caption="表 8  频率五档的业务画像（元/保单年）",
    font_size=7.4,
)
p("注意两个“相对性”：第一，预测纯保费的 E/A 只有约 4.6 倍，而实际赔款的 E/A 是 5.82（OOF）/11.99（测试），说明模型对尾部的压缩仍然存在；第二，档位只做动作，不做费率乘数，真正的报价仍用连续纯保费。这样既保留了分层沟通的便利，也避免把五档变成粗暴的费率表。")
image("14_tier_v2.png", "图 5  频率五档：预测纯保费与实际主体赔款（OOF）", 14.2)
h2("5.7 稳定性：3 次重复 5 折")
p("为了回答“单次测试 0.469 是否稳定”，项目补了 3 次重复 5 折 CV。每次重复都重新分折、重新拟合 NB 与 Gamma，再用 OOF 预测计算组合纯保费的 Gini。下表是 3 次重复的 pooled OOF 结果；折间明细在 `results/v2_repeated_cv.csv`。")
if rep_stats:
    rows = []
    labels = [
        ("gini_body", "主体·保单等权"),
        ("gini_body_expo", "主体·曝光加权"),
        ("gini_raw", "原始·保单等权"),
        ("gini_raw_expo", "原始·曝光加权"),
    ]
    for key, label in labels:
        m, sd, lo, hi = rep_stats[key]
        rows.append([label, f"{m:.4f}", f"{sd:.4f}", f"{lo:.4f}–{hi:.4f}"])
    table(["指标", "3 次均值", "标准差", "范围"], rows,
          widths=[6.4, 4.0, 3.4, 5.2], caption="表 9  重复 5 折的 pooled OOF Gini", font_size=8.4)
    mb = rep_stats["gini_body"][0]
    mr = rep_stats["gini_raw"][0]
    p(f"3 次重复的 pooled OOF 主体 Gini 均值为 {mb:.4f}，原始 Gini 均值为 {mr:.4f}；与单次测试的 0.2457/0.4689 相比，主体更低、原始差距更大。这个结果说明：单次测试的高 Gini 不能作为稳定结论，报告应把 OOF 与重复 CV 放在主表，把单次测试放在对照。")
else:
    p("重复 CV 结果表尚未生成；报告初稿先保留本节结构，待 `code/10_stability_value.R` 完成后补入。")
h2("5.8 分类复核的业务价值")
if rv:
    rows = []
    for label in ["OOF cloglog", "Test cloglog+Platt"]:
        r = rv.get(label)
        if not r:
            continue
        for frac in ["0.05", "0.1", "0.2"]:
            pass
    # 直接按行输出，避免依赖浮点键
    for r in review:
        if r["frac"] in ("0.05", "0.1", "0.2"):
            rows.append([
                r["set"], pct(r["frac"], 0), fnum(r["n_review"], 0),
                pct(r["precision"]), pct(r["recall"]), fnum(r["lift"], 2),
                money(r["avg_amount_captured"], 0),
            ])
    table(["集合", "复核比例", "复核单数", "精确率", "召回率", "提升倍数", "捕获赔案均值"],
          rows, widths=[3.6, 3.0, 3.4, 3.2, 3.2, 3.2, 4.2],
          caption="表 10  Top-k 复核的业务价值", font_size=7.6)
    p("分类模型 Top5 的精确率约 12.6%，是基准报案率（约 4.9%）的 2.6 倍；Top10 召回约 21.5%。这意味着复核 5% 的保单，能捕获约 12.6% 的赔案；对复核成本较低的场景，这是正收益，但绝对捕获率仍有限，不能替代全面核保。")
else:
    p("分类复核价值表尚未生成；报告初稿先保留本节结构，待 `code/11_review_value.R` 完成后补入。")
if be:
    rows = []
    for k, r in be.items():
        rows.append([k, money(r["review_cost"], 0), money(r["avg_body_claim"], 0), pct(r["break_even_precision"], 2)])
    table(["复核场景", "单均复核成本（元）", "平均主体赔款（元）", "盈亏平衡精确率"],
          rows, widths=[4.4, 4.4, 4.6, 4.6], caption="表 11  复核成本的盈亏平衡", font_size=8.2)
    p("盈亏平衡精确率的含义是：如果复核成本是 25/50/100 元，而平均主体赔款约 1,287 元，那么精确率至少要达到约 1.9%/3.9%/7.8% 才不亏。模型 Top5 的 12.5% 明显高于这条线，说明“定向复核”在低成本场景下有业务价值；但这是以样本平均赔款和固定复核成本为前提的粗略测算，不是上线结论。")
h2("5.9 模型搜索的结论：没有“更复杂就更好”")
p("模型搜索覆盖了频率的 Poisson/NB/GAM/NB 交互、强度的 Gamma/lognormal/GAM、纯保费的复合/Tweedie，以及分类的 logit/cloglog/offset。结论可以概括为一句话：offset 与 NB 是有效改进，GAM、交互、Tweedie 的复杂化没有带来稳定增益。这不是说复杂模型没有价值，而是说在本数据、本样本、本评估口径下，复杂模型的可解释性成本高于收益。")
p("这也是课程项目想强调的“统计思维”：模型选择不是比谁的名字更长，而是比谁在预先定义的指标上更稳、更能被复现。一个能解释的 NB×Gamma，胜过一个调了很多参数但 OOF 不稳定的黑箱。")

h1("6 模型解读与业务应用")
h2("6.1 系数解读：奖惩系数是最强信号")
p("频率模型中，奖惩系数 150+ 组相对 ≤50 组的 IRR 为 13.43（95% CI 5.97–30.24），是最强的单因子信号；100–120 组 IRR 6.19，120–150 组 7.57，90–100 组 3.27。这个梯度与业务直觉一致：历史赔付记录越多，未来出险频率越高。驾龄 25–35 组相对 <25 组的 IRR 0.717（0.597–0.862），说明在控制奖惩、曝光、区域和车辆后，年轻驾龄组的频率并没有更高；但这不是因果结论，不能直接写成“年轻司机更安全”的营销话术。")
p("强度模型中，多数 Area 与 VehPower 系数的置信区间跨 1，单因子解释弱；这说明“某个区域/某个功率段一定更贵”的说法不稳健。强度模型的价值在于给出条件均值，而不是给每个因子贴标签。分类模型中，奖惩系数 150+ 的 OR 为 7.235（2.87–18.24），与频率模型方向一致；这也支持“奖惩记录”作为核保排序的核心变量。")
image("15_coef_forest.png", "图 6  关键系数与置信区间（频率/分类）", 14.6)
p("报告对系数的态度是“条件关联，不是因果”：数据是观察性保单，缺少驾驶行为、里程、道路环境等变量；系数只能说明“在现有变量组合下，这个组的相对风险更高/更低”，不能说明“改变这个变量会改变风险”。这也是为什么档位只做核保动作，不做个体歧视性定价。")
h2("6.2 从模型到报价：连续纯保费 + 离散动作")
p("报价逻辑分三步：第一，输入保单特征与 Exposure；第二，频率模型给出期望赔案率，强度模型给出条件平均赔款，两者相乘得到主体纯保费；第三，根据频率分数落到 A–E 档，给出核保动作，但不用档位乘数替代纯保费。原始赔款的尾部附加单独展示，作为压力测试，不混进基础报价。")
p("这个设计的好处是：业务人员能看到“为什么这张保单贵”——是频率高、强度高，还是两者都高；也能看到“该做什么”——标准承保、常规核保、加强核保还是人工复核。模型不再是一个黑箱分数，而是一张可解释的工作单。")
h2("6.3 原型系统")
p("Shiny 原型包含总览、数据、探索、模型、分层、报价模拟、贝叶斯、评估和关于九个页面。总览页给出项目定位与关键指标；分层页展示 A–E 档的预测/实际/动作；报价页输入驾龄、车龄、奖惩系数、区域、功率等，输出频率、强度、纯保费、档位和建议动作。模型页把“复合 vs Tweedie”“body vs raw”的差异直接展示，避免用户只看一个 Gini。")
image("ui_overview.png", "图 7  原型总览页（v2 口径）", 14.6)
image("ui_quote.png", "图 8  报价模拟页：输入、纯保费与档位动作", 14.6)
p("原型不是生产系统：没有用户权限、没有保单数据库、没有费率版本管理、没有监管报备。它的价值在于把“数据—模型—动作”跑通，让审查人能看到模型不是停留在 notebook 里。")
h2("6.4 业务价值与使用边界")
p("业务价值可以分三层：第一，定价层，连续纯保费可用于报价排序与续保折扣；第二，核保层，E 档人工复核可把有限的人力放在高损失占比的保单上；第三，管理层层，分档损失占比与尾部覆盖可用于再保/资本讨论。三层价值不是同一个指标，不能用一张 Gini 表全部概括。")
p("使用边界同样明确：第一，数据是法国公开基准，不能直接套用到中国车险；第二，模型没有费用、税费、佣金、监管附加，不能直接作为销售费率；第三，分类 AUC 0.63，不能单独作为拒保依据；第四，尾部覆盖不足，不能把 0.904 当成“充足”；第五，观察性数据不能做因果解释。把这些边界写进报告，比多塞一个模型更有价值。")

h1("7 创新点、不足与改进")
h2("7.1 创新点")
bullet("口径审计先行：把“报案/已决/金额”拆开，发现 26.8% 的报案无已决记录，避免了频率高估。")
bullet("body/raw 双口径：主体定价用缩尾，尾部压力用原始；不把两套目标混成一个 Gini。")
bullet("OOF + 曝光加权 + 重复 CV：同时回答“排序是否稳”“按保单还是按保单年重要”“单次测试是否偶然”。")
bullet("频率分层 + 核保动作：档位只做动作，纯保费保持连续，避免五档粗分替代定价。")
bullet("可复现原型：R 脚本 + CSV 结果 + Shiny 报价，审查人可以直接跑、直接点。")
h2("7.2 不足")
p("第一，尾部仍是硬伤。测试集原始/缩尾比 2.190，全样本附加覆盖 0.670，×1.35 后 0.904；第 10 档预测/实际比 0.319。一个全局 load 无法解决极端赔款的随机性，需要再保、资本或更高安全边际。")
p("第二，单次测试的高 Gini 不稳定。3 次重复 5 折的 OOF 主体 Gini 均值约 0.20–0.22，远低于测试集组合主体的 0.2457，更低于原始目标的 0.4689；报告不能把 0.469 当成“模型真实水平”。")
p("第三，分类的绝对区分度有限。AUC 0.634、Top5 精确率 12.6%，适合“复核排序”，不适合“自动拒保”。AUC 的提升主要来自 offset，复杂模型没有带来更多。")
p("第四，外部有效性不足。只有一份法国数据、一个抽样样本、一个时间切面；没有中国数据、没有保单层面的驾驶行为/里程/道路环境，也没有费用与监管结构。")
p("第五，工程层面仍是原型。完整模型对象 118 MB，不能入 Git；已另导出 49 KB 的轻量部署对象供 Shiny 启动，但权限、版本、监控、回滚仍缺；这些是生产化的成本，不应被忽略。")
h2("7.3 改进方向")
numbered([
    "尾部：用 EVT/GPD 或分层再保结构替代单一 load；对第 10 档做专门的尾部模型，并用更多重复样本估计资本要求。",
    "模型：引入保单层面的理赔历史、驾驶行为、里程与道路环境；用空间随机效应或单调约束 GBM 做对照，但必须以 OOF 与重复 CV 为准。",
    "评估：把重复 5 折扩展到全部候选模型，报告均值、区间与折间波动；对分类做决策曲线分析（DCA），把复核成本纳入评估。",
    "业务：做小范围 A/B 或影子运行，比较转化率、赔付率、退保率与投诉率；在没有真实业务数据前，不声称“上线收益”。",
    "工程：把模型对象转为轻量参数表或 ONNX，建立版本管理与监控；把 Shiny 原型的报价逻辑拆成可测试的 API。",
])

h1("8 团队合作与过程管理")
h2("8.1 分工")
p("本项目由闻家陆（2451316）独立完成，包括数据审计、预处理、EDA、模型、评估、Shiny 原型、报告与答辩材料。课程允许 1–4 人小组；如果提交前分组信息有变化，将在提交包中补充分工与贡献记录，但当前版本按个人项目如实记录，不虚构组员。")
h2("8.2 过程管理")
p("过程按“先口径、再基线、再评估、最后交付”推进，避免一开始就堆模型。关键节点如下：")
table(
    ["阶段", "主要产出", "管理动作"],
    [
        ["立项与数据审计", "数据字典、ADR-0001/0002、抽样脚本", "先确认 ClaimNb 与 claim_occurred 的区别"],
        ["基线模型", "Poisson/Gamma/logistic、旧版评估", "先跑通课程基线，再做扩展"],
        ["评估修正", "OOF、曝光加权、body/raw、尾部压力", "发现单次测试 Gini 不稳定，改用 OOF 主口径"],
        ["系统与交付", "Shiny 原型、v2 结果表、报告/PPT/视频", "把模型输出转成报价与核保动作"],
    ],
    widths=[5.0, 6.6, 6.4],
    caption="表 12  项目阶段与过程证据",
    font_size=8.2,
)
p("过程证据包括：`code/01`–`code/11` 的可复现脚本、`docs/adr/` 的 6 份架构决策记录、`results/` 的运行日志与 CSV、`docs/审查意见.md` 的内部审查记录，以及 Git 提交历史。项目不把“做了很多图”当成过程管理；过程管理的标准是“每个关键决策都有记录、每个数字都能回到脚本”。")
h2("8.3 AI 工具使用情况")
p("本项目使用了对话式 AI 助手与 AI 编程助手，主要用于：文献与口径检索、R 代码骨架、调试建议、评估指标解释、报告与 PPT 草稿。所有数据、模型拟合、指标计算都在本地 R 4.6.1 中完成；AI 不生成数据，也不代替模型选择。")
table(
    ["环节", "AI 的具体用法", "人工复核"],
    [
        ["口径", "检索 freMTPL2 的字段解释与常见坑", "对照数据字典与赔案表反推"],
        ["代码", "生成 R 脚本骨架、报错定位建议", "本地运行；检查变量作用域与指标定义"],
        ["评估", "解释 Gini/校准/尾部指标", "用 CSV 逐项复算，保留两套权重"],
        ["文档", "报告提纲、段落草稿、PPT 文案", "逐条核对数字与结论，删除夸张表述"],
    ],
    widths=[3.4, 7.4, 7.2],
    caption="表 13  AI 工具使用与人工复核",
    font_size=8.2,
)
p("AI 使用也有风险：生成代码可能引用未定义变量、可能把“报案”与“已决”混用、可能给出看似合理但不适用的指标。项目通过本地日志、单元冒烟测试和 CSV 复核来兜底；例如分类 Platt 校准的变量作用域问题，就是运行日志暴露后修正的。报告保留这些失败记录，是因为它们比“AI 很厉害”更有课程价值。")

h1("9 总结与反思")
p("这个项目最终做出的不是一个“预测得很准”的模型，而是一条能自洽的统计链路：先把口径拆清楚，再把频率与强度分开，再用 OOF 与重复 CV 检查稳定性，最后把模型输出转成报价与核保动作。它最大的成果是让我们看到三个边界：主体可以校准，尾部不能靠一个 load 解决；单次测试可以很好看，OOF 才是稳定性的试金石；分类可以帮复核，但不能替代核保。")
p("如果重做一次，我会更早做三件事：第一，先画数据口径的关系图，再写模型；第二，先固定评估指标与切分，再看结果；第三，先做小规模端到端原型，再扩展模型。这样能少走“先堆模型、再补口径”的弯路。")
p("项目也让我对“统计分析与建模”这门课有了更具体的理解：模型是工具，不是答案；真正难的是定义问题、检查数据、选择评估、解释边界。一个诚实的 0.63 AUC 和一条清楚的尾部限制，比一个漂亮的 0.47 Gini 更有价值。")

h1("参考资料")
p("[1] OpenML. freMTPL2freq (dataset 41214) 与 freMTPL2sev (dataset 41215). https://www.openml.org/d/41214 ; https://www.openml.org/d/41215")
p("[2] Noll, Salzmann & Wüthrich. French Motor Third-Party Liability Claims case study / freMTPL2 benchmark.")
p("[3] Casualty Actuarial Society. Loss Cost Modeling. https://www.casact.org/sites/default/files/old/affiliates_bace_0419_loss_cost_modeling.pdf")
p("[4] Institute and Faculty of Actuaries. F7 Navarun Jain. https://www.actuaries.org.uk/system/files/field/document/F7%20Navarun%20Jain.pdf")
p("[5] 项目开源仓库. " + REPO)

h1("附录 A  复现说明")
p("环境：R 4.6.1；主要包：tidyverse、MASS、pROC、mgcv、boot、shiny、bslib、DT、plotly。按以下顺序运行：")
numbered([
    "Rscript code/01_preprocess.R",
    "Rscript code/02_eda.R",
    "Rscript code/03_modeling.R",
    "Rscript code/04_validation.R",
    "Rscript code/05_bayesian.R",
    "Rscript code/06_cv_stratification.R",
    "Rscript code/07_ranking_comparison.R",
    "Rscript code/08_model_search.R",
    "Rscript code/09_finalize_v2.R",
    "Rscript code/10_stability_value.R",
    "Rscript code/11_review_value.R",
    "Rscript code/12_make_app_model.R（仓库已附 models_app.rds，可跳过）",
    "Rscript app/smoke_test.R；shiny::runApp('app')",
])
p("大模型对象（results/models_v2.rds 约 118 MB、models_search.rds 约 354 MB）不入 Git。")
p("另提供 49 KB 的轻量部署对象 models_app.rds，仓库保留脚本、CSV 结果与图表，审查人可在本地重跑生成；原始 ARFF 也不入库，避免超过课程 10 MB 数据限制。")

h1("附录 B  交付文件")
table(
    ["文件", "说明"],
    [
        ["2451316-车险定价与风险分层-项目报告.docx / .pdf", "本报告"],
        ["2451316-车险定价与风险分层-答辩.pptx", "10 分钟答辩演示"],
        ["2451316-车险定价与风险分层-演示.mp4", "5 分钟以内演示视频"],
        ["2451316-车险定价与风险分层.zip", "课程提交包"],
        [REPO, "GitHub 开源仓库"],
    ],
    widths=[8.4, 8.2],
    caption="表 14  交付文件清单",
    font_size=8.4,
)


# ---------------- DOCX 渲染 ----------------
def set_cell_shading(cell, color):
    tcPr = cell._tc.get_or_add_tcPr()
    shd = OxmlElement("w:shd")
    shd.set(qn("w:fill"), color)
    tcPr.append(shd)


def docx_add_page_number(paragraph):
    run = paragraph.add_run()
    fldChar = OxmlElement("w:fldChar"); fldChar.set(qn("w:fldCharType"), "begin")
    instr = OxmlElement("w:instrText"); instr.set(qn("xml:space"), "preserve"); instr.text = "PAGE"
    fldEnd = OxmlElement("w:fldChar"); fldEnd.set(qn("w:fldCharType"), "end")
    run._r.append(fldChar); run._r.append(instr); run._r.append(fldEnd)


def build_docx():
    doc = Document()
    sec = doc.sections[0]
    sec.page_width = Cm(21.0); sec.page_height = Cm(29.7)
    sec.top_margin = Cm(2.4); sec.bottom_margin = Cm(2.2)
    sec.left_margin = Cm(2.6); sec.right_margin = Cm(2.4)

    normal = doc.styles["Normal"]
    normal.font.name = "宋体"
    normal._element.rPr.rFonts.set(qn("w:eastAsia"), "宋体")
    normal.font.size = Pt(10.5)
    normal.paragraph_format.line_spacing = 1.5
    normal.paragraph_format.space_after = Pt(6)

    for i, size in [(1, 16), (2, 13), (3, 11.5)]:
        st = doc.styles[f"Heading {i}"]
        st.font.name = "黑体"
        st._element.rPr.rFonts.set(qn("w:eastAsia"), "黑体")
        st.font.size = Pt(size)
        st.font.color.rgb = RGBColor(0x1F, 0x3A, 0x4B)
        st.paragraph_format.space_before = Pt(14 if i == 1 else 10)
        st.paragraph_format.space_after = Pt(8)

    # 页眉页脚
    header = sec.header.paragraphs[0]
    header.text = "车险定价与风险分层 | 2451316 闻家陆"
    header.alignment = WD_ALIGN_PARAGRAPH.RIGHT
    for run in header.runs:
        run.font.size = Pt(8); run.font.name = "宋体"

    footer = sec.footer.paragraphs[0]
    footer.alignment = WD_ALIGN_PARAGRAPH.CENTER
    r = footer.add_run("第 "); r.font.size = Pt(8)
    docx_add_page_number(footer)
    r2 = footer.add_run(" 页"); r2.font.size = Pt(8)

    first_h1 = True
    for kind, payload in B:
        if kind == "h1":
            if not first_h1:
                doc.add_page_break()
            first_h1 = False
            doc.add_heading(payload, level=1)
        elif kind == "h2":
            doc.add_heading(payload, level=2)
        elif kind == "h3":
            doc.add_heading(payload, level=3)
        elif kind == "p":
            par = doc.add_paragraph(payload)
            par.paragraph_format.first_line_indent = Pt(21)
            par.alignment = WD_ALIGN_PARAGRAPH.JUSTIFY
        elif kind == "small":
            par = doc.add_paragraph(payload)
            for run in par.runs:
                run.font.size = Pt(9)
                run.font.color.rgb = RGBColor(0x55, 0x55, 0x55)
        elif kind == "bullet":
            par = doc.add_paragraph(payload, style="List Bullet")
            par.paragraph_format.line_spacing = 1.5
        elif kind == "num":
            mark, text = payload
            par = doc.add_paragraph(f"{mark} {text}")
            par.paragraph_format.left_indent = Cm(0.8)
            par.paragraph_format.first_line_indent = Cm(-0.8)
        elif kind == "table":
            if payload.get("caption"):
                cap = doc.add_paragraph(payload["caption"])
                cap.alignment = WD_ALIGN_PARAGRAPH.CENTER
                for run in cap.runs:
                    run.font.size = Pt(9); run.font.name = "宋体"; run.bold = True
            t = doc.add_table(rows=1, cols=len(payload["header"]))
            t.style = "Table Grid"
            t.alignment = WD_TABLE_ALIGNMENT.CENTER
            hdr = t.rows[0].cells
            for i, h in enumerate(payload["header"]):
                hdr[i].text = h
                set_cell_shading(hdr[i], "1F3A4B")
                for par in hdr[i].paragraphs:
                    par.alignment = WD_ALIGN_PARAGRAPH.CENTER
                    for run in par.runs:
                        run.font.size = Pt(payload.get("font_size", 8.4))
                        run.font.bold = True
                        run.font.color.rgb = RGBColor(0xFF, 0xFF, 0xFF)
            for row in payload["rows"]:
                cells = t.add_row().cells
                for i, val in enumerate(row):
                    cells[i].text = str(val)
                    for par in cells[i].paragraphs:
                        par.alignment = WD_ALIGN_PARAGRAPH.CENTER
                        for run in par.runs:
                            run.font.size = Pt(payload.get("font_size", 8.4))
            widths = payload.get("widths")
            if widths:
                for i, w in enumerate(widths):
                    for row in t.rows:
                        row.cells[i].width = Cm(w)
            doc.add_paragraph()
        elif kind == "image":
            path = FIG / payload["name"]
            if path.exists():
                doc.add_picture(str(path), width=Inches(payload.get("width_cm", 15.8) / 2.54))
                doc.paragraphs[-1].alignment = WD_ALIGN_PARAGRAPH.CENTER
                if payload.get("caption"):
                    cap = doc.add_paragraph(payload["caption"])
                    cap.alignment = WD_ALIGN_PARAGRAPH.CENTER
                    for run in cap.runs:
                        run.font.size = Pt(9); run.font.color.rgb = RGBColor(0x55, 0x55, 0x55)
        elif kind == "pagebreak":
            doc.add_page_break()
        elif kind == "spacer":
            doc.add_paragraph()

    # 封面单独处理：把开头 7 段提出来做居中大字
    # 这里不重排，保持简洁；封面已在开头。
    # 封面排版：开头 7 段为封面文字
    cover_specs = [
        (10.5, RGBColor(0x6B, 0x7C, 0x86), 70, 0),
        (26.0, RGBColor(0x1F, 0x3A, 0x4B), 8, 0),
        (12.5, RGBColor(0x31, 0x56, 0x6B), 8, 0),
        (12.0, RGBColor(0x22, 0x22, 0x22), 55, 0),
        (11.0, RGBColor(0x22, 0x22, 0x22), 4, 0),
        (10.5, RGBColor(0x22, 0x22, 0x22), 4, 0),
        (9.0, RGBColor(0x1F, 0x5D, 0x7A), 28, 0),
    ]
    for par, (size, color, before, after) in zip(doc.paragraphs[:7], cover_specs):
        par.alignment = WD_ALIGN_PARAGRAPH.CENTER
        par.paragraph_format.first_line_indent = Cm(0)
        par.paragraph_format.space_before = Pt(before)
        par.paragraph_format.space_after = Pt(after)
        par.paragraph_format.line_spacing = 1.15
        for run in par.runs:
            run.font.size = Pt(size)
            run.font.name = "宋体"
            run.font.color.rgb = color

    doc.save(str(OUT_DOCX))
    print("DOCX", OUT_DOCX, OUT_DOCX.stat().st_size)


# ---------------- PDF 渲染 ----------------
pdfmetrics.registerFont(UnicodeCIDFont("STSong-Light"))
try:
    from reportlab.pdfbase.ttfonts import TTFont
    pdfmetrics.registerFont(TTFont("MSYH", r"C:\Windows\Fonts\msyh.ttc", subfontIndex=0))
    PDF_FONT = "MSYH"
except Exception:
    PDF_FONT = "STSong-Light"
PAGE_W, PAGE_H = A4
MARGIN_X = 2.35 * cm
MARGIN_TOP = 2.25 * cm
MARGIN_BOTTOM = 2.0 * cm

STY = {
    "p": ParagraphStyle("p", fontName=PDF_FONT, fontSize=10.2, leading=16.2,
                        alignment=TA_JUSTIFY, firstLineIndent=20, spaceAfter=6, wordWrap="CJK"),
    "small": ParagraphStyle("small", fontName=PDF_FONT, fontSize=8.6, leading=13,
                            textColor=colors.HexColor("#555555"), spaceAfter=4, wordWrap="CJK"),
    "h1": ParagraphStyle("h1", fontName=PDF_FONT, fontSize=16, leading=24,
                         textColor=colors.HexColor("#1F3A4B"), spaceBefore=4, spaceAfter=10, wordWrap="CJK"),
    "h2": ParagraphStyle("h2", fontName=PDF_FONT, fontSize=12.6, leading=19,
                         textColor=colors.HexColor("#1F3A4B"), spaceBefore=10, spaceAfter=5, wordWrap="CJK"),
    "h3": ParagraphStyle("h3", fontName=PDF_FONT, fontSize=11.0, leading=17,
                         textColor=colors.HexColor("#31566B"), spaceBefore=7, spaceAfter=4, wordWrap="CJK"),
    "bullet": ParagraphStyle("bullet", fontName=PDF_FONT, fontSize=10.0, leading=15.8,
                             alignment=TA_LEFT, leftIndent=18, bulletIndent=6, spaceAfter=3, wordWrap="CJK"),
    "center": ParagraphStyle("center", fontName=PDF_FONT, fontSize=9.0, leading=13,
                             alignment=TA_CENTER, textColor=colors.HexColor("#555555"), spaceAfter=3, wordWrap="CJK"),
}


def pdf_cover(story):
    story.append(Spacer(1, 2.2 * cm))
    story.append(Paragraph("《统计分析与建模》课程期末项目报告", ParagraphStyle(
        "cover1", fontName=PDF_FONT, fontSize=12, leading=18, alignment=TA_CENTER,
        textColor=colors.HexColor("#6B7C86"))))
    story.append(Spacer(1, 0.8 * cm))
    story.append(Paragraph("车险定价与风险分层", ParagraphStyle(
        "cover2", fontName=PDF_FONT, fontSize=28, leading=38, alignment=TA_CENTER,
        textColor=colors.HexColor("#1F3A4B"))))
    story.append(Spacer(1, 0.4 * cm))
    story.append(Paragraph("基于 freMTPL2 的频率—强度分解、OOF 评估与核保动作设计", ParagraphStyle(
        "cover3", fontName=PDF_FONT, fontSize=12.5, leading=20, alignment=TA_CENTER,
        textColor=colors.HexColor("#31566B"))))
    story.append(Spacer(1, 2.0 * cm))
    for line, size in [("闻家陆  2451316", 13.5), ("同济大学 软件学院  网络软件与智能方向", 11),
                       ("2026 年 12 月", 10.5)]:
        story.append(Paragraph(line, ParagraphStyle(
            "cover4", fontName=PDF_FONT, fontSize=size, leading=22, alignment=TA_CENTER)))
    story.append(Spacer(1, 1.6 * cm))
    story.append(Paragraph("开源仓库", STY["center"]))
    story.append(Paragraph(REPO, ParagraphStyle(
        "repo", fontName=PDF_FONT, fontSize=9.2, leading=14, alignment=TA_CENTER,
        textColor=colors.HexColor("#1F5D7A"))))
    story.append(NextPageTemplate("main"))
    story.append(PageBreak())


def pdf_header_footer(canvas, doc):
    canvas.saveState()
    if doc.page > 1:
        canvas.setFont(PDF_FONT, 8.2)
        canvas.setFillColor(colors.HexColor("#6B7C86"))
        canvas.drawString(MARGIN_X, PAGE_H - 1.35 * cm, "车险定价与风险分层 | 2451316 闻家陆")
        canvas.setStrokeColor(colors.HexColor("#C9D6DC"))
        canvas.setLineWidth(0.4)
        canvas.line(MARGIN_X, PAGE_H - 1.55 * cm, PAGE_W - MARGIN_X, PAGE_H - 1.55 * cm)
    canvas.setFont(PDF_FONT, 8.2)
    canvas.setFillColor(colors.HexColor("#6B7C86"))
    canvas.drawRightString(PAGE_W - MARGIN_X, 1.25 * cm, f"第 {doc.page} 页")
    canvas.restoreState()


def pdf_table(payload):
    font_size = payload.get("font_size", 8.4)
    header = payload["header"]
    data = [[Paragraph(str(h), ParagraphStyle("th", fontName=PDF_FONT, fontSize=font_size,
                                             leading=font_size + 4, alignment=TA_CENTER,
                                             textColor=colors.white)) for h in header]]
    for row in payload["rows"]:
        data.append([Paragraph(str(v), ParagraphStyle("td", fontName=PDF_FONT, fontSize=font_size,
                                                       leading=font_size + 4, alignment=TA_CENTER))
                     for v in row])
    widths = payload.get("widths")
    if not widths:
        widths = [16.5 / len(header)] * len(header)
    tbl = Table(data, colWidths=[w * cm for w in widths], repeatRows=1)
    tbl.setStyle(TableStyle([
        ("BACKGROUND", (0, 0), (-1, 0), colors.HexColor("#1F3A4B")),
        ("TEXTCOLOR", (0, 0), (-1, 0), colors.white),
        ("GRID", (0, 0), (-1, -1), 0.35, colors.HexColor("#AFC2CC")),
        ("VALIGN", (0, 0), (-1, -1), "MIDDLE"),
        ("LEFTPADDING", (0, 0), (-1, -1), 3),
        ("RIGHTPADDING", (0, 0), (-1, -1), 3),
        ("TOPPADDING", (0, 0), (-1, -1), 3),
        ("BOTTOMPADDING", (0, 0), (-1, -1), 3),
        ("ROWBACKGROUNDS", (0, 1), (-1, -1), [colors.white, colors.HexColor("#F3F7F9")]),
    ]))
    items = []
    if payload.get("caption"):
        items.append(Paragraph(payload["caption"], STY["center"]))
    items.append(tbl)
    items.append(Spacer(1, 6))
    return items


def pdf_image(payload):
    path = FIG / payload["name"]
    if not path.exists():
        return []
    w = payload.get("width_cm", 15.8) * cm
    with PILImage.open(path) as im:
        iw, ih = im.size
    h = w * ih / iw
    max_h = 17.2 * cm
    if h > max_h:
        h = max_h; w = h * iw / ih
    items = [Image(str(path), width=w, height=h)]
    if payload.get("caption"):
        items.append(Paragraph(payload["caption"], STY["center"]))
    items.append(Spacer(1, 4))
    return items


def build_pdf():
    doc = BaseDocTemplate(str(OUT_PDF), pagesize=A4,
                          leftMargin=MARGIN_X, rightMargin=MARGIN_X,
                          topMargin=MARGIN_TOP, bottomMargin=MARGIN_BOTTOM,
                          title="车险定价与风险分层", author="闻家陆 2451316")
    frame = Frame(doc.leftMargin, doc.bottomMargin, doc.width, doc.height, id="normal")
    doc.addPageTemplates([
        PageTemplate(id="cover", frames=[frame]),
        PageTemplate(id="main", frames=[frame], onPage=pdf_header_footer),
    ])
    story = []
    pdf_cover(story)

    # B 开头是 DOCX 封面段落；PDF 已单独排封面，跳过到第一个分页之后
    start = 0
    for i, (kind, _payload) in enumerate(B):
        if kind == "pagebreak":
            start = i + 1
            break

    first_h1 = True
    for kind, payload in B[start:]:
        if kind == "h1":
            if not first_h1:
                story.append(PageBreak())
            first_h1 = False
            story.append(Paragraph(payload, STY["h1"]))
        elif kind == "h2":
            story.append(Paragraph(payload, STY["h2"]))
        elif kind == "h3":
            story.append(Paragraph(payload, STY["h3"]))
        elif kind == "p":
            story.append(Paragraph(payload, STY["p"]))
        elif kind == "small":
            story.append(Paragraph(payload, STY["small"]))
        elif kind == "bullet":
            story.append(Paragraph(payload, STY["bullet"], bulletText="•"))
        elif kind == "num":
            mark, text = payload
            story.append(Paragraph(text, ParagraphStyle("num", parent=STY["bullet"],
                                                        leftIndent=24, bulletIndent=8),
                                   bulletText=mark))
        elif kind == "table":
            story.extend(pdf_table(payload))
        elif kind == "image":
            story.extend(pdf_image(payload))
        elif kind == "pagebreak":
            story.append(PageBreak())
        elif kind == "spacer":
            story.append(Spacer(1, payload))

    doc.build(story)
    print("PDF", OUT_PDF, OUT_PDF.stat().st_size)


if __name__ == "__main__":
    OUT_DOCX.parent.mkdir(parents=True, exist_ok=True)
    build_docx()
    build_pdf()
    print("done")
