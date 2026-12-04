# ============================================================
# 车险定价与风险分层 · Shiny 交互原型
# 运行：在项目根目录执行 shiny::runApp("app")
# ============================================================

suppressPackageStartupMessages({
  library(shiny); library(bslib); library(bsicons); library(DT)
  library(dplyr); library(ggplot2); library(scales); library(readr)
})

# ---------- 路径与资源 ----------
APP_DIR <- normalizePath(getwd())
ROOT <- if (dir.exists(file.path(APP_DIR, "results"))) APP_DIR else normalizePath(file.path(APP_DIR, ".."))
stopifnot(dir.exists(file.path(ROOT, "results")))
addResourcePath("fig", file.path(ROOT, "figures"))
addResourcePath("dat", file.path(ROOT, "data", "processed"))
source(file.path(APP_DIR, "R", "pricing.R"), local = TRUE)

# ---------- 载入产物 ----------
model_file <- file.path(ROOT, "results", "models_app.rds")
if (!file.exists(model_file)) model_file <- file.path(ROOT, "results", "models_v2.rds")
if (!file.exists(model_file)) model_file <- file.path(ROOT, "results", "models.rds")
models <- readRDS(model_file)
freq <- read.csv(file.path(ROOT, "data", "processed", "freq_sample.csv"), stringsAsFactors = FALSE)
freq$Area <- factor(freq$Area); freq$VehPower <- factor(freq$VehPower)
freq$VehBrand <- factor(freq$VehBrand); freq$VehGas <- factor(freq$VehGas, levels = c("Regular", "Diesel"))
freq$Region <- factor(freq$Region)
freq$driv_age_group <- factor(freq$driv_age_group, levels = c("<25", "25-35", "35-45", "45-55", "55-65", "65+"))
freq$veh_age_group <- cut(freq$VehAge, breaks = c(0, 2, 5, 8, 12, 20, Inf), right = FALSE,
                          labels = c("0-2", "2-5", "5-8", "8-12", "12-20", "20+"))
freq$bm_group <- cut(freq$BonusMalus, breaks = c(0, 50, 60, 70, 80, 90, 100, 120, 150, Inf),
                     right = TRUE,
                     labels = c("<=50", "50-60", "60-70", "70-80", "80-90", "90-100", "100-120", "120-150", "150+"))

levels_list <- list(
  Area = levels(freq$Area), VehPower = levels(freq$VehPower),
  veh_age_group = levels(freq$veh_age_group), driv_age_group = levels(freq$driv_age_group),
  bm_group = levels(freq$bm_group), VehBrand = levels(freq$VehBrand),
  VehGas = levels(freq$VehGas), Region = levels(freq$Region)
)

freq$pred_rate_final <- as.numeric(predict_glm(models$m_nb, freq, log(freq$Exposure))) / freq$Exposure
freq$pred_pp_body_final <- freq$pred_rate_final *
  as.numeric(predict_glm(models$m_gamma, freq))
freq$pred_pp_final <- freq$pred_pp_body_final * models$load_large
freq$pred_p_raw <- as.numeric(predict_glm(models$m_logit, freq, log(freq$Exposure)))
freq$pred_p_final <- if (!is.null(models$platt_coef)) {
  plogis(models$platt_coef[1] + models$platt_coef[2] * qlogis(pmin(pmax(freq$pred_p_raw, 1e-6), 1 - 1e-6)))
} else freq$pred_p_raw
TIER_BREAKS <- if (!is.null(models$tier_breaks_freq)) models$tier_breaks_freq else
  quantile(freq$pred_rate_final, probs = seq(0, 1, 0.2), na.rm = TRUE)
PORT_AVG_PP <- mean(freq$pred_pp_final, na.rm = TRUE)
PORT_AVG_PREM <- PORT_AVG_PP * PREMIUM_LOADING

rd <- function(f, ...) if (file.exists(file.path(ROOT, "results", f))) {
  read.csv(file.path(ROOT, "results", f), stringsAsFactors = FALSE, ...)
} else NULL

val <- rd("validation_summary.csv")
tiers <- rd("tier_table.csv")
deciles <- rd("decile_table.csv")
tiers_cv <- rd("tier_table_cv.csv")
deciles_cv <- rd("decile_table_cv.csv")
tiers_v2 <- rd("v2_tier_frequency.csv")
if (!is.null(tiers_v2)) {
  tiers_cv <- tiers_v2[tiers_v2$set == "OOF", ]
  tiers <- tiers_v2[tiers_v2$set == "Test", ]
}
cvstrat <- rd("cv_strat_summary.csv")
cv <- rd("cv_summary.csv")
boot <- rd("bootstrap_ci.csv")
rob <- rd("robustness.csv")
nonlin <- rd("nonlinear_check.csv")
rep_tab <- rd("sample_representativeness.csv")
cmp_train <- rd("model_compare_train.csv")
coef_nb <- rd("coef_freq_nb_key.csv")
coef_logit <- rd("coef_claim_logit_key.csv")
coef_gamma <- rd("coef_severity_gamma.csv")
bayes_region <- rd("bayes_region.csv")
bayes_vs <- rd("bayes_vs_glm.csv")
rank_cmp <- rd("ranking_comparison.csv")
test_pred <- if (file.exists(file.path(ROOT, "results", "test_predictions.rds")))
  readRDS(file.path(ROOT, "results", "test_predictions.rds")) else NULL

getv <- function(df, item, default = NA) {
  if (is.null(df)) return(default)
  v <- df$value[df$item == item]
  if (length(v)) v[1] else default
}

fmt_int <- function(x) format(round(x), big.mark = ",", trim = TRUE, scientific = FALSE)
fmt_metric <- function(x, digits = 3) {
  out <- ifelse(abs(x) >= 1000,
                format(round(x), big.mark = ",", trim = TRUE, scientific = FALSE),
                ifelse(x == round(x), sprintf("%.0f", x),
                       formatC(x, format = "f", digits = digits)))
  out[is.na(x)] <- "NA"
  out
}
fmt_pct <- function(x, digits = 3) paste0(formatC(x * 100, format = "f", digits = digits), "%")
fmt_p <- function(p) ifelse(is.na(p), "NA", ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 4)))

# ---------- 主题 ----------
app_theme <- bs_theme(
  version = 5, bootswatch = "flatly",
  primary = "#0F3D5C", secondary = "#137C8B", success = "#2A7F62",
  info = "#3E7CB1", warning = "#B7791F", danger = "#B23A48",
  bg = "#F6F8FA", fg = "#1B2733", font_scale = 0.95
) %>%
  bs_add_rules(
    "body { font-family: -apple-system, 'Segoe UI', 'Microsoft YaHei', 'PingFang SC', sans-serif; }
     .navbar { background: linear-gradient(90deg, #0B2545 0%, #13315C 55%, #17506B 100%) !important; }
     .navbar-brand { font-weight: 700; letter-spacing: .5px; }
     .hero { background: linear-gradient(120deg, #0B2545, #17506B 60%, #137C8B);
             color: #fff; border-radius: 14px; padding: 26px 30px; margin-bottom: 18px; }
     .hero h2 { font-weight: 700; margin: 0 0 6px 0; }
     .hero p { margin: 0; opacity: .88; }
     .metric { background: #fff; border: 1px solid #E3E8EE; border-radius: 12px;
               padding: 14px 16px; box-shadow: 0 1px 2px rgba(16,24,40,.04); }
     .metric .lab { color: #5B6B7B; font-size: .78rem; letter-spacing: .4px; }
     .metric .val { color: #0F3D5C; font-size: 1.45rem; font-weight: 700; margin-top: 4px; }
     .metric .sub { color: #7A8794; font-size: .75rem; margin-top: 2px; }
     .badge-tier { font-size: .95rem; padding: 8px 14px; border-radius: 999px; color: #fff; }
     .note { color: #5B6B7B; font-size: .82rem; line-height: 1.6; }
     .section-title { font-weight: 700; color: #0F3D5C; margin: 6px 0 10px 0; }
     .fig-cap { color: #5B6B7B; font-size: .8rem; margin: 4px 0 14px 0; }
     .card { border: 1px solid #E6EAEF; box-shadow: 0 1px 3px rgba(16,24,40,.05); }
     .shiny-input-container { margin-bottom: 10px; }
     table.dataTable tbody td { font-size: .86rem; }"
  )

tier_color <- c("A 低风险" = "#2A7F62", "B 中低" = "#4E9F8A", "C 中风险" = "#B7791F",
                "D 中高" = "#C0632B", "E 高风险" = "#B23A48")

fig_card <- function(title, src, caption) {
  card(card_header(title),
       card_body(tags$img(src = src, style = "width:100%"),
                 tags$div(class = "fig-cap", caption)))
}

# ---------- UI ----------
ui <- page_navbar(
  title = "车险定价与风险分层",
  theme = app_theme,
  fillable = FALSE,
  nav_panel("总览", icon = bs_icon("speedometer2"),
    div(class = "hero",
        h2("从索赔记录到可解释的保费"),
        p("基于 freMTPL2 法国车险组合：频率-强度分解、出险分类、Tweedie 纯保费与五档风险分层。以 5 折交叉验证的 out-of-fold 预测作为主评估口径。")
    ),
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box("样本保单", format(nrow(freq), big.mark = ","), showcase = bs_icon("file-earmark-text"),
                p("剔除 Exposure>1 后抽样，占全量 14.8%"), theme = "primary"),
      value_box("赔付记录", "3,878", showcase = bs_icon("receipt"),
                p("已决赔案；报案但未决 26.9%"), theme = "secondary"),
      value_box("排序能力 Gini", sprintf("%.3f", getv(cvstrat, "Gini(OOF, pooled)", 0.297)),
                showcase = bs_icon("graph-up-arrow"),
                p("5 折 OOF；单次切分 0.469 受单笔大额赔款放大"), theme = "success"),
      value_box("高风险捕获", sprintf("%.1f%%", getv(cvstrat, "Top10%赔付捕获", 35.4)),
                showcase = bs_icon("bullseye"),
                p("OOF 口径；单次切分为 47.4%"), theme = "info")
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("这套系统回答什么"),
           card_body(
             tags$p("课程要求至少使用回归与分类两类模型。本项目把任务拆成三层："),
             tags$ol(
               tags$li(tags$b("多不多："), "泊松/NB 频率模型，估计每张保单每年的已决赔案数。"),
               tags$li(tags$b("重不重："), "Gamma/log-normal 强度模型，估计每次赔案的平均金额。"),
               tags$li(tags$b("贵不贵："), "频率×强度组合纯保费，与 Tweedie 单模型互为验证；logistic 模型单独回答“是否报案”。")
             ),
             tags$p(class = "note", "五档按 OOF 频率分数五分位切分，映射为核保动作；纯保费仍连续定价。报价模拟器把纯保费乘以费用附加与安全边际，形成教学演示报价。"),
             tags$table(class = "table table-sm mt-3",
               tags$thead(tags$tr(tags$th("评估口径"), tags$th("Gini"), tags$th("Top10% 捕获"), tags$th("E/A 成本比"))),
               tags$tbody(
                 tags$tr(tags$td(tags$b("5 折 OOF（主口径）")), tags$td("0.297"), tags$td("35.4%"), tags$td("5.82")),
                 tags$tr(tags$td("单次 70/30（对照）"), tags$td("0.469"), tags$td("47.4%"), tags$td("12.5"))
               )),
             tags$p(class = "note", "单次切分的高指标由测试集集中出现的单笔 130 万元赔款放大；主口径采用交叉验证，避免把尾部运气写成模型能力。")
           )),
      card(card_header("关键结论"),
           card_body(
             tags$div(class = "metric mb-2",
                      div(class = "lab", "主体赔款校准"),
                      div(class = "val", sprintf("%.2f", getv(val, "主体校准比", 0.98))),
                      div(class = "sub", "预测纯保费 / 99% 缩尾后的实际赔款")),
             tags$div(class = "metric mb-2",
                      div(class = "lab", "含大额附加 / 实付赔款"),
                      div(class = "val", sprintf("%.2f", getv(val, "含附加/实付比", 0.67))),
                      div(class = "sub", "测试集单笔 130 万元赔款拉低聚合比，排序不受影响")),
             tags$div(class = "metric",
                      div(class = "lab", "五档最高/最低成本（OOF）"),
                      div(class = "val", "5.82 倍"),
                      div(class = "sub", "E 档 489 元/保单年 vs A 档 84.0 元；单次切分为 12.5 倍"))
           ))
    ),
    tags$div(class = "note mt-3",
             "提示：本系统为课程教学演示，报价常数（费用 25%、安全边际 8%）为假设值，不构成真实承保或精算意见。")
  ),

  nav_panel("数据", icon = bs_icon("database"),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("数据来源与口径"),
           card_body(
             tags$table(class = "table table-sm",
               tags$thead(tags$tr(tags$th("项目"), tags$th("说明"))),
               tags$tbody(
                 tags$tr(tags$td("组合"), tags$td("freMTPL2（法国车险，公开精算数据集）")),
                 tags$tr(tags$td("全量"), tags$td("678,013 张保单 / 26,639 条已决赔案")),
                 tags$tr(tags$td("建模样本"), tags$td("99,979 张保单；训练 69,983 / 测试 29,996")),
                 tags$tr(tags$td("频率口径"), tags$td("已决赔案数 paid_claim_n")),
                 tags$tr(tags$td("分类口径"), tags$td("是否报案 claim_occurred")),
                 tags$tr(tags$td("金额口径"), tags$td("99% 缩尾；大额附加系数单独估计"))
               )),
             tags$p(class = "note mt-2",
                    "报案与已决不是同一件事：全量 34,060 张报案保单中 9,116 张（26.8%）没有任何已决记录。若把两者混用，频率会被高估约 36%。数据字典与 ADR-0002 记录了该决策。")
           )),
      card(card_header("抽样代表性"),
           card_body(
             if (!is.null(rep_tab)) DTOutput("rep_table") else tags$p("待生成"),
             tags$p(class = "note mt-2", "样本在报案率、曝光、车龄、驾龄与奖惩系数上与全量基本一致；分层抽样保证训练/测试的报案与已决结构相同。")
           ))
    ),
    card(card_header("预处理与审计摘录"),
         card_body(
           tags$ul(
             tags$li("剔除 Exposure > 1 的 1,224 行；ClaimNb > 4 的 9 行缩尾为 4。"),
             tags$li("保费因子统一转为因子；新增 veh_age_group、driv_age_group、bm_group 与 log_density。"),
             tags$li("赔付表按 IDpol 合并；195 个赔案 IDpol 不在保单表，按设计丢弃并在日志中记录。"),
             tags$li("原始数据 36.3 MB，处理后 8.13 MB + 0.45 MB，满足课程 10 MB 限制。")
           ),
           tags$p(class = "note", "完整清洗日志见 data/processed/preprocess_log.txt；审计脚本 _audit_full.R 可复现全部计数。")
         ))
  ),

  nav_panel("探索", icon = bs_icon("bar-chart-line"),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("索赔次数分布"),
           card_body(tags$img(src = "fig/01_claim_count_dist.png", style = "width:100%"),
                     tags$div(class = "fig-cap", "绝大多数保单一年零赔案；次数分布高度右偏，是泊松/NB 建模的直接动机。"))),
      card(card_header("曝光分布"),
           card_body(tags$img(src = "fig/02_exposure_hist.png", style = "width:100%"),
                     tags$div(class = "fig-cap", "Exposure 是保单在保时间；频率建模必须以 log(Exposure) 作 offset，否则短保单会被系统性高估。"))),
      card(card_header("地区与频率"),
           card_body(tags$img(src = "fig/03_freq_by_area.png", style = "width:100%"),
                     tags$div(class = "fig-cap", "地区间赔付频率差异显著，但样本量小的地区估计不稳定，后续用贝叶斯收缩处理。"))),
      card(card_header("驾龄与频率"),
           card_body(tags$img(src = "fig/04_freq_by_drivage.png", style = "width:100%"),
                     tags$div(class = "fig-cap", "年轻驾驶人风险明显更高；频率随驾龄上升而下降，之后趋于平缓。"))),
      card(card_header("车龄与频率"),
           card_body(tags$img(src = "fig/05_freq_by_vehage.png", style = "width:100%"),
                     tags$div(class = "fig-cap", "车龄的影响较弱且非单调；新车与老车各有不同的风险形态。"))),
      card(card_header("奖惩系数"),
           card_body(tags$img(src = "fig/06_freq_by_bonusmalus.png", style = "width:100%"),
                     tags$div(class = "fig-cap", "奖惩系数（BonusMalus）是最强的单一风险信号：系数越高，历史赔付越多、未来频率也越高。"))),
      card(card_header("燃料与功率"),
           card_body(tags$img(src = "fig/07_freq_by_gas_power.png", style = "width:100%"),
                     tags$div(class = "fig-cap", "柴油车与高功率车的频率略高；功率的效应在控制其他因子后减弱。"))),
      card(card_header("赔付金额"),
           card_body(tags$img(src = "fig/08_severity_hist.png", style = "width:100%"),
                     tags$div(class = "fig-cap", "赔款金额跨越三个数量级；对数刻度下才接近可建模的形态，尾部单笔可达百万元。"))),
      card(card_header("地区与强度"),
           card_body(tags$img(src = "fig/09_severity_by_area.png", style = "width:100%"),
                     tags$div(class = "fig-cap", "地区同时影响频率与强度；定价时两者分别进入模型，避免把频率差异误当金额差异。"))),
      card(card_header("探索结论"),
           card_body(
             tags$ul(
               tags$li("零膨胀：约 96% 的保单一年内没有已决赔案，泊松的方差假设明显过紧，NB 是必要的扩展。"),
               tags$li("暴露：Exposure 必须进入 offset；直接比较原始次数会把短保单的 frequency 高估。"),
               tags$li("最强信号：BonusMalus 与地区，其次为车辆功率与驾驶人年龄；车龄与燃料的边际效应较弱。"),
               tags$li("金额：跨三个数量级且右尾厚，先缩尾再建模，尾部用大额附加覆盖。")
             ),
             tags$p(class = "note", "这些观察直接决定了后续模型阶梯：先频率、再强度、最后纯保费与分层。")
           ))
    )
  ),

  nav_panel("模型", icon = bs_icon("diagram-3"),
    navset_pill(
      nav_panel("频率",
        layout_columns(
          col_widths = c(5, 7),
          card(card_header("模型比较（训练集）"),
               card_body(
                 if (!is.null(cmp_train)) DTOutput("cmp_table") else tags$p("待生成"),
                 tags$p(class = "note mt-2", "NB 的 AIC 比泊松低约 56.7，说明过度分散显著；但样本外偏差二者几乎持平，NB 主要改善区间估计而非点预测。Gamma 与 log-normal 的 AIC 不可直接比较，强度模型改用样本外 MAE 与对数得分。")
               )),
          fig_card("关键系数（发生率比 IRR）", "fig/15_coef_forest.png",
                   "以 IRR 表示；1 为基准。奖惩系数每升一档，赔付频率显著上升。")
        ),
        card(card_header("完整系数表"),
             card_body(DTOutput("coef_nb_table")))
      ),
      nav_panel("强度",
        layout_columns(
          col_widths = c(6, 6),
          card(card_header("Gamma 与 log-normal"),
               card_body(
                 tags$table(class = "table table-sm",
                   tags$thead(tags$tr(tags$th("指标"), tags$th("Gamma"), tags$th("log-normal"))),
                   tags$tbody(
                     tags$tr(tags$td("测试 MAE（元）"), tags$td("1,259.7"), tags$td("1,316.2")),
                     tags$tr(tags$td("测试 RMSE（元）"), tags$td("2,750.9"), tags$td("2,752.0")),
                     tags$tr(tags$td("对数得分"), tags$td("-8.60"), tags$td("-8.37")),
                     tags$tr(tags$td("AIC"), tags$td("不可比"), tags$td("不可比"))
                   )),
                 tags$p(class = "note", "两者分布假设不同，AIC 不可直接比较；样本外 Gamma 的 MAE 更低，但 log-normal 的对数得分略优。主模型保留 Gamma：均值拟合更稳，且与 Tweedie 的方差假设一致。")
               )),
          fig_card("残差诊断", "fig/17_severity_qq.png",
                   "主体贴合，尾部略厚；这正是需要缩尾与大额附加的原因。")
        ),
        card(card_header("强度模型系数"),
             card_body(DTOutput("coef_gamma_table")))
      ),
      nav_panel("出险分类",
        layout_columns(
          col_widths = c(6, 6),
          card(card_header("ROC 与 PR"),
               card_body(
                 tags$img(src = "fig/12_roc_pr.png", style = "width:100%"),
                 tags$div(class = "fig-cap", sprintf("AUC %.3f，PR-AUC %.3f。案件稀疏，PR 曲线更能反映核保筛选价值。", getv(val, "AUC", .605), getv(val, "PR-AUC", .078))),
                 tags$p(class = "note", "AUC 0.61 属于弱到中等区分能力。车险出险本身随机性高，单靠静态因子难以做到强区分；报告将其定位为辅助筛选而非拒保依据。")
               )),
          card(card_header("阈值与混淆矩阵"),
               card_body(
                 sliderInput("threshold", "报案概率阈值", min = 0.01, max = 0.20, value = 0.0498, step = 0.001),
                 verbatimTextOutput("conf_text"),
                 tags$p(class = "note", "阈值下调会提高召回但增加误报；教学演示默认取约登指数最优点。")
               ))
        ),
        layout_columns(
          col_widths = c(6, 6),
          fig_card("校准", "fig/13_calibration.png",
                   "十分位预测均值与实际报案率基本落在对角线上，Brier 0.047。"),
          card(card_header("分类系数"),
               card_body(DTOutput("coef_logit_table")))
        )
      ),
      nav_panel("纯保费",
        layout_columns(
          col_widths = c(6, 6),
          fig_card("两种定价路径", "fig/19_tweedie_vs_compound.png",
                   sprintf("Spearman %.3f：组合模型与 Tweedie 对谁更贵的判断高度一致，差异集中在零赔付处理。", getv(val, "组合-Tweedie Spearman", .684))),
          fig_card("纯保费分布", "fig/16_premium_hist.png",
                   "预测纯保费呈明显长尾；高风险保单数量少但贡献近一半赔款。")
        ),
        card(card_header("模型阶梯与选择"),
             card_body(
               tags$table(class = "table table-sm",
                 tags$thead(tags$tr(tags$th("层级"), tags$th("模型"), tags$th("作用"), tags$th("结论"))),
                 tags$tbody(
                   tags$tr(tags$td("频率"), tags$td("Poisson → NB"), tags$td("每张保单的赔案次数"), tags$td("NB 处理过度分散；样本外点预测与泊松持平，保留 NB 作为主模型")),
                   tags$tr(tags$td("强度"), tags$td("Gamma / log-normal"), tags$td("每次赔案金额"), tags$td("Gamma 的 MAE 更低；log-normal 对数得分略优")),
                   tags$tr(tags$td("分类"), tags$td("Logistic → cloglog + offset"), tags$td("是否报案"), tags$td("AUC 0.605 → 0.634；Platt 校准后概率可用，但只做辅助筛选")),
                   tags$tr(tags$td("纯保费"), tags$td("Tweedie / 组合"), tags$td("零膨胀与金额一次建模"), tags$td("组合原始 Gini 0.469；Tweedie 0.441，作同目标对照")),
                   tags$tr(tags$td("扩展"), tags$td("Bayesian 收缩"), tags$td("小地区估计稳定"), tags$td("见“贝叶斯”页；用于解释而非替代主模型"))
                 ))
             ))
      )
    )
  ),

  nav_panel("分层", icon = bs_icon("layers"),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("五档风险分层（5 折 OOF，主口径）"),
           card_body(DTOutput("tier_cv_table"),
                     tags$p(class = "note mt-2", "用 out-of-fold 预测切分，避免单次切分把极端赔款集中在某一档。E 档成本是 A 档的 5.82 倍，E 档贡献 44.4% 的总赔付。"))),
      card(card_header("档位成本（OOF）"),
           card_body(tags$img(src = "fig/24_tier_cv.png", style = "width:100%"),
                     tags$div(class = "fig-cap", "频率分数五档在 OOF 上严格单调；A 84、B 109、C 138、D 161、E 489 元/保单年，E/A 5.82。档位用于核保分流，纯保费保持连续。"))),
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("OOF Lorenz 曲线"),
           card_body(tags$img(src = "fig/25_lorenz_cv.png", style = "width:100%"),
                     tags$div(class = "fig-cap", sprintf("OOF Gini %.3f；前 10%% 保单覆盖 %.1f%% 赔款。", getv(cvstrat, "Gini(OOF, pooled)", 0.297), getv(cvstrat, "Top10%赔付捕获", 35.4))))) ,
      card(card_header("单次 70/30 切分（对照）"),
           card_body(tags$img(src = "fig/10_lorenz.png", style = "width:100%"),
                     tags$div(class = "fig-cap", "单次切分 Gini 0.469、Top10% 捕获 47.4%，明显高于 OOF；原因是测试集集中了 130 万元等极端赔款，不能作为 headline。")))
    ),
    card(card_header("十分位明细（OOF）"),
         card_body(DTOutput("decile_cv_table"))),
    card(card_header("单次切分档位（对照）"),
         card_body(DTOutput("tier_table")))
  ),

  nav_panel("报价模拟", icon = bs_icon("calculator"),
    layout_columns(
      col_widths = c(4, 8),
      card(card_header("保单画像"),
           card_body(
             layout_columns(
               col_widths = c(6, 6),
               selectInput("area", "地区（Area）", choices = levels_list$Area, selected = "C"),
               selectInput("region", "大区（Region）", choices = levels_list$Region,
                           selected = names(sort(table(freq$Region), decreasing = TRUE))[1]),
               selectInput("veh_power", "车辆功率", choices = levels_list$VehPower,
                           selected = names(sort(table(freq$VehPower), decreasing = TRUE))[1]),
               selectInput("veh_brand", "车辆品牌", choices = levels_list$VehBrand,
                           selected = names(sort(table(freq$VehBrand), decreasing = TRUE))[1]),
               selectInput("veh_gas", "燃料", choices = levels_list$VehGas, selected = "Regular"),
               numericInput("veh_age", "车龄（年）", value = 6, min = 0, max = 40, step = 1),
               numericInput("driv_age", "驾驶人年龄", value = 40, min = 18, max = 90, step = 1),
               numericInput("bonus_malus", "奖惩系数 BonusMalus", value = 50, min = 0, max = 150, step = 5),
               numericInput("density", "地区人口密度（人/平方公里）", value = 500, min = 1, max = 50000, step = 50)
             ),
             tags$p(class = "note", "调整奖惩系数与驾驶人年龄，观察纯保费如何变化；其他因子保持当前取值。")
           )),
      card(card_header("报价结果"),
           card_body(
             uiOutput("quote_cards"),
             tags$div(class = "mt-3", uiOutput("quote_note")),
             plotOutput("sens_plot", height = "260px")
           ))
    ),
    card(card_header("报价规则"),
         card_body(
           tags$p("建议保费 = 纯保费 × 费用附加 1.25 × 安全边际 1.08 = 纯保费 × 1.35。"),
           tags$p(class = "note", "纯保费先按频率×强度估计主体赔款，再乘以全样本大额赔款附加系数（约 1.50），以覆盖缩尾之外的极端赔案。费用附加覆盖渠道、管理与税费；安全边际覆盖参数与模型不确定性。两者均为教学假设，真实精算需按公司费用结构与资本要求校准。")
         ))
  ),

  nav_panel("贝叶斯", icon = bs_icon("graph-up-arrow"),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("地区效应的部分池化"),
           card_body(
             if (!is.null(bayes_region)) DTOutput("bayes_table") else tags$p("贝叶斯脚本尚未运行，待生成。"),
             tags$p(class = "note mt-2", "小样本地区的极大似然估计方差大；贝叶斯收缩把地区效应拉向全局均值，样本越小的地区收缩越强。可信度 Z 接近 1 表示该地区数据充足、后验更接近原始估计。这是“稳定报价”与“保留地区差异”之间的取舍。")
           )),
      card(card_header("收缩效果"),
           card_body(
             if (file.exists(file.path(ROOT, "figures", "21_shrinkage_region.png")))
               tags$img(src = "fig/21_shrinkage_region.png", style = "width:100%")
             else tags$p("待生成"),
             tags$div(class = "fig-cap", "横轴为频率模型地区系数，纵轴为贝叶斯后验均值；偏离对角线越远，收缩越强。"))),
    ),
    card(card_header("贝叶斯与 GLM 对比"),
         card_body(
           if (!is.null(bayes_vs)) DTOutput("bayes_vs_table") else tags$p("待生成")
         ))
  ),

  nav_panel("评估", icon = bs_icon("clipboard-check"),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("核心指标"),
           card_body(DTOutput("val_table"),
                     tags$p(class = "note mt-2", "单次 70/30 留出测试集口径；用于对照交叉验证，不作为主指标。"))),
      card(card_header("5 折交叉验证"),
           card_body(DTOutput("cv_table"),
                     tags$p(class = "note mt-2", "按报案×已决分层分折，避免稀疏事件在折间分布失衡。"))
      )
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Bootstrap 95% 区间（200 次）"),
           card_body(DTOutput("boot_table"))),
      card(card_header("稳健性"),
           card_body(DTOutput("rob_table"),
                     tags$div(class = "fig-cap", "缩尾分位与 Tweedie p 改变时，Gini 与排序相关性保持稳定。")))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("非线性扩展检查"),
           card_body(DTOutput("nonlin_table"),
                     tags$p(class = "note mt-2", "GAM 平滑项带来的提升很小；主模型保持可解释的 GLM，GAM 作为稳健性证据。"))),
      card(card_header("稳健性图"),
           card_body(tags$img(src = "fig/20_robustness.png", style = "width:100%")))
    ),
    card(card_header("排序口径对照"),
         card_body(
           if (!is.null(rank_cmp)) DTOutput("rank_table") else tags$p("待生成"),
           tags$p(class = "note mt-2", "Gini 与 Top10% 不必同向：频率单独在全局排序上略好，组合纯保费的尾部捕获更高。分层用于核保沟通，因此保留组合口径；这是报告需要如实解释的取舍，而不是把 0.469 当作模型能力。")
         ))
  ),

  nav_panel("关于", icon = bs_icon("info-circle"),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("方法路线"),
           card_body(
             tags$ol(
               tags$li("数据审计：区分“报案”与“已决赔案”，避免频率高估。"),
               tags$li("探索性分析：次数、金额、地区、奖惩系数与账龄结构。"),
               tags$li("模型阶梯：Poisson/NB 频率、Gamma/log-normal 强度、logistic 分类、Tweedie 纯保费。"),
               tags$li("样本外评估：70/30 分层切分、5 折交叉验证、200 次 bootstrap、缩尾与 p 值稳健性。"),
               tags$li("风险分层与报价：五分位档位、Lorenz/Gini、提升曲线与报价乘数。"),
               tags$li("贝叶斯收缩：小地区效应的部分池化，作为稳定性改进。")
             ),
             tags$p(class = "note", "所有模型均以课程模型为基线；扩展模型只在基线之上做增量，不替代基线。")
           )),
      card(card_header("局限与边界"),
           card_body(
             tags$ul(
               tags$li("数据为法国车险组合，地区、车型与国内结构不同，不能直接迁移费率。"),
               tags$li("静态因子无法捕捉驾驶行为；AUC 0.61 说明个体区分能力有限。"),
               tags$li("大额赔款尾部厚，聚合赔付率在有限测试集内会被单笔赔案主导；排序指标更稳定。"),
               tags$li("报价乘数为教学假设，未经过监管或公司费率委员会校准。")
             ),
             tags$p(class = "note", "本项目仅用于同济大学《统计分析与建模》课程演示，不构成保险建议。")
           ))
    ),
    card(card_header("复现"),
         card_body(
           tags$p("代码与数据：GitHub 仓库（提交时附链接）。运行顺序：01_preprocess.R → 02_eda.R → 03_modeling.R → 04_validation.R → 05_bayesian.R → shiny::runApp('app')。"),
           tags$p(class = "note", "R 4.6.1；依赖 tidyverse、MASS、pROC、mgcv、shiny、bslib、DT、ggplot2。")
         ))
  )
)

# ---------- Server ----------
server <- function(input, output, session) {

  output$rep_table <- renderDT({
    req(rep_tab)
    d <- rep_tab
    d$full <- fmt_metric(d$full)
    d$sample <- fmt_metric(d$sample)
    d$full[d$indicator == "报案率(%)"] <- sprintf("%.2f", rep_tab$full[rep_tab$indicator == "报案率(%)"])
    d$sample[d$indicator == "报案率(%)"] <- sprintf("%.2f", rep_tab$sample[rep_tab$indicator == "报案率(%)"])
    datatable(d, rownames = FALSE, colnames = c("指标", "全量", "样本"),
              options = list(dom = "t", pageLength = 8))
  })

  output$cmp_table <- renderDT({
    req(cmp_train)
    d <- cmp_train[, c("model", "family", "target", "n", "AIC", "extra")]
    map <- c(Poisson = "泊松", NB = "负二项", Gamma = "Gamma",
             `log-normal` = "对数正态", binomial = "Logistic",
             Tweedie = "Tweedie")
    d$model <- unname(map[match(d$family, names(map))])
    d$target <- c("已决赔案数" = "赔案数", "单次赔付金额" = "单次金额",
                  "是否报案" = "是否出险", "已付赔款/曝光" = "纯保费")[d$target]
    d$n <- fmt_int(d$n)
    d$AIC <- ifelse(is.na(d$AIC), "NA",
                    format(round(d$AIC, 1), big.mark = ",", trim = TRUE, nsmall = 1))
    datatable(d, rownames = FALSE,
              colnames = c("模型", "分布", "目标", "样本量", "AIC", "说明"),
              options = list(dom = "t", pageLength = 6, autoWidth = TRUE))
  })

  output$coef_nb_table <- renderDT({
    req(coef_nb)
    d <- coef_nb
    d$IRR <- sprintf("%.3f", exp(d$estimate))
    d$`95%下限` <- sprintf("%.3f", exp(d$conf_low))
    d$`95%上限` <- sprintf("%.3f", exp(d$conf_high))
    datatable(d[, c("term", "IRR", "95%下限", "95%上限")], rownames = FALSE,
              colnames = c("变量", "IRR", "95% 下限", "95% 上限"),
              options = list(pageLength = 10, scrollX = TRUE))
  })

  output$coef_logit_table <- renderDT({
    req(coef_logit)
    d <- coef_logit
    d$OR <- sprintf("%.3f", exp(d$estimate))
    d$`95%下限` <- sprintf("%.3f", exp(d$conf_low))
    d$`95%上限` <- sprintf("%.3f", exp(d$conf_high))
    datatable(d[, c("term", "OR", "95%下限", "95%上限")], rownames = FALSE,
              colnames = c("变量", "优势比", "95% 下限", "95% 上限"),
              options = list(pageLength = 10, scrollX = TRUE))
  })

  output$coef_gamma_table <- renderDT({
    req(coef_gamma)
    d <- coef_gamma
    d$`exp(系数)` <- sprintf("%.3f", exp(d$estimate))
    d$`95%下限` <- sprintf("%.3f", exp(d$conf_low))
    d$`95%上限` <- sprintf("%.3f", exp(d$conf_high))
    d$p_value <- fmt_p(d$p_value)
    datatable(d[, c("term", "exp(系数)", "95%下限", "95%上限", "p_value")],
              rownames = FALSE,
              colnames = c("变量", "exp(系数)", "95% 下限", "95% 上限", "p 值"),
              options = list(pageLength = 10, scrollX = TRUE))
  })

  output$conf_text <- renderText({
    req(test_pred)
    p <- test_pred$pred_p_claim
    y <- test_pred$claim_occurred
    pred <- p >= input$threshold
    tp <- sum(pred & y == 1); fp <- sum(pred & y == 0)
    fn <- sum(!pred & y == 1); tn <- sum(!pred & y == 0)
    prec <- if ((tp + fp) > 0) tp / (tp + fp) else NA
    rec <- tp / (tp + fn)
    sprintf("TP %d | FP %d | FN %d | TN %d\n精确率 %.3f | 召回率 %.3f\n预测阳性率 %.1f%%（实际 %.1f%%）",
            tp, fp, fn, tn, prec, rec, mean(pred) * 100, mean(y) * 100)
  })

  output$tier_cv_table <- renderDT({
    req(tiers_cv)
    d <- tiers_cv
    d$n <- fmt_int(d$n)
    d$pred_pp <- round(d$pred_pp, 0)
    d$obs_cost <- round(d$obs_cost, 0)
    d$obs_body_cost <- round(d$obs_body_cost, 0)
    d$loss_share <- sprintf("%.1f%%", d$loss_share * 100)
    d$avg_claim_rate <- sprintf("%.1f%%", d$avg_claim_rate * 100)
    d$lift <- sprintf("%.2f", d$lift)
    datatable(d[, c("tier", "n", "pred_pp", "obs_cost", "obs_body_cost",
                    "loss_share", "avg_claim_rate", "lift")],
              rownames = FALSE,
              colnames = c("档位", "保单数", "预测纯保费", "实测成本", "主体成本",
                           "赔付占比", "已决赔付率", "提升"),
              options = list(dom = "t", pageLength = 5, autoWidth = TRUE,
                             columnDefs = list(list(width = "92px", targets = 0))))
  })

  output$decile_cv_table <- renderDT({
    req(deciles_cv)
    d <- deciles_cv
    d$n <- fmt_int(d$n)
    d$exposure <- round(d$exposure, 0)
    d$pred_pp <- round(d$pred_pp, 0)
    d$pred_rate <- sprintf("%.1f%%", d$pred_rate * 100)
    d$obs_cost <- round(d$obs_cost, 0)
    d$obs_body_cost <- round(d$obs_body_cost, 0)
    d$loss_share <- sprintf("%.1f%%", d$loss_share * 100)
    d$lift <- sprintf("%.2f", d$lift)
    datatable(d[, c("decile", "n", "exposure", "pred_pp", "pred_rate", "obs_cost",
                    "obs_body_cost", "loss_share", "lift")],
              rownames = FALSE,
              colnames = c("十分位", "保单数", "暴露", "预测纯保费", "预测赔付率",
                           "实测成本", "主体成本", "赔付占比", "提升"),
              options = list(pageLength = 10, scrollX = TRUE))
  })

  output$tier_table <- renderDT({
    req(tiers)
    d <- tiers
    d$n <- fmt_int(d$n)
    d$pred_pp <- round(d$pred_pp, 0)
    d$obs_cost <- round(d$obs_cost, 0)
    d$obs_body_cost <- round(d$obs_body_cost, 0)
    d$loss_share <- sprintf("%.1f%%", d$loss_share * 100)
    d$avg_claim_rate <- sprintf("%.1f%%", d$avg_claim_rate * 100)
    d$lift <- sprintf("%.2f", d$lift)
    datatable(d[, c("tier", "n", "pred_pp", "obs_cost", "obs_body_cost",
                    "loss_share", "avg_claim_rate", "lift")],
              rownames = FALSE,
              colnames = c("档位", "保单数", "预测纯保费", "实测成本", "主体成本",
                           "赔付占比", "已决赔付率", "提升"),
              options = list(dom = "t", pageLength = 5, autoWidth = TRUE,
                             columnDefs = list(list(width = "92px", targets = 0))))
  })

  output$decile_table <- renderDT({
    req(deciles)
    d <- deciles
    d$n <- fmt_int(d$n)
    d$exposure <- round(d$exposure, 0)
    d$pred_pp <- round(d$pred_pp, 0)
    d$pred_rate <- sprintf("%.1f%%", d$pred_rate * 100)
    d$obs_cost <- round(d$obs_cost, 0)
    d$obs_body_cost <- round(d$obs_body_cost, 0)
    d$loss_share <- sprintf("%.1f%%", d$loss_share * 100)
    d$lift <- sprintf("%.2f", d$lift)
    datatable(d[, c("decile", "n", "exposure", "pred_pp", "pred_rate", "obs_cost",
                    "obs_body_cost", "loss_share", "lift")],
              rownames = FALSE,
              colnames = c("十分位", "保单数", "暴露", "预测纯保费", "预测赔付率",
                           "实测成本", "主体成本", "赔付占比", "提升"),
              options = list(pageLength = 10, scrollX = TRUE))
  })

  output$bayes_table <- renderDT({
    req(bayes_region)
    d <- bayes_region
    d2 <- data.frame(
      Region = d$Region,
      policies = fmt_int(d$policies),
      claims = fmt_int(d$Y),
      raw_rate = fmt_pct(d$raw, 2),
      Z = formatC(d$Z, format = "f", digits = 3),
      post_rate = fmt_pct(d$post, 2),
      ci = paste0(fmt_pct(d$ci_low, 2), " – ", fmt_pct(d$ci_high, 2)),
      shrink = sprintf("%+.1f%%", d$shrink_pct),
      stringsAsFactors = FALSE
    )
    datatable(d2, rownames = FALSE,
              colnames = c("地区", "保单数", "赔案数", "原始赔付率", "可信度 Z",
                           "后验赔付率", "95% 区间", "收缩幅度"),
              options = list(pageLength = 8, scrollX = TRUE))
  })

  output$bayes_vs_table <- renderDT({
    req(bayes_vs)
    d <- data.frame(
      Region = bayes_vs$Region,
      post_rate = fmt_pct(bayes_vs$post, 2),
      glm_rate = fmt_pct(bayes_vs$glm_rate, 2),
      stringsAsFactors = FALSE
    )
    datatable(d, rownames = FALSE,
              colnames = c("地区", "贝叶斯后验", "NB 模型地区相对率"),
              options = list(pageLength = 8, scrollX = TRUE))
  })

  output$val_table <- renderDT({
    req(val)
    d <- val
    d$value <- fmt_metric(d$value, 3)
    d$value[d$item == "Top10%赔付捕获率"] <- sprintf("%.1f%%", as.numeric(val$value[val$item == "Top10%赔付捕获率"]))
    datatable(d, rownames = FALSE,
              colnames = c("指标", "数值"),
              options = list(dom = "t", pageLength = 20, scrollX = TRUE))
  })

  output$cv_table <- renderDT({
    req(cv)
    d <- cv
    d$value <- fmt_metric(d$value, 3)
    d$value[d$item == "Top10%捕获(5折均值)"] <- sprintf("%.1f%%", as.numeric(cv$value[cv$item == "Top10%捕获(5折均值)"]) * 100)
    datatable(d, rownames = FALSE,
              colnames = c("指标", "数值"),
              options = list(dom = "t", pageLength = 10))
  })

  output$boot_table <- renderDT({
    req(boot)
    d <- boot
    for (nm in c("estimate", "ci_low", "ci_high")) d[[nm]] <- fmt_metric(d[[nm]], 3)
    datatable(d, rownames = FALSE,
              colnames = c("指标", "估计", "2.5%", "97.5%"),
              options = list(dom = "t", pageLength = 6))
  })

  output$rob_table <- renderDT({
    req(rob)
    d <- rob
    d$gini <- fmt_metric(d$gini, 3)
    d$spearman_vs_main <- fmt_metric(d$spearman_vs_main, 3)
    datatable(d, rownames = FALSE,
              colnames = c("情景", "Gini", "与主口径的 Spearman"),
              options = list(dom = "t", pageLength = 6))
  })

  output$nonlin_table <- renderDT({
    req(nonlin)
    d <- nonlin
    d$value <- fmt_metric(d$value, 3)
    datatable(d, rownames = FALSE,
              colnames = c("检查项", "数值"),
              options = list(dom = "t", pageLength = 8))
  })

  output$rank_table <- renderDT({
    req(rank_cmp)
    d <- rank_cmp
    d$gini <- sprintf("%.3f", d$gini)
    d$top10 <- sprintf("%.1f%%", d$top10)
    datatable(d, rownames = FALSE,
              colnames = c("样本", "排序依据", "Gini", "Top10% 捕获"),
              options = list(dom = "t", pageLength = 8, autoWidth = TRUE))
  })

  # 报价
  profile <- reactive({
    validate(need(input$driv_age >= 18, "驾驶人年龄需不小于 18 岁"))
    data.frame(
      Exposure = 1,
      Area = factor(input$area, levels = levels_list$Area),
      VehPower = factor(input$veh_power, levels = levels_list$VehPower),
      VehAge = input$veh_age, DrivAge = input$driv_age, BonusMalus = input$bonus_malus,
      veh_age_group = cut(input$veh_age, breaks = c(0, 2, 5, 8, 12, 20, Inf), right = FALSE,
                          labels = levels_list$veh_age_group),
      driv_age_group = cut(input$driv_age, breaks = c(0, 25, 35, 45, 55, 65, Inf), right = FALSE,
                           labels = levels_list$driv_age_group),
      bm_group = cut(input$bonus_malus, breaks = c(0, 50, 60, 70, 80, 90, 100, 120, 150, Inf),
                     right = TRUE, labels = levels_list$bm_group),
      VehBrand = factor(input$veh_brand, levels = levels_list$VehBrand),
      VehGas = factor(input$veh_gas, levels = levels_list$VehGas),
      log_density = log(max(input$density, 1)),
      Region = factor(input$region, levels = levels_list$Region)
    )
  })

  q <- reactive({
    quote_policy(models, profile(), TIER_BREAKS, models$load_large)
  })

  output$quote_cards <- renderUI({
    z <- q()
    pct <- mean(freq$pred_rate_final <= z$rate, na.rm = TRUE)
    col <- tier_color[z$tier]
    tagList(
      layout_columns(
        col_widths = c(6, 6),
        div(class = "metric",
            div(class = "lab", "预测赔付频率"),
            div(class = "val", sprintf("%.3f 次/年", z$rate)),
            div(class = "sub", sprintf("校准后报案概率 %.1f%%", z$p_claim * 100))),
        div(class = "metric",
            div(class = "lab", "平均赔付强度"),
            div(class = "val", sprintf("%s 元", format(round(z$severity), big.mark = ","))),
            div(class = "sub", "主体赔款，99% 缩尾口径"))
      ),
      layout_columns(
        col_widths = c(6, 6),
        div(class = "metric",
            div(class = "lab", "纯保费（含大额附加）"),
            div(class = "val", sprintf("%s 元", format(round(z$pp), big.mark = ","))),
            div(class = "sub", sprintf("主体 %.0f 元 × 大额附加 %.2f", z$pp_body, models$load_large))),
        div(class = "metric",
            div(class = "lab", "建议保费（×1.35）"),
            div(class = "val", sprintf("%s 元", format(round(z$suggested), big.mark = ","))),
            div(class = "sub", sprintf("组合平均 %.0f 元", PORT_AVG_PREM)))
      ),
      tags$div(class = "mt-2",
               tags$span(class = "badge-tier", style = sprintf("background:%s", col), z$tier),
               tags$span(class = "note ms-2", sprintf("按频率分数处于第 %.0f 百分位", pct * 100)),
               tags$span(class = "note ms-2", z$tier_action))
    )
  })

  output$quote_note <- renderUI({
    z <- q()
    msg <- if (identical(z$tier, "E 高风险")) {
      z$tier_action
    } else if (identical(z$tier, "D 中高")) {
      z$tier_action
    } else if (identical(z$tier, "A 低风险")) {
      z$tier_action
    } else {
      "中间档：保费按连续纯保费给出，档位只用于核保分流与相对排序。"
    }
    tags$p(class = "note", msg)
  })

  output$sens_plot <- renderPlot({
    z <- q()
    grid <- sensitivity_grid(models, profile(), TIER_BREAKS, models$load_large,
                             var = "BonusMalus", delta = c(-40, -30, -20, -10, 0, 10, 20, 30, 40))
    grid$current <- grid$delta == 0
    ggplot(grid, aes(x = factor(delta), y = suggested, fill = current)) +
      geom_col(width = 0.62) +
      geom_text(aes(label = comma(round(suggested))), vjust = -0.4, size = 3) +
      scale_fill_manual(values = c(`FALSE` = "#9CC7CE", `TRUE` = "#B23A48"), guide = "none") +
      scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.12))) +
      labs(x = "奖惩系数相对变化（%）", y = "建议保费（元/年）",
           title = "奖惩系数敏感性：同一画像下的保费区间") +
      theme_minimal(base_size = 11) +
      theme(panel.grid.minor = element_blank())
  })
}

shinyApp(ui, server)
