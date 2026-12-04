# ============================================================
# 09_finalize_v2.R
# 将 08_model_search.R 的结论固化为可交付的 v2 结果
#
# 产出：
#   results/models_v2.rds（全样本最终模型 + 频率分层切点）
#   results/v2_calibration_body.csv / v2_calibration_raw.csv
#   results/v2_ranking.csv
#   results/v2_tier_frequency.csv / v2_tier_breaks.csv
#   results/v2_classification_cv.csv / v2_classification_test.csv
#   results/v2_tail.csv
#   results/v2_model_search_summary.csv
#   results/finalize_v2_log.txt
# ============================================================

set.seed(20261203)
suppressPackageStartupMessages({
  library(dplyr); library(MASS); library(mgcv); library(pROC)
})

.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
.code_dir <- if (length(.script)) dirname(.script) else "code"
source(file.path(.code_dir, "00_paths.R"))
root <- project_root()
resdir <- file.path(root, "results")

sink(file.path(resdir, "finalize_v2_log.txt"), split = TRUE)
cat("================ v2 固化日志 ================\n")
cat("时间:", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n\n")

# ---------- 1. 数据 ----------
freq <- read.csv(file.path(root, "data", "processed", "freq_sample.csv"), stringsAsFactors = FALSE)
claims <- read.csv(file.path(root, "data", "processed", "claims_sample.csv"), stringsAsFactors = FALSE)
prep_freq <- function(d) {
  d$Area <- factor(d$Area); d$VehPower <- factor(d$VehPower)
  d$VehBrand <- factor(d$VehBrand)
  d$VehGas <- factor(d$VehGas, levels = c("Regular", "Diesel"))
  d$Region <- factor(d$Region)
  d$driv_age_group <- factor(d$driv_age_group,
                             levels = c("<25", "25-35", "35-45", "45-55", "55-65", "65+"))
  d$veh_age_group <- cut(d$VehAge, breaks = c(0, 2, 5, 8, 12, 20, Inf), right = FALSE,
                         labels = c("0-2", "2-5", "5-8", "8-12", "12-20", "20+"))
  d$bm_group <- cut(d$BonusMalus, breaks = c(0, 50, 60, 70, 80, 90, 100, 120, 150, Inf),
                    right = TRUE,
                    labels = c("<=50", "50-60", "60-70", "70-80", "80-90",
                               "90-100", "100-120", "120-150", "150+"))
  d
}
freq <- prep_freq(freq); claims <- prep_freq(claims)
body_win <- claims %>% group_by(IDpol) %>% summarise(total_claim_win = sum(ClaimAmount_win), .groups = "drop")
freq <- left_join(freq, body_win, by = "IDpol")
freq$total_claim_win[is.na(freq$total_claim_win)] <- 0

split <- readRDS(file.path(resdir, "split.rds"))
freq_tr <- freq[split$train, ]; freq_te <- freq[split$test, ]
claims_tr <- claims[claims$IDpol %in% freq_tr$IDpol, ]
claims_te <- claims[claims$IDpol %in% freq_te$IDpol, ]
ms <- readRDS(file.path(resdir, "models_search.rds"))
cv <- readRDS(file.path(resdir, "cv_pred.rds"))
test_pred <- readRDS(file.path(resdir, "test_predictions.rds"))
stopifnot(nrow(cv) == nrow(freq))

load_full  <- sum(claims$ClaimAmount) / sum(claims$ClaimAmount_win)
load_train <- sum(claims_tr$ClaimAmount) / sum(claims_tr$ClaimAmount_win)
cat("load_full", round(load_full, 4), " load_train", round(load_train, 4), "\n")
cat("test raw/win", round(sum(freq_te$total_claim) / sum(freq_te$total_claim_win), 4), "\n\n")

# ---------- 2. 指标函数 ----------
gini_u <- function(pred, loss) {
  o <- order(pred, decreasing = TRUE)
  cum <- cumsum(loss[o]) / sum(loss); n <- seq_along(loss) / length(loss)
  2 * sum(diff(c(0, n)) * (head(c(0, cum), -1) + tail(c(0, cum), -1)) / 2) - 1
}
gini_w <- function(pred, loss, w) {
  o <- order(pred, decreasing = TRUE)
  cum <- cumsum((w * loss)[o]) / sum(w * loss); cw <- cumsum(w[o]) / sum(w)
  2 * sum(diff(c(0, cw)) * (head(c(0, cum), -1) + tail(c(0, cum), -1)) / 2) - 1
}
top_policy <- function(pred, loss, frac = 0.1) {
  o <- order(pred, decreasing = TRUE); k <- ceiling(length(pred) * frac)
  sum(loss[o][1:k]) / sum(loss)
}
top_expo <- function(pred, loss, expo, frac = 0.1) {
  o <- order(pred, decreasing = TRUE); cw <- cumsum(expo[o]) / sum(expo)
  k <- which(cw >= frac)[1]; sum(loss[o][1:k]) / sum(loss)
}
decile_tab <- function(pred, loss, expo, n = 10) {
  d <- data.frame(pred = pred, loss = loss, expo = expo)
  total_loss <- sum(d$loss)
  d$bin <- dplyr::ntile(d$pred, n)
  d %>% group_by(bin) %>% summarise(
    n = n(), exposure = sum(expo),
    pred_pp = weighted.mean(pred, expo),
    obs_cost = sum(loss) / sum(expo),
    ratio = obs_cost / weighted.mean(pred, expo),
    loss_share = sum(loss) / total_loss,
    .groups = "drop")
}
cal_ratio <- function(pred, loss, expo) sum(pred * expo) / sum(loss)
auc_safe <- function(y, p) as.numeric(pROC::auc(pROC::roc(y, p, quiet = TRUE)))
cls_metrics <- function(y, p) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  b <- mean((p - y)^2)
  cal <- glm(y ~ qlogis(p), family = binomial)
  o <- order(p, decreasing = TRUE)
  k5 <- ceiling(0.05 * length(p)); k10 <- ceiling(0.1 * length(p))
  data.frame(auc = auc_safe(y, p), brier = b,
             cal_intercept = unname(coef(cal)[1]), cal_slope = unname(coef(cal)[2]),
             precision_top5 = mean(y[o][1:k5]), recall_top5 = sum(y[o][1:k5]) / sum(y),
             precision_top10 = mean(y[o][1:k10]), recall_top10 = sum(y[o][1:k10]) / sum(y))
}

# ---------- 3. 训练集模型（已在 08 拟合）测试预测 ----------
freq_te$rate_nb <- as.numeric(predict(ms$m_nb, newdata = freq_te, type = "response")) / freq_te$Exposure
freq_te$sev_gamma <- as.numeric(predict(ms$m_gamma, newdata = freq_te, type = "response"))
freq_te$body <- freq_te$rate_nb * freq_te$sev_gamma
freq_te$body_raw_train <- freq_te$body * load_train
freq_te$body_raw_full <- freq_te$body * load_full
freq_te$p_logit <- as.numeric(predict(ms$m_logit, newdata = freq_te, type = "response"))
freq_te$p_logit_off <- as.numeric(predict(ms$m_logit_off, newdata = freq_te, type = "response"))
freq_te$p_cloglog <- as.numeric(predict(ms$m_cloglog, newdata = freq_te, type = "response"))
freq_te$pp_tw_win <- as.numeric(predict(ms$m_tw_win, newdata = freq_te, type = "response")) / freq_te$Exposure
freq_te$pp_tw_raw <- as.numeric(predict(ms$m_tw_raw, newdata = freq_te, type = "response")) / freq_te$Exposure
freq_te$rate_pois <- as.numeric(predict(ms$m_pois, newdata = freq_te, type = "response")) / freq_te$Exposure
freq_te$rate_gam <- as.numeric(predict(ms$m_gam_nb, newdata = freq_te, type = "response")) / freq_te$Exposure
freq_te$rate_int <- as.numeric(predict(ms$m_nb_int, newdata = freq_te, type = "response")) / freq_te$Exposure

# OOF 主体/附加预测（旧 cv_pred 是 NB × Gamma × 全样本 load）
freq$body_cv <- cv$pred_rate_nb * cv$pred_sev
freq$body_raw_cv_full <- cv$pred_pp_nb

# ---------- 4. 主体赔款十分位校准（OOF + 测试） ----------
cal_body <- rbind(
  transform(decile_tab(cv$pred_rate_nb * cv$pred_sev, freq$total_claim_win, freq$Exposure),
            set = "OOF", model = "组合 NB×Gamma（主体）"),
  transform(decile_tab(freq_te$body, freq_te$total_claim_win, freq_te$Exposure),
            set = "Test", model = "组合 NB×Gamma（主体）")
)[, c("set", "model", "bin", "n", "exposure", "pred_pp", "obs_cost", "ratio", "loss_share")]
write.csv(cal_body, file.path(resdir, "v2_calibration_body.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(cal_body[cal_body$set == "OOF", ])

# ---------- 5. 原始赔款十分位校准（含大额附加） ----------
cal_raw <- rbind(
  transform(decile_tab(cv$pred_pp_nb, freq$total_claim, freq$Exposure),
            set = "OOF", model = "组合（全样本附加 1.497）"),
  transform(decile_tab(freq_te$body_raw_train, freq_te$total_claim, freq_te$Exposure),
            set = "Test", model = "组合（训练集附加 1.196）"),
  transform(decile_tab(freq_te$body_raw_full, freq_te$total_claim, freq_te$Exposure),
            set = "Test", model = "组合（全样本附加 1.497）"),
  transform(decile_tab(freq_te$pp_tw_win, freq_te$total_claim, freq_te$Exposure),
            set = "Test", model = "Tweedie 缩尾目标"),
  transform(decile_tab(freq_te$pp_tw_raw, freq_te$total_claim, freq_te$Exposure),
            set = "Test", model = "Tweedie 原始目标")
)[, c("set", "model", "bin", "n", "exposure", "pred_pp", "obs_cost", "ratio", "loss_share")]
write.csv(cal_raw, file.path(resdir, "v2_calibration_raw.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(cal_raw[cal_raw$model == "组合（全样本附加 1.497）", ])

# ---------- 6. 排序指标（保单等权 + 曝光加权） ----------
rank_rows <- list()
add_rank <- function(set, model, pred, loss, expo, target, cal = TRUE) {
  if (all(is.na(pred))) return(NULL)
  data.frame(set = set, model = model, target = target,
             weighting = c("policy", "exposure"),
             gini = c(gini_u(pred, loss), gini_w(pred, loss, expo)),
             top10 = c(top_policy(pred, loss), top_expo(pred, loss, expo)),
             cal_ratio = if (cal) cal_ratio(pred, loss, expo) else NA_real_)
}
# OOF
add <- function(...) rank_rows[[length(rank_rows) + 1]] <<- add_rank(...)
add("OOF", "频率 NB", cv$pred_rate_nb, freq$paid_claim_n, freq$Exposure, "案件数", FALSE)
add("OOF", "频率 NB（对赔款）", cv$pred_rate_nb, freq$total_claim_win, freq$Exposure, "主体赔款", FALSE)
add("OOF", "组合 NB×Gamma（主体）", freq$body_cv, freq$total_claim_win, freq$Exposure, "主体")
add("OOF", "组合（全样本附加）", cv$pred_pp_nb, freq$total_claim, freq$Exposure, "原始")
add("OOF", "Tweedie 原始", cv$pred_pp_tw, freq$total_claim, freq$Exposure, "原始")
add("OOF", "仅出险概率", cv$pred_p_claim, freq$claim_occurred, freq$Exposure, "出险", FALSE)
# Test
add("Test", "频率 NB", freq_te$rate_nb, freq_te$paid_claim_n, freq_te$Exposure, "案件数", FALSE)
add("Test", "频率 Poisson", freq_te$rate_pois, freq_te$paid_claim_n, freq_te$Exposure, "案件数", FALSE)
add("Test", "频率 GAM-NB", freq_te$rate_gam, freq_te$paid_claim_n, freq_te$Exposure, "案件数", FALSE)
add("Test", "频率 NB 交互", freq_te$rate_int, freq_te$paid_claim_n, freq_te$Exposure, "案件数", FALSE)
add("Test", "频率 NB（对赔款）", freq_te$rate_nb, freq_te$total_claim_win, freq_te$Exposure, "主体赔款", FALSE)
add("Test", "组合 NB×Gamma（主体）", freq_te$body, freq_te$total_claim_win, freq_te$Exposure, "主体")
add("Test", "组合（训练集附加）", freq_te$body_raw_train, freq_te$total_claim, freq_te$Exposure, "原始")
add("Test", "组合（全样本附加）", freq_te$body_raw_full, freq_te$total_claim, freq_te$Exposure, "原始")
add("Test", "Tweedie 缩尾", freq_te$pp_tw_win, freq_te$total_claim, freq_te$Exposure, "原始")
add("Test", "Tweedie 原始", freq_te$pp_tw_raw, freq_te$total_claim, freq_te$Exposure, "原始")
add("Test", "仅出险概率", freq_te$p_logit, freq_te$claim_occurred, freq_te$Exposure, "出险", FALSE)
rank_tab <- do.call(rbind, rank_rows)
write.csv(rank_tab, file.path(resdir, "v2_ranking.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(rank_tab, digits = 4)

# ---------- 7. 频率分层（OOF 切点，测试复用） ----------
tier_breaks <- quantile(cv$pred_rate_nb, probs = seq(0, 1, 0.2), na.rm = TRUE)
tier_labels <- c("A 低风险", "B 中低", "C 中风险", "D 中高", "E 高风险")
tier_action <- c("标准承保，可给续保折扣", "标准承保", "常规核保", "加强核保，考虑免赔额", "人工复核/高加载")
make_tier <- function(pred_rate, pp, loss, body, count, expo, set) {
  d <- data.frame(pred_rate = pred_rate, pred_pp = pp, loss = loss, body = body,
                  count = count, expo = expo)
  total_loss <- sum(d$loss)
  d$tier <- cut(d$pred_rate, breaks = c(-Inf, tier_breaks[2:5], Inf),
                include.lowest = TRUE, labels = tier_labels)
  d %>% group_by(tier) %>% summarise(
    n = n(), exposure = sum(expo),
    pred_rate = weighted.mean(pred_rate, expo),
    pred_pp = weighted.mean(pred_pp, expo),
    obs_cost = sum(loss) / sum(expo),
    obs_body_cost = sum(body) / sum(expo),
    avg_claim_rate = sum(count) / sum(expo),
    loss_share = sum(loss) / total_loss,
    .groups = "drop") %>%
    mutate(set = set,
           lift = obs_cost / (sum(loss) / sum(expo)),
           cost_relativity = lift,
           action = tier_action[as.integer(tier)])
}
tier_oof <- make_tier(cv$pred_rate_nb, cv$pred_pp_nb, freq$total_claim,
                     freq$total_claim_win, freq$paid_claim_n, freq$Exposure, "OOF")
tier_test <- make_tier(freq_te$rate_nb, freq_te$body_raw_full, freq_te$total_claim,
                      freq_te$total_claim_win, freq_te$paid_claim_n, freq_te$Exposure, "Test")
tier_all <- rbind(tier_oof, tier_test)
write.csv(tier_all, file.path(resdir, "v2_tier_frequency.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(data.frame(tier = tier_labels, lower = as.numeric(tier_breaks[1:5]),
                     upper = as.numeric(tier_breaks[2:6])),
          file.path(resdir, "v2_tier_breaks.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(tier_oof, digits = 3); print(tier_test, digits = 3)
cat("OOF E/A:", round(tier_oof$obs_cost[5] / tier_oof$obs_cost[1], 2),
    " Test E/A:", round(tier_test$obs_cost[5] / tier_test$obs_cost[1], 2), "\n\n")

# ---------- 8. 分类：5 折 OOF + 测试 + Platt ----------
cat("== 分类模型 5 折 OOF ==\n")
folds <- 5
set.seed(20261203)
fold_id <- integer(nrow(freq))
strata_cv <- interaction(freq$claim_occurred, freq$paid_occurred, drop = TRUE)
for (s in levels(strata_cv)) {
  idx <- which(strata_cv == s)
  fold_id[idx] <- sample(rep(1:folds, length.out = length(idx)))
}
oof_logit <- rep(NA_real_, nrow(freq)); oof_logit_off <- rep(NA_real_, nrow(freq))
oof_cloglog <- rep(NA_real_, nrow(freq))
f_cls <- as.formula("claim_occurred ~ Area + VehPower + veh_age_group + driv_age_group + bm_group + VehBrand + VehGas + log_density + Region")
f_cls_off <- as.formula("claim_occurred ~ Area + VehPower + veh_age_group + driv_age_group + bm_group + VehBrand + VehGas + log_density + Region + offset(log(Exposure))")
for (k in 1:folds) {
  tr <- freq[fold_id != k, ]; te <- freq[fold_id == k, ]
  m1 <- glm(f_cls, family = binomial("logit"), data = tr)
  m2 <- glm(f_cls_off, family = binomial("logit"), data = tr)
  m3 <- glm(f_cls_off, family = binomial("cloglog"), data = tr)
  oof_logit[fold_id == k] <- as.numeric(predict(m1, newdata = te, type = "response"))
  oof_logit_off[fold_id == k] <- as.numeric(predict(m2, newdata = te, type = "response"))
  oof_cloglog[fold_id == k] <- as.numeric(predict(m3, newdata = te, type = "response"))
  cat("fold", k, "done\n")
}
oof_cls <- rbind(
  data.frame(model = "logit 基线", cls_metrics(freq$claim_occurred, oof_logit)),
  data.frame(model = "logit + exposure offset", cls_metrics(freq$claim_occurred, oof_logit_off)),
  data.frame(model = "cloglog + exposure offset", cls_metrics(freq$claim_occurred, oof_cloglog))
)
write.csv(oof_cls, file.path(resdir, "v2_classification_cv.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(oof_cls, digits = 4)

# 测试集：用 OOF 拟合 Platt 校准，再作用于测试
oof_lp <- qlogis(pmin(pmax(oof_cloglog, 1e-6), 1 - 1e-6))
platt <- glm(freq$claim_occurred ~ lp, data = data.frame(lp = oof_lp), family = binomial)
platt_dat <- data.frame(lp = qlogis(pmin(pmax(freq_te$p_cloglog, 1e-6), 1 - 1e-6)))
freq_te$p_cloglog_cal <- as.numeric(predict(platt, newdata = platt_dat, type = "response"))
test_cls <- rbind(
  data.frame(model = "logit 基线", cls_metrics(freq_te$claim_occurred, freq_te$p_logit)),
  data.frame(model = "logit + exposure offset", cls_metrics(freq_te$claim_occurred, freq_te$p_logit_off)),
  data.frame(model = "cloglog + exposure offset", cls_metrics(freq_te$claim_occurred, freq_te$p_cloglog)),
  data.frame(model = "cloglog + Platt（OOF 拟合）", cls_metrics(freq_te$claim_occurred, freq_te$p_cloglog_cal))
)
write.csv(test_cls, file.path(resdir, "v2_classification_test.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(test_cls, digits = 4)
cat("Platt 系数:", paste(round(coef(platt), 3), collapse = ", "), "\n\n")

# ---------- 9. 尾部与保费充足性 ----------
tail_tab <- data.frame(
  item = c("load_full", "load_train", "test_raw_win", "test_body_cal",
           "test_raw_cal_trainload", "test_raw_cal_full_load",
           "test_suggested_cal_trainload", "test_suggested_cal_full_load"),
  value = c(load_full, load_train,
            sum(freq_te$total_claim) / sum(freq_te$total_claim_win),
            cal_ratio(freq_te$body, freq_te$total_claim_win, freq_te$Exposure),
            cal_ratio(freq_te$body_raw_train, freq_te$total_claim, freq_te$Exposure),
            cal_ratio(freq_te$body_raw_full, freq_te$total_claim, freq_te$Exposure),
            cal_ratio(freq_te$body_raw_train, freq_te$total_claim, freq_te$Exposure) * 1.35,
            cal_ratio(freq_te$body_raw_full, freq_te$total_claim, freq_te$Exposure) * 1.35)
)
write.csv(tail_tab, file.path(resdir, "v2_tail.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(tail_tab, digits = 4)

# ---------- 10. 模型搜索结论表 ----------
freq_s <- read.csv(file.path(resdir, "model_search_freq.csv"))
sev_s  <- read.csv(file.path(resdir, "model_search_severity.csv"))
cls_s  <- read.csv(file.path(resdir, "model_search_classification.csv"))
pp_s   <- read.csv(file.path(resdir, "model_search_purepremium.csv"))
tx <- function(model) rank_tab$gini[rank_tab$set == "Test" & rank_tab$model == model &
                                     rank_tab$weighting == "exposure"][1]
summary_tab <- data.frame(
  area = c("频率", "频率", "频率", "强度", "强度", "分类", "分类", "纯保费", "纯保费"),
  candidate = c("NB 基线", "GAM-NB", "NB 交互", "Gamma 基线", "Gamma 全变量",
                "logit 基线", "cloglog + offset", "组合 NB×Gamma", "Tweedie 缩尾"),
  metric = c("案件数曝光加权 Gini", "案件数曝光加权 Gini", "案件数曝光加权 Gini", "MAE", "MAE",
             "AUC", "AUC", "原始 Gini（曝光加权）", "原始 Gini（曝光加权）"),
  value = c(tx("频率 NB"), tx("频率 GAM-NB"), tx("频率 NB 交互"),
            sev_s$mae[sev_s$model == "sev_gamma"],
            sev_s$mae[sev_s$model == "sev_gamma_full"],
            cls_s$auc[cls_s$model == "logit"],
            cls_s$auc[cls_s$model == "cloglog"],
            pp_s$gini_raw_expo[pp_s$model == "Compound-NB-Gamma"],
            pp_s$gini_raw_expo[pp_s$model == "Tweedie-win"]),
  verdict = c("保留", "略低，无增益", "过拟合，不采用",
              "保留", "变差，不采用", "基线", "AUC 明显提升，采纳",
              "保留", "不及组合，保留作对照")
)
write.csv(summary_tab, file.path(resdir, "v2_model_search_summary.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
print(summary_tab, digits = 4)

# ---------- 11. 全样本最终模型（供 app 报价） ----------
cat("\n== 全样本重拟合 ==\n")
rhs_full <- ms$rhs_full; rhs_sev <- ms$rhs_sev
f_nb <- as.formula(paste("paid_claim_n ~", rhs_full, "+ offset(log(Exposure))"))
f_gamma <- as.formula(paste("ClaimAmount_win ~", rhs_sev))
f_cls_off <- as.formula(paste("claim_occurred ~", rhs_full, "+ offset(log(Exposure))"))
m_nb_full <- glm.nb(f_nb, data = freq, control = glm.control(maxit = 80))
m_gamma_full <- glm(f_gamma, family = Gamma(link = "log"), data = claims)
m_cloglog_full <- glm(f_cls_off, family = binomial(link = "cloglog"), data = freq)
models_v2 <- list(
  m_nb = m_nb_full, m_gamma = m_gamma_full, m_logit = m_cloglog_full,
  m_tw = ms$m_tw_win, load_large = load_full, load_large_train = load_train,
  platt_coef = unname(coef(platt)),
  tier_breaks_freq = tier_breaks, tier_labels = tier_labels,
  rhs_full = rhs_full, rhs_sev = rhs_sev, seed = 20261203,
  fitted_at = Sys.time()
)
saveRDS(models_v2, file.path(resdir, "models_v2.rds"))
cat("已保存 models_v2.rds\n")

cat("\nFINALIZE_V2_DONE\n")
sink()
cat("FINALIZE_V2_DONE\n")
