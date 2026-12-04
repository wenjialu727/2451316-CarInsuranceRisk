# ============================================================
# 03_modeling.R
# 车险定价与风险分层 —— 模型拟合（训练集）
# 输入: data/processed/freq_sample.csv, claims_sample.csv
# 输出: results/split.rds, models_train.rds
#       results/model_compare_train.csv, coef_*.csv, modeling_log.txt
#
# 建模口径（见 ADR-0002）：
#   定价频率 = 已决赔案数 paid_claim_n（与赔付金额同源，避免把无赔付结案
#   的报案计入期望赔付）；出险分类 = 是否报案 claim_occurred（完整标签，
#   用于核保风险筛选）。两者不是同一目标，报告中分开陈述。
# ============================================================

set.seed(20261203)
suppressPackageStartupMessages({
  library(dplyr)
  library(MASS)
  library(mgcv)
})

.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
.code_dir <- if (length(.script)) dirname(.script) else "code"
source(file.path(.code_dir, "00_paths.R"))
root <- project_root()

resdir <- file.path(root, "results")
dir.create(resdir, showWarnings = FALSE)
logf <- file.path(resdir, "modeling_log.txt")
sink(logf, split = TRUE)

cat("================ 建模日志 ================\n")
cat("时间:", format(Sys.time(), "%Y-%m-%d %H:%M"), "  seed = 20261203\n\n")

# ---------- 1. 读入与类型整理 ----------
freq <- read.csv(file.path(root, "data", "processed", "freq_sample.csv"),
                 stringsAsFactors = FALSE)
claims <- read.csv(file.path(root, "data", "processed", "claims_sample.csv"),
                   stringsAsFactors = FALSE)

prep_freq <- function(d) {
  d$Area      <- factor(d$Area)
  d$VehPower  <- factor(d$VehPower)
  d$VehBrand  <- factor(d$VehBrand)
  d$VehGas    <- factor(d$VehGas, levels = c("Regular", "Diesel"))
  d$Region    <- factor(d$Region)
  d$driv_age_group <- factor(d$driv_age_group,
                             levels = c("<25", "25-35", "35-45", "45-55", "55-65", "65+"))
  d$veh_age_group <- cut(d$VehAge, breaks = c(0, 2, 5, 8, 12, 20, Inf),
                         right = FALSE,
                         labels = c("0-2", "2-5", "5-8", "8-12", "12-20", "20+"))
  d$bm_group <- cut(d$BonusMalus, breaks = c(0, 50, 60, 70, 80, 90, 100, 120, 150, Inf),
                    right = TRUE,
                    labels = c("<=50", "50-60", "60-70", "70-80", "80-90",
                               "90-100", "100-120", "120-150", "150+"))
  d
}
freq <- prep_freq(freq)
claims <- prep_freq(claims)
claims$Area <- factor(claims$Area, levels = levels(freq$Area))
claims$VehBrand <- factor(claims$VehBrand, levels = levels(freq$VehBrand))

cat("== 1. 样本概况 ==\n")
cat("保单样本:", nrow(freq), " 已决赔案数合计:", sum(freq$paid_claim_n),
    " 报案数合计:", sum(freq$ClaimNb), "\n")
cat("报案出险率:", round(mean(freq$claim_occurred) * 100, 2), "%",
    " 已决赔付率(保单):", round(mean(freq$paid_occurred) * 100, 2), "%\n")
cat("赔付级样本:", nrow(claims), " 单次赔付均值:", round(mean(claims$ClaimAmount_win), 2),
    " 中位数:", round(median(claims$ClaimAmount_win), 2), "\n")
cat("总曝光:", round(sum(freq$Exposure), 1), " 保单年\n\n")

# ---------- 2. 训练/测试划分（按保单，避免赔付记录泄漏） ----------
cat("== 2. 训练/测试划分 ==\n")
strata <- interaction(freq$claim_occurred, freq$paid_occurred, drop = TRUE)
train_idx <- unlist(lapply(split(seq_len(nrow(freq)), strata), function(i) {
  sample(i, size = floor(0.7 * length(i)))
}))
train_idx <- sort(train_idx)
test_idx  <- setdiff(seq_len(nrow(freq)), train_idx)
freq_tr <- freq[train_idx, ]
freq_te <- freq[test_idx, ]
claims_tr <- claims[claims$IDpol %in% freq_tr$IDpol, ]
claims_te <- claims[claims$IDpol %in% freq_te$IDpol, ]
saveRDS(list(train = train_idx, test = test_idx), file.path(resdir, "split.rds"))
cat("训练保单:", nrow(freq_tr), " 测试保单:", nrow(freq_te), "\n")
cat("训练赔付记录:", nrow(claims_tr), " 测试赔付记录:", nrow(claims_te), "\n\n")

# ---------- 3. 频率模型（已决赔案口径） ----------
rhs_full <- paste("Area + VehPower + veh_age_group + driv_age_group + bm_group +",
                  "VehBrand + VehGas + log_density + Region")
f_freq <- as.formula(paste("paid_claim_n ~", rhs_full, "+ offset(log(Exposure))"))

cat("== 3. 频率模型 ==\n")
m_pois <- glm(f_freq, family = poisson(link = "log"), data = freq_tr)
cat("Poisson 拟合完成: AIC =", round(AIC(m_pois), 1),
    "  Pearson chi2/df =", round(sum(residuals(m_pois, type = "pearson")^2) / df.residual(m_pois), 3), "\n")

m_nb <- glm.nb(f_freq, data = freq_tr, control = glm.control(maxit = 60))
cat("NB 拟合完成: theta =", round(m_nb$theta, 3),
    " AIC =", round(AIC(m_nb), 1),
    " 2*logLik 差 =", round(2 * (as.numeric(logLik(m_nb)) - as.numeric(logLik(m_pois))), 1), "\n\n")

# ---------- 4. 强度模型（单次已决赔付金额） ----------
rhs_sev <- paste("Area + VehPower + veh_age_group + driv_age_group + bm_group +",
                 "VehGas + log_density")
f_sev <- as.formula(paste("ClaimAmount_win ~", rhs_sev))

cat("== 4. 强度模型 ==\n")
m_gamma <- glm(f_sev, family = Gamma(link = "log"), data = claims_tr)
cat("Gamma 拟合完成: 偏差/df =", round(sum(residuals(m_gamma, type = "deviance")^2) / df.residual(m_gamma), 4),
    " 平均预测:", round(mean(fitted(m_gamma)), 2), "\n")

m_lognorm <- lm(log(ClaimAmount_win) ~ Area + VehPower + veh_age_group +
                  driv_age_group + bm_group + VehGas + log_density, data = claims_tr)
cat("log-normal 拟合完成: RMSE(log) =", round(summary(m_lognorm)$sigma, 4), "\n\n")

# ---------- 5. 出险分类模型（报案口径） ----------
f_cls <- as.formula(paste("claim_occurred ~", rhs_full))
cat("== 5. 出险分类模型 ==\n")
m_logit <- glm(f_cls, family = binomial(link = "logit"), data = freq_tr)
cat("logistic 拟合完成: AIC =", round(AIC(m_logit), 1), "\n\n")

# ---------- 6. 纯保费直接模型（Tweedie 复合泊松-伽马） ----------
cat("== 6. Tweedie 纯保费模型 ==\n")
f_tw <- as.formula(paste("total_claim ~", rhs_full, "+ offset(log(Exposure))"))
m_tw <- gam(f_tw, family = Tweedie(p = 1.5, link = "log"), data = freq_tr, method = "REML")
cat("Tweedie(p=1.5) 拟合完成: 解释偏差 =", round(summary(m_tw)$dev.expl * 100, 2), "%\n\n")

# ---------- 7. 模型比较表（训练集内） ----------
cat("== 7. 模型比较表 ==\n")
comp <- data.frame(
  model = c("Poisson 频率（基线）", "NB 频率（扩展）", "Gamma 强度（基线）",
            "log-normal 强度（对比）", "logistic 出险（基线）", "Tweedie 纯保费（扩展）"),
  family = c("Poisson", "NB", "Gamma", "log-normal", "binomial", "Tweedie"),
  target = c("已决赔案数", "已决赔案数", "单次赔付金额", "单次赔付金额", "是否报案", "已付赔款/曝光"),
  n = c(nrow(freq_tr), nrow(freq_tr), nrow(claims_tr), nrow(claims_tr), nrow(freq_tr), nrow(freq_tr)),
  logLik = c(as.numeric(logLik(m_pois)), as.numeric(logLik(m_nb)),
             NA, NA,
             as.numeric(logLik(m_logit)), NA),
  AIC = c(AIC(m_pois), AIC(m_nb), NA, NA, AIC(m_logit), NA),
  extra = c(paste0("Pearson chi2/df=", round(sum(residuals(m_pois, type = "pearson")^2) / df.residual(m_pois), 3)),
            paste0("theta=", round(m_nb$theta, 2)),
            paste0("deviance/df=", round(sum(residuals(m_gamma, type = "deviance")^2) / df.residual(m_gamma), 4),
                   "；样本外对数得分见 04"),
            paste0("sigma=", round(summary(m_lognorm)$sigma, 3), "；样本外对数得分见 04"),
            paste0("AIC=", round(AIC(m_logit), 1)),
            paste0("dev.expl=", round(summary(m_tw)$dev.expl * 100, 1), "%")),
  stringsAsFactors = FALSE
)
print(comp)
write.csv(comp, file.path(resdir, "model_compare_train.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 8. 系数表（IRR / OR / 乘数） ----------
cat("\n== 8. 系数表 ==\n")
tidy_glm <- function(model, exponentiate = TRUE) {
  s <- summary(model)$coefficients
  est <- s[, 1]; se <- s[, 2]
  data.frame(term = rownames(s),
             estimate = if (exponentiate) exp(est) else est,
             conf_low = if (exponentiate) exp(est - 1.96 * se) else est - 1.96 * se,
             conf_high = if (exponentiate) exp(est + 1.96 * se) else est + 1.96 * se,
             p_value = s[, 4],
             row.names = NULL, stringsAsFactors = FALSE)
}
write.csv(tidy_glm(m_nb), file.path(resdir, "coef_freq_nb.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tidy_glm(m_pois), file.path(resdir, "coef_freq_poisson.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tidy_glm(m_gamma), file.path(resdir, "coef_severity_gamma.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tidy_glm(m_logit, exponentiate = TRUE), file.path(resdir, "coef_claim_logit.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# 关键因子（非 Region/Brand 的固定效应）单独导出，便于报告正文引用
keep_key <- function(tab) tab[!grepl("Region|VehBrand", tab$term), ]
write.csv(keep_key(tidy_glm(m_nb)), file.path(resdir, "coef_freq_nb_key.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(keep_key(tidy_glm(m_logit)), file.path(resdir, "coef_claim_logit_key.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 9. 保存模型 ----------
cat("\n== 9. 保存模型 ==\n")
models_train <- list(
  m_pois = m_pois, m_nb = m_nb, m_gamma = m_gamma, m_lognorm = m_lognorm,
  m_logit = m_logit, m_tw = m_tw,
  train_idx = train_idx, test_idx = test_idx,
  rhs_full = rhs_full, rhs_sev = rhs_sev,
  seed = 20261203, fitted_at = Sys.time()
)
saveRDS(models_train, file.path(resdir, "models_train.rds"))
cat("已保存 models_train.rds\n")

cat("\nMODELING_DONE\n")
sink()
cat("MODELING_DONE\n")
