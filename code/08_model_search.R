# ============================================================
# 08_model_search.R
# 车险定价与风险分层 —— 口径修正与模型增强实验
#
# 目的：
#   1. 统一 Tweedie 与复合模型的损失定义（都按 99% 缩尾主体赔款比较）
#   2. 给分类模型加入 exposure offset，比较 logit / cloglog
#   3. 检查纯保费的十分位校准，并尝试校准层
#   4. 搜索可解释的增强模型：NB 交互、GAM-NB、Gamma 全变量、GAM-Gamma、
#      Hurdle 频率模型、Tweedie 缩尾目标
#
# 所有实验复用 03_modeling.R 的 split，避免测试集变化导致不可比。
# ============================================================

set.seed(20261203)
suppressPackageStartupMessages({
  library(dplyr); library(MASS); library(mgcv); library(pROC); library(ggplot2)
})

.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
.code_dir <- if (length(.script)) dirname(.script) else "code"
source(file.path(.code_dir, "00_paths.R"))
root <- project_root()
resdir <- file.path(root, "results")
figdir <- file.path(root, "figures")
dir.create(resdir, showWarnings = FALSE)

sink(file.path(resdir, "model_search_log.txt"), split = TRUE)
cat("================ 模型搜索日志 ================\n")
cat("时间:", format(Sys.time(), "%Y-%m-%d %H:%M"), " seed = 20261203\n\n")

# ---------- 1. 数据与因子 ----------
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
freq <- prep_freq(freq)
claims <- prep_freq(claims)

# 保单级缩尾总赔款：与强度模型目标严格一致
body_win <- claims %>% group_by(IDpol) %>% summarise(total_claim_win = sum(ClaimAmount_win), .groups = "drop")
freq <- left_join(freq, body_win, by = "IDpol")
freq$total_claim_win[is.na(freq$total_claim_win)] <- 0

split <- readRDS(file.path(resdir, "split.rds"))
freq_tr <- freq[split$train, ]
freq_te <- freq[split$test, ]
claims_tr <- claims[claims$IDpol %in% freq_tr$IDpol, ]
claims_te <- claims[claims$IDpol %in% freq_te$IDpol, ]
freq_te$obs_rate <- freq_te$paid_claim_n / freq_te$Exposure

cat("训练/测试保单:", nrow(freq_tr), "/", nrow(freq_te), "\n")
cat("训练/测试赔案:", nrow(claims_tr), "/", nrow(claims_te), "\n")
cat("全样本 raw/win:", round(sum(claims$ClaimAmount) / sum(claims$ClaimAmount_win), 4),
    " 训练集:", round(sum(claims_tr$ClaimAmount) / sum(claims_tr$ClaimAmount_win), 4), "\n\n")

rhs_full <- paste("Area + VehPower + veh_age_group + driv_age_group + bm_group +",
                  "VehBrand + VehGas + log_density + Region")
rhs_sev  <- paste("Area + VehPower + veh_age_group + driv_age_group + bm_group +",
                  "VehGas + log_density")
rhs_sev_full <- paste(rhs_sev, "+ VehBrand + Region")

# ---------- 2. 指标函数 ----------
pois_dev <- function(y, mu) 2 * sum(ifelse(y == 0, mu, y * log(y / mu) - (y - mu)))
nb_dev <- function(y, mu, theta) {
  2 * sum(ifelse(y == 0, (y + theta) * log(theta / (mu + theta)),
                 y * log(y / mu) - (y + theta) * log((y + theta) / (mu + theta))))
}
gini_u <- function(pred, loss) {
  o <- order(pred, decreasing = TRUE)
  cum <- cumsum(loss[o]) / sum(loss)
  n <- seq_along(loss) / length(loss)
  2 * sum(diff(c(0, n)) * (head(c(0, cum), -1) + tail(c(0, cum), -1)) / 2) - 1
}
gini_w <- function(pred, loss, w) {
  o <- order(pred, decreasing = TRUE)
  cum <- cumsum((w * loss)[o]) / sum(w * loss)
  cw <- cumsum(w[o]) / sum(w)
  2 * sum(diff(c(0, cw)) * (head(c(0, cum), -1) + tail(c(0, cum), -1)) / 2) - 1
}
top_policy <- function(pred, loss, frac = 0.1) {
  o <- order(pred, decreasing = TRUE); k <- ceiling(length(pred) * frac)
  sum(loss[o][1:k]) / sum(loss)
}
top_expo <- function(pred, loss, expo, frac = 0.1) {
  o <- order(pred, decreasing = TRUE)
  cw <- cumsum(expo[o]) / sum(expo)
  k <- which(cw >= frac)[1]
  sum(loss[o][1:k]) / sum(loss)
}
decile_tab <- function(pred, loss, expo, n = 10) {
  d <- data.frame(pred = pred, loss = loss, expo = expo)
  d$bin <- dplyr::ntile(d$pred, n)
  d %>% group_by(bin) %>% summarise(
    n = n(), exposure = sum(expo),
    pred_pp = weighted.mean(pred, expo),
    obs_cost = sum(loss) / sum(expo),
    ratio = obs_cost / weighted.mean(pred, expo),
    loss_share = sum(loss) / sum(loss),
    .groups = "drop"
  )
}

# ---------- 3. 频率模型 ----------
cat("== 3. 频率模型 ==\n")
f_freq <- as.formula(paste("paid_claim_n ~", rhs_full, "+ offset(log(Exposure))"))
m_pois <- glm(f_freq, family = poisson(link = "log"), data = freq_tr)
m_nb <- glm.nb(f_freq, data = freq_tr, control = glm.control(maxit = 80))

f_int <- as.formula(paste("paid_claim_n ~", rhs_full,
                          "+ bm_group:driv_age_group + VehPower:veh_age_group",
                          "+ offset(log(Exposure))"))
m_nb_int <- tryCatch(glm.nb(f_int, data = freq_tr, control = glm.control(maxit = 100)),
                     error = function(e) { cat("NB-int failed:", conditionMessage(e), "\n"); NULL })

f_gam_nb <- as.formula(paste("paid_claim_n ~ s(DrivAge, k = 6) + s(VehAge, k = 6) +",
                             "s(BonusMalus, k = 8) + s(log_density, k = 6) +",
                             "Area + VehPower + veh_age_group + driv_age_group + bm_group +",
                             "VehBrand + VehGas + Region + offset(log(Exposure))"))
m_gam_nb <- tryCatch(gam(f_gam_nb, family = nb(), data = freq_tr, method = "REML"),
                     error = function(e) { cat("GAM-NB failed:", conditionMessage(e), "\n"); NULL })

# Hurdle：报案概率（cloglog + offset） × 正赔案条件均值（NB）
f_occ <- as.formula(paste("claim_occurred ~", rhs_full, "+ offset(log(Exposure))"))
m_occ <- glm(f_occ, family = binomial(link = "cloglog"), data = freq_tr)
pos_tr <- freq_tr[freq_tr$paid_claim_n > 0, ]
m_count_pos <- tryCatch(glm.nb(f_freq, data = pos_tr, control = glm.control(maxit = 80)),
                        error = function(e) { cat("Hurdle count failed:", conditionMessage(e), "\n"); NULL })

cat("Poisson AIC", round(AIC(m_pois), 1), " NB AIC", round(AIC(m_nb), 1),
    " theta", round(m_nb$theta, 3), "\n")
if (!is.null(m_nb_int)) cat("NB-int AIC", round(AIC(m_nb_int), 1), "\n")
if (!is.null(m_gam_nb)) cat("GAM-NB AIC", round(AIC(m_gam_nb), 1), " edf", round(sum(m_gam_nb$edf), 1), "\n")
cat("Hurdle occurrence AIC", round(AIC(m_occ), 1), "\n\n")

# ---------- 4. 强度模型 ----------
cat("== 4. 强度模型 ==\n")
f_sev <- as.formula(paste("ClaimAmount_win ~", rhs_sev))
f_sev_full <- as.formula(paste("ClaimAmount_win ~", rhs_sev_full))
m_gamma <- glm(f_sev, family = Gamma(link = "log"), data = claims_tr)
m_gamma_full <- glm(f_sev_full, family = Gamma(link = "log"), data = claims_tr)
m_lnorm <- lm(log(ClaimAmount_win) ~ Area + VehPower + veh_age_group +
                driv_age_group + bm_group + VehGas + log_density, data = claims_tr)
m_lnorm_full <- lm(log(ClaimAmount_win) ~ Area + VehPower + veh_age_group +
                     driv_age_group + bm_group + VehGas + VehBrand + Region + log_density,
                   data = claims_tr)
f_gam_gamma <- as.formula(paste("ClaimAmount_win ~ s(DrivAge, k = 6) + s(VehAge, k = 6) +",
                                "s(BonusMalus, k = 8) + s(log_density, k = 6) +",
                                "Area + VehPower + veh_age_group + driv_age_group + bm_group +",
                                "VehGas + VehBrand + Region"))
m_gam_gamma <- tryCatch(gam(f_gam_gamma, family = Gamma(link = "log"),
                            data = claims_tr, method = "REML"),
                        error = function(e) { cat("GAM-Gamma failed:", conditionMessage(e), "\n"); NULL })

cat("Gamma base dev/df", round(sum(residuals(m_gamma, type = "deviance")^2) / df.residual(m_gamma), 4),
    " Pearson disp", round(sum(residuals(m_gamma, type = "pearson")^2) / df.residual(m_gamma), 4), "\n")
cat("Gamma full dev/df", round(sum(residuals(m_gamma_full, type = "deviance")^2) / df.residual(m_gamma_full), 4),
    " Pearson disp", round(sum(residuals(m_gamma_full, type = "pearson")^2) / df.residual(m_gamma_full), 4), "\n")
if (!is.null(m_gam_gamma)) cat("GAM-Gamma dev/df", round(sum(residuals(m_gam_gamma, type = "deviance")^2) / df.residual(m_gam_gamma), 4), "\n")

# ---------- 5. 分类模型 ----------
cat("\n== 5. 分类模型 ==\n")
f_cls <- as.formula(paste("claim_occurred ~", rhs_full))
f_cls_off <- as.formula(paste("claim_occurred ~", rhs_full, "+ offset(log(Exposure))"))
m_logit <- glm(f_cls, family = binomial(link = "logit"), data = freq_tr)
m_logit_off <- glm(f_cls_off, family = binomial(link = "logit"), data = freq_tr)
m_cloglog <- glm(f_cls_off, family = binomial(link = "cloglog"), data = freq_tr)
# GAM-cloglog 在 7 万行 × 多因子下 REML 过慢，作为可选实验，不进入主搜索。
m_cloglog_gam <- NULL
cat("logit AIC", round(AIC(m_logit), 1), " logit-offset AIC", round(AIC(m_logit_off), 1),
    " cloglog AIC", round(AIC(m_cloglog), 1), "\n\n")

# ---------- 6. Tweedie：统一到缩尾目标 ----------
cat("== 6. Tweedie 模型 ==\n")
f_tw_win <- as.formula(paste("total_claim_win ~", rhs_full, "+ offset(log(Exposure))"))
m_tw_win <- gam(f_tw_win, family = Tweedie(p = 1.5, link = "log"),
                data = freq_tr, method = "REML")
f_tw_raw <- as.formula(paste("total_claim ~", rhs_full, "+ offset(log(Exposure))"))
m_tw_raw <- gam(f_tw_raw, family = Tweedie(p = 1.5, link = "log"),
                data = freq_tr, method = "REML")
cat("Tweedie-win dev.expl", round(summary(m_tw_win)$dev.expl * 100, 2),
    "%  Tweedie-raw dev.expl", round(summary(m_tw_raw)$dev.expl * 100, 2), "%\n\n")

# ---------- 7. 测试集预测 ----------
cat("== 7. 测试集预测与指标 ==\n")
# 频率
freq_te$rate_pois <- as.numeric(predict(m_pois, newdata = freq_te, type = "response")) / freq_te$Exposure
freq_te$rate_nb <- as.numeric(predict(m_nb, newdata = freq_te, type = "response")) / freq_te$Exposure
freq_te$rate_nb_int <- if (!is.null(m_nb_int)) as.numeric(predict(m_nb_int, newdata = freq_te, type = "response")) / freq_te$Exposure else NA_real_
freq_te$rate_gam_nb <- if (!is.null(m_gam_nb)) as.numeric(predict(m_gam_nb, newdata = freq_te, type = "response")) / freq_te$Exposure else NA_real_
if (!is.null(m_count_pos)) {
  p_occ <- as.numeric(predict(m_occ, newdata = freq_te, type = "response"))
  cnt_pos <- as.numeric(predict(m_count_pos, newdata = freq_te, type = "response"))
  freq_te$rate_hurdle <- p_occ * cnt_pos / freq_te$Exposure
} else freq_te$rate_hurdle <- NA_real_

# 强度
freq_te$sev_gamma <- as.numeric(predict(m_gamma, newdata = freq_te, type = "response"))
freq_te$sev_gamma_full <- as.numeric(predict(m_gamma_full, newdata = freq_te, type = "response"))
freq_te$sev_lnorm <- exp(as.numeric(predict(m_lnorm, newdata = freq_te)) + summary(m_lnorm)$sigma^2 / 2)
freq_te$sev_lnorm_full <- exp(as.numeric(predict(m_lnorm_full, newdata = freq_te)) + summary(m_lnorm_full)$sigma^2 / 2)
freq_te$sev_gam_gamma <- if (!is.null(m_gam_gamma)) as.numeric(predict(m_gam_gamma, newdata = freq_te, type = "response")) else NA_real_

# 分类
freq_te$p_logit <- as.numeric(predict(m_logit, newdata = freq_te, type = "response"))
freq_te$p_logit_off <- as.numeric(predict(m_logit_off, newdata = freq_te, type = "response"))
freq_te$p_cloglog <- as.numeric(predict(m_cloglog, newdata = freq_te, type = "response"))
freq_te$p_cloglog_gam <- if (!is.null(m_cloglog_gam)) as.numeric(predict(m_cloglog_gam, newdata = freq_te, type = "response")) else NA_real_

# Tweedie
freq_te$pp_tw_win <- as.numeric(predict(m_tw_win, newdata = freq_te, type = "response")) / freq_te$Exposure
freq_te$pp_tw_raw <- as.numeric(predict(m_tw_raw, newdata = freq_te, type = "response")) / freq_te$Exposure

# 用训练集 load 做严格样本外校准；全样本 load 仅用于对照
load_train <- sum(claims_tr$ClaimAmount) / sum(claims_tr$ClaimAmount_win)
load_full  <- sum(claims$ClaimAmount) / sum(claims$ClaimAmount_win)
cat("load_train", round(load_train, 4), " load_full", round(load_full, 4), "\n")

freq_te$pp_comp <- freq_te$rate_nb * freq_te$sev_gamma
freq_te$pp_comp_int <- freq_te$rate_nb_int * freq_te$sev_gamma
freq_te$pp_comp_gam <- freq_te$rate_gam_nb * freq_te$sev_gamma
freq_te$pp_comp_gam_sev <- freq_te$rate_nb * freq_te$sev_gam_gamma
freq_te$pp_comp_full_sev <- freq_te$rate_nb * freq_te$sev_gamma_full
freq_te$pp_hurdle <- freq_te$rate_hurdle * freq_te$sev_gamma

# ---------- 8. 频率指标：Gini 对已决案件数，避免用金额目标混淆频率排序 ----------
freq_models <- list(
  Poisson = list(pred = freq_te$rate_pois, theta = NA),
  NB = list(pred = freq_te$rate_nb, theta = m_nb$theta),
  `NB-int` = list(pred = freq_te$rate_nb_int, theta = if (!is.null(m_nb_int)) m_nb_int$theta else NA),
  `GAM-NB` = list(pred = freq_te$rate_gam_nb, theta = if (!is.null(m_gam_nb)) tryCatch(m_gam_nb$family$getTheta(TRUE), error = function(e) NA) else NA),
  Hurdle = list(pred = freq_te$rate_hurdle, theta = NA)
)
freq_rows <- lapply(names(freq_models), function(nm) {
  p <- freq_models[[nm]]$pred
  if (all(is.na(p))) return(NULL)
  data.frame(model = nm,
             deviance = pois_dev(freq_te$paid_claim_n, p * freq_te$Exposure),
             mae_rate = mean(abs(freq_te$obs_rate - p)),
             rmse_rate = sqrt(mean((freq_te$obs_rate - p)^2)),
             gini = gini_u(p, freq_te$paid_claim_n),
             gini_expo = gini_w(p, freq_te$paid_claim_n, freq_te$Exposure),
             top10 = top_policy(p, freq_te$paid_claim_n),
             top10_expo = top_expo(p, freq_te$paid_claim_n, freq_te$Exposure))
})
freq_tab <- do.call(rbind, freq_rows)
print(freq_tab)

# ---------- 9. 强度指标（赔案级预测，避免保单级/赔案级错位） ----------
claims_te$sev_gamma <- as.numeric(predict(m_gamma, newdata = claims_te, type = "response"))
claims_te$sev_gamma_full <- as.numeric(predict(m_gamma_full, newdata = claims_te, type = "response"))
claims_te$sev_lnorm <- exp(as.numeric(predict(m_lnorm, newdata = claims_te)) + summary(m_lnorm)$sigma^2 / 2)
claims_te$sev_lnorm_full <- exp(as.numeric(predict(m_lnorm_full, newdata = claims_te)) + summary(m_lnorm_full)$sigma^2 / 2)
claims_te$sev_gam_gamma <- if (!is.null(m_gam_gamma)) as.numeric(predict(m_gam_gamma, newdata = claims_te, type = "response")) else NA_real_

sev_rows <- lapply(c("sev_gamma", "sev_gamma_full", "sev_gam_gamma", "sev_lnorm", "sev_lnorm_full"), function(nm) {
  p <- claims_te[[nm]]
  if (all(is.na(p))) return(NULL)
  data.frame(model = nm,
             mae = mean(abs(claims_te$ClaimAmount_win - p)),
             rmse = sqrt(mean((claims_te$ClaimAmount_win - p)^2)),
             mean_pred = mean(p))
})
sev_tab <- do.call(rbind, sev_rows)
print(sev_tab)

# ---------- 10. 分类指标 ----------
cls_models <- list(
  logit = freq_te$p_logit,
  `logit+offset` = freq_te$p_logit_off,
  cloglog = freq_te$p_cloglog,
  `GAM-cloglog` = freq_te$p_cloglog_gam
)
cls_rows <- lapply(names(cls_models), function(nm) {
  p <- cls_models[[nm]]
  if (all(is.na(p))) return(NULL)
  y <- freq_te$claim_occurred
  auc <- as.numeric(pROC::auc(pROC::roc(y, p, quiet = TRUE)))
  brier <- mean((p - y)^2)
  cal <- glm(y ~ qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6)), family = binomial)
  o <- order(p, decreasing = TRUE)
  top5 <- ceiling(0.05 * length(p)); top10 <- ceiling(0.1 * length(p))
  data.frame(model = nm, auc = auc, brier = brier,
             cal_intercept = unname(coef(cal)[1]),
             cal_slope = unname(coef(cal)[2]),
             precision_top5 = mean(y[o][1:top5]),
             recall_top5 = sum(y[o][1:top5]) / sum(y),
             precision_top10 = mean(y[o][1:top10]),
             recall_top10 = sum(y[o][1:top10]) / sum(y))
})
cls_tab <- do.call(rbind, cls_rows)
print(cls_tab)

# ---------- 11. 纯保费指标与十分位校准 ----------
pp_models <- list(
  `Compound-NB-Gamma` = freq_te$pp_comp,
  `Compound-NBint-Gamma` = freq_te$pp_comp_int,
  `Compound-GAMNB-Gamma` = freq_te$pp_comp_gam,
  `Compound-NB-GAMGamma` = freq_te$pp_comp_gam_sev,
  `Compound-NB-GammaFull` = freq_te$pp_comp_full_sev,
  `Hurdle-Gamma` = freq_te$pp_hurdle,
  `Tweedie-win` = freq_te$pp_tw_win,
  `Tweedie-raw` = freq_te$pp_tw_raw
)
pp_rows <- lapply(names(pp_models), function(nm) {
  p <- pp_models[[nm]]
  if (all(is.na(p))) return(NULL)
  # Tweedie-raw 已经直接学原始总额；其余模型先学主体/缩尾，再加训练集附加
  p_raw_train <- if (identical(nm, "Tweedie-raw")) p else p * load_train
  p_raw_full  <- if (identical(nm, "Tweedie-raw")) p else p * load_full
  data.frame(model = nm,
             gini_win = gini_u(p, freq_te$total_claim_win),
             gini_win_expo = gini_w(p, freq_te$total_claim_win, freq_te$Exposure),
             gini_raw = gini_u(p, freq_te$total_claim),
             gini_raw_expo = gini_w(p, freq_te$total_claim, freq_te$Exposure),
             top10_win = top_policy(p, freq_te$total_claim_win),
             top10_win_expo = top_expo(p, freq_te$total_claim_win, freq_te$Exposure),
             top10_raw = top_policy(p, freq_te$total_claim),
             top10_raw_expo = top_expo(p, freq_te$total_claim, freq_te$Exposure),
             cal_body = sum(p * freq_te$Exposure) / sum(freq_te$total_claim_win),
             cal_raw_trainload = sum(p_raw_train * freq_te$Exposure) / sum(freq_te$total_claim),
             cal_raw_full = sum(p_raw_full * freq_te$Exposure) / sum(freq_te$total_claim))
})
pp_tab <- do.call(rbind, pp_rows)
print(pp_tab)

# 每个模型的十分位校准，输出长表
dec_long <- do.call(rbind, lapply(names(pp_models), function(nm) {
  p <- pp_models[[nm]]
  if (all(is.na(p))) return(NULL)
  d <- decile_tab(p, freq_te$total_claim_win, freq_te$Exposure)
  d$model <- nm
  d
}))
dec_long <- dec_long[, c("model", "bin", "n", "exposure", "pred_pp", "obs_cost", "ratio", "loss_share")]
print(dec_long[dec_long$model == "Compound-NB-Gamma", ])
write.csv(dec_long, file.path(resdir, "model_search_decile.csv"), row.names = FALSE, fileEncoding = "UTF-8")

write.csv(freq_tab, file.path(resdir, "model_search_freq.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(sev_tab, file.path(resdir, "model_search_severity.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cls_tab, file.path(resdir, "model_search_classification.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(pp_tab, file.path(resdir, "model_search_purepremium.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# 保存候选模型，供后续 CV 或 app 复用
saveRDS(list(
  m_pois = m_pois, m_nb = m_nb, m_nb_int = m_nb_int, m_gam_nb = m_gam_nb,
  m_occ = m_occ, m_count_pos = m_count_pos,
  m_gamma = m_gamma, m_gamma_full = m_gamma_full, m_lnorm = m_lnorm,
  m_lnorm_full = m_lnorm_full, m_gam_gamma = m_gam_gamma,
  m_logit = m_logit, m_logit_off = m_logit_off, m_cloglog = m_cloglog,
  m_cloglog_gam = m_cloglog_gam,
  m_tw_win = m_tw_win, m_tw_raw = m_tw_raw,
  rhs_full = rhs_full, rhs_sev = rhs_sev, rhs_sev_full = rhs_sev_full,
  load_train = load_train, load_full = load_full, split = split,
  seed = 20261203, fitted_at = Sys.time()
), file.path(resdir, "models_search.rds"))
cat("\nMODEL_SEARCH_DONE\n")
sink()
cat("MODEL_SEARCH_DONE\n")
