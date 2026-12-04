# ============================================================
# 04_validation.R
# 车险定价与风险分层 —— 样本外评估、交叉验证、稳健性与风险分层
# 输入: results/models_train.rds, data/processed/*
# 输出: results/validation_*.csv, tier_table.csv, decile_table.csv,
#       lorenz.csv, cv_summary.csv, bootstrap_ci.csv, robustness*.csv,
#       figures/10-20
# ============================================================

set.seed(20261203)
suppressPackageStartupMessages({
  library(dplyr); library(ggplot2); library(pROC); library(mgcv); library(MASS); library(patchwork)
})

.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
.code_dir <- if (length(.script)) dirname(.script) else "code"
source(file.path(.code_dir, "00_paths.R"))
root <- project_root()
resdir <- file.path(root, "results")
figdir <- file.path(root, "figures")

sink(file.path(resdir, "validation_log.txt"), split = TRUE)
cat("================ 样本外评估日志 ================\n")
cat("时间:", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n\n")

# ---------- 0. 载入与预处理 ----------
models <- readRDS(file.path(resdir, "models_train.rds"))
split  <- readRDS(file.path(resdir, "split.rds"))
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

# 保单级主体赔款（99% 缩尾）——与强度模型目标一致，用于主体校准
body <- claims %>% group_by(IDpol) %>% summarise(body_loss = sum(ClaimAmount_win), .groups = "drop")
freq <- left_join(freq, body, by = "IDpol")
freq$body_loss[is.na(freq$body_loss)] <- 0

freq_te <- freq[split$test, ]
claims_te <- claims[claims$IDpol %in% freq_te$IDpol, ]

# 大额赔款附加：组合级（全样本）实付/主体赔款比
load_large <- sum(claims$ClaimAmount) / sum(claims$ClaimAmount_win)
cat("大额赔款附加系数（全样本）:", round(load_large, 4), "\n")
cat("测试集实付/主体赔款:", round(sum(freq_te$total_claim) / sum(freq_te$body_loss), 4), "\n\n")

# ---------- 1. 指标函数 ----------
pois_dev <- function(y, mu) { 2 * sum(ifelse(y == 0, mu, y * log(y / mu) - (y - mu))) }
nb_dev <- function(y, mu, theta) {
  2 * sum(ifelse(y == 0, (y + theta) * log(theta / (mu + theta)),
                 y * log(y / mu) - (y + theta) * log((y + theta) / (mu + theta))))
}
gam_dev  <- function(y, mu) { 2 * sum((y - mu) / mu - log(y / mu)) }
mae  <- function(y, yhat) mean(abs(y - yhat))
rmse <- function(y, yhat) sqrt(mean((y - yhat)^2))
auc_safe <- function(y, p) as.numeric(pROC::auc(pROC::roc(y, p, quiet = TRUE)))
pr_auc <- function(y, p) {
  o <- order(p, decreasing = TRUE)
  yy <- y[o]; pp <- p[o]
  tp <- cumsum(yy); fp <- cumsum(1 - yy)
  prec <- tp / (tp + fp); rec <- tp / sum(yy)
  prec <- c(1, prec); rec <- c(0, rec)
  sum(diff(rec) * (head(prec, -1) + tail(prec, -1)) / 2)
}
gini_loss <- function(pred, loss) {
  o <- order(pred, decreasing = TRUE)
  cum_loss <- cumsum(loss[o]) / sum(loss)
  cum_n <- seq_along(loss) / length(loss)
  area <- sum(diff(c(0, cum_n)) * (head(c(0, cum_loss), -1) + tail(c(0, cum_loss), -1)) / 2)
  2 * area - 1
}

# ---------- 2. 样本外预测 ----------
freq_te$pred_rate_nb   <- predict(models$m_nb, newdata = freq_te, type = "response") / freq_te$Exposure
freq_te$pred_rate_pois <- predict(models$m_pois, newdata = freq_te, type = "response") / freq_te$Exposure
freq_te$pred_sev_gamma <- predict(models$m_gamma, newdata = freq_te, type = "response")
freq_te$pred_sev_lnorm <- exp(predict(models$m_lognorm, newdata = freq_te) +
                                summary(models$m_lognorm)$sigma^2 / 2)
freq_te$pred_p_claim   <- predict(models$m_logit, newdata = freq_te, type = "response")
freq_te$pred_body      <- freq_te$pred_rate_nb * freq_te$pred_sev_gamma
freq_te$pred_pp_nb     <- freq_te$pred_body * load_large
freq_te$pred_pp_pois   <- freq_te$pred_rate_pois * freq_te$pred_sev_gamma * load_large
freq_te$pred_pp_tw     <- predict(models$m_tw, newdata = freq_te, type = "response") / freq_te$Exposure
freq_te$obs_rate       <- freq_te$paid_claim_n / freq_te$Exposure
freq_te$obs_loss_cost  <- freq_te$total_claim / freq_te$Exposure
freq_te$obs_body_cost  <- freq_te$body_loss / freq_te$Exposure

# 保存测试集预测，供 Shiny 的分类阈值与校准演示复用（避免界面里重复拟合）
saveRDS(freq_te[, c("IDpol", "Exposure", "claim_occurred", "paid_claim_n",
                    "total_claim", "body_loss", "obs_rate", "obs_loss_cost",
                    "pred_rate_nb", "pred_sev_gamma", "pred_p_claim",
                    "pred_body", "pred_pp_nb", "pred_pp_tw", "pred_pp_pois")],
        file.path(resdir, "test_predictions.rds"))

claims_te$pred_sev <- predict(models$m_gamma, newdata = claims_te, type = "response")

cat("== 1. 频率模型（测试集，已决赔案口径）==\n")
freq_metrics <- rbind(
  data.frame(model = "Poisson（基线）",
             deviance = pois_dev(freq_te$paid_claim_n, freq_te$pred_rate_pois * freq_te$Exposure),
             MAE_rate = mae(freq_te$obs_rate, freq_te$pred_rate_pois),
             RMSE_rate = rmse(freq_te$obs_rate, freq_te$pred_rate_pois)),
  data.frame(model = "NB（扩展）",
             deviance = pois_dev(freq_te$paid_claim_n, freq_te$pred_rate_nb * freq_te$Exposure),
             MAE_rate = mae(freq_te$obs_rate, freq_te$pred_rate_nb),
             RMSE_rate = rmse(freq_te$obs_rate, freq_te$pred_rate_nb))
)
print(freq_metrics)

cat("\n== 2. 强度模型（测试集赔付记录，99% 缩尾口径）==\n")
phi <- summary(models$m_gamma)$dispersion
mu_g <- claims_te$pred_sev
gam_ll <- sum(dgamma(claims_te$ClaimAmount_win, shape = 1 / phi, scale = mu_g * phi, log = TRUE))
mu_l <- predict(models$m_lognorm, newdata = claims_te)
sig <- summary(models$m_lognorm)$sigma
ln_ll <- sum(dlnorm(claims_te$ClaimAmount_win, meanlog = mu_l, sdlog = sig, log = TRUE))
sev_metrics <- data.frame(
  model = c("Gamma（基线）", "log-normal（对比）"),
  deviance = c(gam_dev(claims_te$ClaimAmount_win, mu_g), NA),
  MAE = c(mae(claims_te$ClaimAmount_win, mu_g),
          mae(claims_te$ClaimAmount_win, exp(mu_l + sig^2 / 2))),
  RMSE = c(rmse(claims_te$ClaimAmount_win, mu_g),
           rmse(claims_te$ClaimAmount_win, exp(mu_l + sig^2 / 2))),
  log_score = c(gam_ll / nrow(claims_te), ln_ll / nrow(claims_te))
)
print(sev_metrics)

cat("\n== 3. 出险分类（测试集，报案口径）==\n")
y <- freq_te$claim_occurred; p <- freq_te$pred_p_claim
auc_v <- auc_safe(y, p); pr_v <- pr_auc(y, p)
brier <- mean((p - y)^2)
cal <- glm(y ~ qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6)), family = binomial)
cal_coef <- coef(cal)
ks <- max(abs(cumsum(y[order(p, decreasing = TRUE)]) / sum(y) -
               cumsum(1 - y[order(p, decreasing = TRUE)]) / sum(1 - y)))
best <- pROC::coords(pROC::roc(y, p, quiet = TRUE), "best", ret = "threshold")
thr <- best$threshold[1]
conf <- table(factor(p >= thr, levels = c(FALSE, TRUE)), factor(y, levels = c(0, 1)))
cls_metrics <- data.frame(AUC = auc_v, PR_AUC = pr_v, Brier = brier,
                          KS = ks, cal_intercept = unname(cal_coef[1]),
                          cal_slope = unname(cal_coef[2]), threshold = thr)
print(cls_metrics); print(conf)
cat("报案基准率:", round(mean(y) * 100, 2), "%\n")

cat("\n== 4. 纯保费排序（测试集）==\n")
gini_nb   <- gini_loss(freq_te$pred_pp_nb, freq_te$total_claim)
gini_pois <- gini_loss(freq_te$pred_pp_pois, freq_te$total_claim)
gini_tw   <- gini_loss(freq_te$pred_pp_tw, freq_te$total_claim)
gini_p    <- gini_loss(freq_te$pred_p_claim, freq_te$total_claim)
gini_body <- gini_loss(freq_te$pred_body, freq_te$body_loss)
cat(sprintf("Gini: 频率×强度 %.4f | Poisson组合 %.4f | Tweedie %.4f | 仅出险概率 %.4f | 主体赔款口径 %.4f\n",
            gini_nb, gini_pois, gini_tw, gini_p, gini_body))
top10 <- function(pred, loss = freq_te$total_claim) {
  o <- order(pred, decreasing = TRUE); k <- ceiling(0.1 * length(pred))
  sum(loss[o][1:k]) / sum(loss)
}
cat("Top10% 风险捕获赔付占比: 组合", round(top10(freq_te$pred_pp_nb) * 100, 1),
    "% | Tweedie", round(top10(freq_te$pred_pp_tw) * 100, 1),
    "% | 仅出险概率", round(top10(freq_te$pred_p_claim) * 100, 1), "%\n")
cal_body  <- sum(freq_te$pred_body * freq_te$Exposure) / sum(freq_te$body_loss)
cal_total <- sum(freq_te$pred_pp_nb * freq_te$Exposure) / sum(freq_te$total_claim)
cat("主体纯保费/主体赔款:", round(cal_body, 3),
    " 含大额附加/实付赔款:", round(cal_total, 3), "\n")
cor_spear <- cor(freq_te$pred_pp_nb, freq_te$pred_pp_tw, method = "spearman")
cat("组合 vs Tweedie Spearman:", round(cor_spear, 3), "\n")

# ---------- 5. Lorenz 曲线与十分位表 ----------
lorenz_df <- do.call(rbind, lapply(seq_along(list(freq_te$pred_pp_nb, freq_te$pred_pp_tw, freq_te$pred_p_claim)), function(i) {
  nm <- c("频率×强度", "Tweedie", "仅出险概率")[i]
  pred <- list(freq_te$pred_pp_nb, freq_te$pred_pp_tw, freq_te$pred_p_claim)[[i]]
  o <- order(pred, decreasing = TRUE)
  data.frame(model = nm, cum_policy = seq_along(pred) / length(pred),
             cum_loss = cumsum(freq_te$total_claim[o]) / sum(freq_te$total_claim))
}))
write.csv(do.call(rbind, lapply(split(lorenz_df, lorenz_df$model), function(d) d[seq(1, nrow(d), by = 50), ])),
          file.path(resdir, "lorenz.csv"), row.names = FALSE, fileEncoding = "UTF-8")

dec <- freq_te %>%
  mutate(decile = ntile(pred_pp_nb, 10)) %>%
  group_by(decile) %>%
  summarise(n = n(), exposure = sum(Exposure),
            pred_pp = weighted.mean(pred_pp_nb, Exposure),
            pred_rate = weighted.mean(pred_rate_nb, Exposure),
            obs_cost = sum(total_claim) / sum(Exposure),
            obs_body_cost = sum(body_loss) / sum(Exposure),
            obs_rate = sum(paid_claim_n) / sum(Exposure),
            loss_share = sum(total_claim) / sum(freq_te$total_claim),
            .groups = "drop") %>%
  mutate(lift = obs_cost / (sum(freq_te$total_claim) / sum(freq_te$Exposure)))
print(dec)
write.csv(dec, file.path(resdir, "decile_table.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 6. 风险分层（五档） ----------
tiers <- freq_te %>%
  mutate(tier = cut(pred_pp_nb,
                    breaks = quantile(pred_pp_nb, probs = seq(0, 1, 0.2)),
                    include.lowest = TRUE, labels = c("A 低风险", "B 中低", "C 中风险", "D 中高", "E 高风险"))) %>%
  group_by(tier) %>%
  summarise(n = n(), share = n() / nrow(freq_te),
            exposure = sum(Exposure),
            pred_pp = weighted.mean(pred_pp_nb, Exposure),
            obs_cost = sum(total_claim) / sum(Exposure),
            obs_body_cost = sum(body_loss) / sum(Exposure),
            loss_share = sum(total_claim) / sum(freq_te$total_claim),
            avg_claim_rate = weighted.mean(obs_rate, Exposure), .groups = "drop") %>%
  mutate(lift = obs_cost / (sum(freq_te$total_claim) / sum(freq_te$Exposure)),
         premium_index = pred_pp / weighted.mean(pred_pp, exposure))
print(tiers)
write.csv(tiers, file.path(resdir, "tier_table.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 7. 5 折交叉验证 ----------
cat("\n== 7. 5 折交叉验证 ==\n")
f_freq <- as.formula(paste("paid_claim_n ~", models$rhs_full, "+ offset(log(Exposure))"))
f_sev  <- as.formula(paste("ClaimAmount_win ~", models$rhs_sev))
f_cls  <- as.formula(paste("claim_occurred ~", models$rhs_full))
f_tw   <- as.formula(paste("total_claim ~", models$rhs_full, "+ offset(log(Exposure))"))

folds <- 5
set.seed(20261203)
fold_id <- integer(nrow(freq))
strata_cv <- interaction(freq$claim_occurred, freq$paid_occurred, drop = TRUE)
for (s in levels(strata_cv)) {
  idx <- which(strata_cv == s)
  fold_id[idx] <- sample(rep(1:folds, length.out = length(idx)))
}
cv_pred <- data.frame(
  pred_rate_pois = rep(NA_real_, nrow(freq)), pred_rate_nb = rep(NA_real_, nrow(freq)),
  pred_p_claim = rep(NA_real_, nrow(freq)), pred_sev = rep(NA_real_, nrow(freq)),
  pred_pp_tw = rep(NA_real_, nrow(freq))
)
fold_metrics <- matrix(NA_real_, folds, 3,
                       dimnames = list(NULL, c("gini", "top10", "auc")))
for (k in 1:folds) {
  tr <- which(fold_id != k); te <- which(fold_id == k)
  dtr <- freq[tr, ]; dte <- freq[te, ]
  ctr <- claims[claims$IDpol %in% dtr$IDpol, ]
  m_p <- glm(f_freq, family = poisson, data = dtr)
  m_n <- MASS::glm.nb(f_freq, data = dtr, control = glm.control(maxit = 60))
  m_g <- glm(f_sev, family = Gamma(link = "log"), data = ctr)
  m_c <- glm(f_cls, family = binomial, data = dtr)
  m_t <- gam(f_tw, family = Tweedie(p = 1.5, link = "log"), data = dtr, method = "REML")
  cv_pred$pred_rate_pois[te] <- predict(m_p, newdata = dte, type = "response") / dte$Exposure
  cv_pred$pred_rate_nb[te] <- predict(m_n, newdata = dte, type = "response") / dte$Exposure
  cv_pred$pred_p_claim[te] <- predict(m_c, newdata = dte, type = "response")
  cv_pred$pred_sev[te] <- predict(m_g, newdata = dte, type = "response")
  cv_pred$pred_pp_tw[te] <- predict(m_t, newdata = dte, type = "response") / dte$Exposure
  pp_fold <- cv_pred$pred_rate_nb[te] * cv_pred$pred_sev[te] * load_large
  fold_metrics[k, "gini"]  <- gini_loss(pp_fold, dte$total_claim)
  fold_metrics[k, "top10"] <- top10(pp_fold, dte$total_claim)
  fold_metrics[k, "auc"]   <- auc_safe(dte$claim_occurred, cv_pred$pred_p_claim[te])
  cat("fold", k, "完成\n")
}
cv_pred$pred_pp_nb <- cv_pred$pred_rate_nb * cv_pred$pred_sev * load_large
cv_summary <- data.frame(
  metric = c("Poisson偏差(频率)", "NB偏差(频率)", "AUC(出险)", "PR-AUC(出险)",
             "Gini(联合纯保费, pooled)", "Gini(Tweedie, pooled)",
             "Gini(5折均值)", "Top10%捕获(5折均值)",
             "主体校准比", "含附加/实付比"),
  value = c(pois_dev(freq$paid_claim_n, cv_pred$pred_rate_pois * freq$Exposure),
            pois_dev(freq$paid_claim_n, cv_pred$pred_rate_nb * freq$Exposure),
            auc_safe(freq$claim_occurred, cv_pred$pred_p_claim),
            pr_auc(freq$claim_occurred, cv_pred$pred_p_claim),
            gini_loss(cv_pred$pred_pp_nb, freq$total_claim),
            gini_loss(cv_pred$pred_pp_tw, freq$total_claim),
            mean(fold_metrics[, "gini"]),
            mean(fold_metrics[, "top10"]),
            sum(cv_pred$pred_rate_nb * cv_pred$pred_sev * freq$Exposure) / sum(freq$body_loss),
            sum(cv_pred$pred_pp_nb * freq$Exposure) / sum(freq$total_claim))
)
print(cv_summary)
cat("分折 Gini:", paste(round(fold_metrics[, "gini"], 3), collapse = " / "),
    " 分折 Top10 捕获:", paste(round(fold_metrics[, "top10"] * 100, 1), collapse = " / "), "%\n")
cat("全样本 CV Top10% 捕获:", round(top10(cv_pred$pred_pp_nb, freq$total_claim) * 100, 1), "%\n")
ref_rate <- as.numeric(predict(models$m_nb, newdata = freq[split$test, ], type = "response")) /
  freq$Exposure[split$test]
ref_sev <- as.numeric(predict(models$m_gamma, newdata = freq[split$test, ], type = "response"))
ref_pp <- ref_rate * ref_sev * load_large
cat("CV 预测与主模型预测（测试行）Spearman：频率",
    round(cor(cv_pred$pred_rate_nb[split$test], ref_rate, method = "spearman"), 3),
    " 强度", round(cor(cv_pred$pred_sev[split$test], ref_sev, method = "spearman"), 3),
    " 纯保费", round(cor(cv_pred$pred_pp_nb[split$test], ref_pp, method = "spearman"), 3), "\n")
cat("CV 在测试行上的 Gini:",
    round(gini_loss(cv_pred$pred_pp_nb[split$test], freq$total_claim[split$test]), 3),
    "（供与单次切分 0.469 对照）\n")
write.csv(cv_summary, file.path(resdir, "cv_summary.csv"), row.names = FALSE, fileEncoding = "UTF-8")
saveRDS(cv_pred, file.path(resdir, "cv_pred.rds"))

# ---------- 8. Bootstrap 置信区间 ----------
cat("\n== 8. Bootstrap（200 次）==\n")
set.seed(20261203)
B <- 200
boot <- matrix(NA_real_, B, 4)
for (b in 1:B) {
  i <- sample(seq_len(nrow(freq_te)), replace = TRUE)
  boot[b, ] <- c(auc_safe(freq_te$claim_occurred[i], freq_te$pred_p_claim[i]),
                 gini_loss(freq_te$pred_pp_nb[i], freq_te$total_claim[i]),
                 gini_loss(freq_te$pred_pp_tw[i], freq_te$total_claim[i]),
                 gini_loss(freq_te$pred_p_claim[i], freq_te$total_claim[i]))
}
boot_ci <- data.frame(
  metric = c("AUC", "Gini 频率×强度", "Gini Tweedie", "Gini 仅出险概率"),
  estimate = c(auc_v, gini_nb, gini_tw, gini_p),
  ci_low = apply(boot, 2, quantile, 0.025),
  ci_high = apply(boot, 2, quantile, 0.975)
)
print(boot_ci)
write.csv(boot_ci, file.path(resdir, "bootstrap_ci.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 9. 稳健性 ----------
cat("\n== 9. 稳健性 ==\n")
claims_tr <- claims[claims$IDpol %in% freq[split$train, ]$IDpol, ]
q95 <- quantile(claims_tr$ClaimAmount, 0.95)
claims_tr95 <- claims_tr; claims_tr95$ClaimAmount_win <- pmin(claims_tr95$ClaimAmount, q95)
m_g95 <- glm(f_sev, family = Gamma(link = "log"), data = claims_tr95)
freq_te$pred_pp_w95 <- freq_te$pred_rate_nb * predict(m_g95, newdata = freq_te, type = "response") * load_large
gini_w95 <- gini_loss(freq_te$pred_pp_w95, freq_te$total_claim)
cat("99% 缩尾 Gini:", round(gini_nb, 4), " 95% 缩尾 Gini:", round(gini_w95, 4),
    " 排序相关性:", round(cor(freq_te$pred_pp_nb, freq_te$pred_pp_w95, method = "spearman"), 3), "\n")

m_tw13 <- gam(f_tw, family = Tweedie(p = 1.3, link = "log"), data = freq[split$train, ], method = "REML")
m_tw17 <- gam(f_tw, family = Tweedie(p = 1.7, link = "log"), data = freq[split$train, ], method = "REML")
pp13 <- predict(m_tw13, newdata = freq_te, type = "response") / freq_te$Exposure
pp17 <- predict(m_tw17, newdata = freq_te, type = "response") / freq_te$Exposure
cat("Tweedie p=1.3/1.7 Gini:", round(gini_loss(pp13, freq_te$total_claim), 4),
    round(gini_loss(pp17, freq_te$total_claim), 4),
    " 与 p=1.5 排序相关:", round(cor(pp13, freq_te$pred_pp_tw, method = "spearman"), 3),
    round(cor(pp17, freq_te$pred_pp_tw, method = "spearman"), 3), "\n")
sens <- data.frame(
  scenario = c("主口径（99%缩尾，p=1.5）", "强度95%缩尾", "Tweedie p=1.3", "Tweedie p=1.7"),
  gini = c(gini_nb, gini_w95, gini_loss(pp13, freq_te$total_claim), gini_loss(pp17, freq_te$total_claim)),
  spearman_vs_main = c(1, cor(freq_te$pred_pp_nb, freq_te$pred_pp_w95, method = "spearman"),
                       cor(freq_te$pred_pp_tw, pp13, method = "spearman"),
                       cor(freq_te$pred_pp_tw, pp17, method = "spearman"))
)
print(sens)
write.csv(sens, file.path(resdir, "robustness.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# 非线性扩展检查：GAM 逻辑回归 / GAM 负二项
cat("\n非线性扩展检查:\n")
m_gam_cls <- gam(claim_occurred ~ s(VehAge, k = 6) + s(DrivAge, k = 6) + s(BonusMalus, k = 8) +
                   s(log_density, k = 6) + Area + VehPower + veh_age_group + driv_age_group +
                   bm_group + VehBrand + VehGas + Region,
                 family = binomial, data = freq[split$train, ], method = "REML")
p_gam_cls <- predict(m_gam_cls, newdata = freq_te, type = "response")
auc_gam <- auc_safe(freq_te$claim_occurred, p_gam_cls)
m_gam_nb <- gam(paid_claim_n ~ s(VehAge, k = 6) + s(DrivAge, k = 6) + s(BonusMalus, k = 8) +
                  s(log_density, k = 6) + Area + VehPower + veh_age_group + driv_age_group +
                  bm_group + VehBrand + VehGas + Region + offset(log(Exposure)),
                family = nb(), data = freq[split$train, ], method = "REML")
pr_gam_nb <- predict(m_gam_nb, newdata = freq_te, type = "response")
theta_gam <- tryCatch(m_gam_nb$family$getTheta(TRUE), error = function(e) NA_real_)
dev_gam_nb <- if (is.na(theta_gam)) NA_real_ else nb_dev(freq_te$paid_claim_n, pr_gam_nb, theta_gam)
dev_nb <- nb_dev(freq_te$paid_claim_n, freq_te$pred_rate_nb * freq_te$Exposure, models$m_nb$theta)
nonlin <- data.frame(
  check = c("logistic AUC", "logistic AIC", "GAM-logistic AUC", "GAM-logistic AIC",
            "NB 测试偏差", "GAM-NB 测试偏差"),
  value = c(round(auc_v, 4), round(AIC(models$m_logit), 1), round(auc_gam, 4),
            round(AIC(m_gam_cls), 1), round(dev_nb, 1), round(dev_gam_nb, 1))
)
print(nonlin)
write.csv(nonlin, file.path(resdir, "nonlinear_check.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 10. 抽样代表性检验 ----------
cat("\n== 10. 抽样代表性检验（对比全量）==\n")
suppressPackageStartupMessages(library(foreign))
full <- read.arff(file.path(root, "data", "raw", "freMTPL2freq.arff"))
full$claim_occurred <- full$ClaimNb > 0
full <- full[full$Exposure <= 1, ]
comp_tab <- data.frame(
  indicator = c("样本量", "报案率(%)", "平均曝光", "驾龄中位数", "车龄中位数", "奖惩系数中位数"),
  full = c(nrow(full), round(mean(full$claim_occurred) * 100, 2), round(mean(full$Exposure), 3),
           median(full$DrivAge), median(full$VehAge), median(full$BonusMalus)),
  sample = c(nrow(freq), round(mean(freq$claim_occurred) * 100, 2), round(mean(freq$Exposure), 3),
             median(freq$DrivAge), median(freq$VehAge), median(freq$BonusMalus))
)
print(comp_tab)
write.csv(comp_tab, file.path(resdir, "sample_representativeness.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 11. 最终模型（全样本重拟合，供 Shiny 使用） ----------
cat("\n== 11. 全样本重拟合 ==\n")
m_pois_f  <- glm(f_freq, family = poisson, data = freq)
m_nb_f    <- MASS::glm.nb(f_freq, data = freq, control = glm.control(maxit = 60))
m_gam_f   <- glm(f_sev, family = Gamma(link = "log"), data = claims)
m_logit_f <- glm(f_cls, family = binomial, data = freq)
m_tw_f    <- gam(f_tw, family = Tweedie(p = 1.5, link = "log"), data = freq, method = "REML")
models_final <- list(m_pois = m_pois_f, m_nb = m_nb_f, m_gamma = m_gam_f,
                     m_lognorm = models$m_lognorm, m_logit = m_logit_f, m_tw = m_tw_f,
                     load_large = load_large, seed = 20261203, fitted_at = Sys.time())
saveRDS(models_final, file.path(resdir, "models.rds"))

freq$pred_body_final <- predict(m_nb_f, newdata = freq, type = "response") / freq$Exposure *
  predict(m_gam_f, newdata = freq, type = "response")
freq$pred_pp_final <- freq$pred_body_final * load_large
freq$pred_p_final <- predict(m_logit_f, newdata = freq, type = "response")
freq$pred_tw_final <- predict(m_tw_f, newdata = freq, type = "response") / freq$Exposure
saveRDS(freq[, c("IDpol", "pred_pp_final", "pred_p_final", "pred_tw_final")],
        file.path(resdir, "freq_pred_final.rds"))

# 关键指标汇总
summary_out <- data.frame(
  item = c("测试保单数", "测试赔付记录数", "AUC", "PR-AUC", "Brier",
           "Gini(组合纯保费)", "Gini(Tweedie)", "Gini(仅出险概率)", "Gini(主体赔款口径)",
           "Top10%赔付捕获率", "主体校准比", "含附加/实付比", "组合-Tweedie Spearman",
           "训练集NB theta", "Gamma dispersion", "大额赔款附加系数"),
  value = c(nrow(freq_te), nrow(claims_te), round(auc_v, 3), round(pr_v, 3), round(brier, 4),
            round(gini_nb, 4), round(gini_tw, 4), round(gini_p, 4), round(gini_body, 4),
            round(top10(freq_te$pred_pp_nb) * 100, 1),
            round(cal_body, 3), round(cal_total, 3), round(cor_spear, 3),
            round(models$m_nb$theta, 2), round(phi, 4), round(load_large, 3))
)
print(summary_out)
write.csv(summary_out, file.path(resdir, "validation_summary.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 12. 图形输出 ----------
cat("\n== 12. 图形输出 ==\n")
pal <- c("#2C7FB8", "#D73027")
theme_set(theme_minimal(base_size = 11))

p10 <- ggplot(lorenz_df, aes(x = cum_policy, y = cum_loss, color = model)) +
  geom_line(linewidth = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = 2, color = "grey50") +
  scale_color_manual(values = c("频率×强度" = "#2C7FB8", "Tweedie" = "#D73027",
                                "仅出险概率" = "#7F7F7F"), name = "排序依据") +
  labs(x = "按预测风险从高到低累计的保单占比", y = "累计赔付占比",
       title = "Lorenz 曲线：风险排序把赔付集中在少数保单",
       subtitle = sprintf("Gini：组合纯保费 %.3f，Tweedie %.3f；机会线为对角线", gini_nb, gini_tw)) +
  theme(legend.position = c(0.72, 0.18), legend.background = element_blank())
ggsave(file.path(figdir, "10_lorenz.png"), p10, width = 7, height = 4.6, dpi = 150)

p11a <- ggplot(dec, aes(x = factor(decile), y = loss_share)) +
  geom_col(fill = "#2C7FB8") +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "风险十分位（1=最低）", y = "赔付占比", title = "各风险十分位的赔付占比")
p11b <- ggplot(dec, aes(x = decile, y = lift)) +
  geom_line(color = "#D73027", linewidth = 1) + geom_point(color = "#D73027", size = 2) +
  geom_hline(yintercept = 1, linetype = 2, color = "grey50") +
  labs(x = "风险十分位", y = "提升倍数（相对组合均值）", title = "高风险十分位的赔付成本提升")
ggsave(file.path(figdir, "11_decile_lift.png"), p11a / p11b, width = 8, height = 6.4, dpi = 150)

roc_obj <- pROC::roc(y, p, quiet = TRUE)
prdf <- local({
  o <- order(p, decreasing = TRUE); yy <- y[o]; pp <- p[o]
  tp <- cumsum(yy); fp <- cumsum(1 - yy)
  data.frame(recall = tp / sum(yy), precision = tp / (tp + fp))
})
p12a <- ggplot(data.frame(x = 1 - roc_obj$specificities, y = roc_obj$sensitivities),
               aes(x = x, y = y)) +
  geom_line(color = "#2C7FB8", linewidth = 1) + geom_abline(linetype = 2, color = "grey50") +
  coord_equal() +
  labs(x = "假正率（1-特异度）", y = "真正率（召回）", title = sprintf("ROC（AUC = %.3f）", auc_v))
p12b <- ggplot(prdf, aes(x = recall, y = precision)) +
  geom_line(color = "#D73027", linewidth = 1) +
  geom_hline(yintercept = mean(y), linetype = 2, color = "grey50") +
  labs(x = "召回率", y = "精确率", title = sprintf("PR 曲线（PR-AUC = %.3f）", pr_v))
ggsave(file.path(figdir, "12_roc_pr.png"), p12a / p12b, width = 7, height = 7, dpi = 150)

cls_dec <- freq_te %>% mutate(bin = ntile(pred_p_claim, 10)) %>%
  group_by(bin) %>% summarise(pred = mean(pred_p_claim), obs = mean(claim_occurred), .groups = "drop")
p13 <- ggplot(cls_dec, aes(x = pred, y = obs)) +
  geom_abline(linetype = 2, color = "grey50") +
  geom_point(color = "#2C7FB8", size = 2.2) +
  geom_line(color = "#2C7FB8", linewidth = 0.8) +
  scale_x_continuous(labels = scales::percent) + scale_y_continuous(labels = scales::percent) +
  labs(x = "预测报案概率（十分位均值）", y = "实际报案率",
       title = "分类模型校准：预测概率与实际频率贴合",
       subtitle = sprintf("Brier = %.4f；校准斜率 = %.3f", brier, unname(cal_coef[2])))
ggsave(file.path(figdir, "13_calibration.png"), p13, width = 6.2, height = 4.6, dpi = 150)

p14 <- ggplot(tiers, aes(x = tier, y = obs_cost, fill = tier)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = sprintf("提升 %.2fx", lift)), vjust = -0.4, size = 3) +
  scale_fill_brewer(palette = "Blues") +
  labs(x = "风险档位", y = "实测赔付成本（元/保单年）",
       title = "五档风险分层：高风险档的赔付成本显著更高") +
  theme(axis.text.x = element_text(angle = 15, hjust = 1))
ggsave(file.path(figdir, "14_tier.png"), p14, width = 7.2, height = 4.6, dpi = 150)

coef_tab <- read.csv(file.path(resdir, "coef_freq_nb_key.csv"), stringsAsFactors = FALSE)
coef_tab <- coef_tab[coef_tab$term != "(Intercept)", ]
coef_tab$rank <- abs(log(coef_tab$estimate))
coef_top <- coef_tab %>% arrange(desc(rank)) %>% head(12) %>% arrange(estimate)
coef_top$term <- factor(coef_top$term, levels = coef_top$term)
p15 <- ggplot(coef_top, aes(x = estimate, y = term)) +
  geom_vline(xintercept = 1, linetype = 2, color = "grey50") +
  geom_pointrange(aes(xmin = conf_low, xmax = conf_high), color = "#2C7FB8", size = 0.35) +
  scale_x_log10() +
  labs(x = "发生率比 IRR（对数刻度）", y = NULL,
       title = "频率模型关键因子：奖惩系数与地区效应最强") +
  theme(axis.text.y = element_text(size = 9))
ggsave(file.path(figdir, "15_coef_forest.png"), p15, width = 7.4, height = 5.2, dpi = 150)

p16 <- ggplot(freq_te, aes(x = pred_pp_nb, fill = factor(paid_occurred))) +
  geom_histogram(bins = 50, alpha = 0.75, position = "identity") +
  scale_x_log10() +
  scale_fill_manual(values = c("0" = "#9ECAE1", "1" = "#D73027"),
                    labels = c("未赔付", "有赔付"), name = "") +
  labs(x = "预测纯保费（元/年，对数刻度）", y = "保单数",
       title = "纯保费预测分布：绝大多数保单低风险，长尾对应高赔付") +
  theme(legend.position = c(0.8, 0.8))
ggsave(file.path(figdir, "16_premium_hist.png"), p16, width = 7, height = 4.2, dpi = 150)

res <- residuals(models$m_gamma, type = "deviance")
qq <- data.frame(theo = qnorm(ppoints(length(res))), samp = sort(res))
p17 <- ggplot(qq, aes(x = theo, y = samp)) +
  geom_point(color = "#D73027", size = 0.7, alpha = 0.6) +
  geom_abline(linetype = 2, color = "grey40") +
  labs(x = "理论正态分位数", y = "Gamma 偏差残差分位数",
       title = "强度模型残差 QQ：主体贴合，尾部略厚") +
  coord_cartesian(ylim = quantile(res, c(0.005, 0.995)))
ggsave(file.path(figdir, "17_severity_qq.png"), p17, width = 6, height = 4.4, dpi = 150)

p18 <- ggplot(dec, aes(x = pred_rate, y = obs_rate)) +
  geom_abline(linetype = 2, color = "grey50") +
  geom_point(color = "#2C7FB8", size = 2.2) +
  labs(x = "预测已决赔付率（次/保单年）", y = "实际已决赔付率",
       title = "频率模型十分位校准：预测与实际基本一致") +
  theme_minimal()
ggsave(file.path(figdir, "18_freq_fit.png"), p18, width = 6, height = 4.4, dpi = 150)

p19 <- ggplot(freq_te, aes(x = pred_pp_nb, y = pred_pp_tw)) +
  geom_point(alpha = 0.15, color = "#2C7FB8", size = 0.6) +
  geom_abline(linetype = 2, color = "grey50") +
  scale_x_log10() + scale_y_log10() +
  labs(x = "频率×强度纯保费（对数）", y = "Tweedie 纯保费（对数）",
       title = "两种定价路径高度一致",
       subtitle = sprintf("Spearman = %.3f；差异主要来自零赔付处理", cor_spear)) +
  theme_minimal()
ggsave(file.path(figdir, "19_tweedie_vs_compound.png"), p19, width = 6.4, height = 4.6, dpi = 150)

p20 <- ggplot(sens, aes(x = reorder(scenario, gini), y = gini)) +
  geom_col(fill = "#2C7FB8") + coord_flip() +
  geom_text(aes(label = sprintf("%.3f", gini)), hjust = -0.1, size = 3) +
  scale_y_continuous(limits = c(0, max(sens$gini) * 1.1)) +
  labs(x = NULL, y = "Gini", title = "稳健性：缩尾与 Tweedie p 改变不影响排序能力")
ggsave(file.path(figdir, "20_robustness.png"), p20, width = 7, height = 3.8, dpi = 150)

cat("图形已输出至 figures/\n")

cat("\nVALIDATION_DONE\n")
sink()
cat("VALIDATION_DONE\n")
