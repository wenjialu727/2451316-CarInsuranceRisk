# ============================================================
# 10_stability_value.R
# 补两项审查证据：
#   1) 重复 5 折 CV：频率 NB + 强度 Gamma 组合纯保费的稳定性
#   2) 分类复核的业务价值：Top-k 复核捕获率、精确率、盈亏平衡
#
# 运行：Rscript code/10_stability_value.R
# 产出：
#   results/v2_repeated_cv.csv
#   results/v2_repeated_cv_summary.csv
#   results/v2_review_value.csv
#   results/v2_review_break_even.csv
# ============================================================

set.seed(20261204)
suppressPackageStartupMessages({
  library(dplyr); library(MASS); library(pROC)
})

.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
.code_dir <- if (length(.script)) dirname(.script) else "code"
source(file.path(.code_dir, "00_paths.R"))
root <- project_root()
resdir <- file.path(root, "results")

sink(file.path(resdir, "stability_value_log.txt"), split = TRUE)
cat("================ 稳定性与复核价值日志 ================\n")
cat("时间:", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n\n")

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

rhs_full <- paste("Area + VehPower + veh_age_group + driv_age_group + bm_group +",
                  "VehBrand + VehGas + log_density + Region")
rhs_sev <- paste("Area + VehPower + veh_age_group + driv_age_group + bm_group +",
                 "VehGas + log_density")
f_freq <- as.formula(paste("paid_claim_n ~", rhs_full, "+ offset(log(Exposure))"))
f_sev <- as.formula(paste("ClaimAmount_win ~", rhs_sev))
f_cls <- as.formula(paste("claim_occurred ~", rhs_full, "+ offset(log(Exposure))"))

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

# ---------- 1. 重复 5 折 CV：NB × Gamma 组合 ----------
reps <- 3; folds <- 5
strat <- interaction(freq$Region, freq$claim_occurred, drop = TRUE)
rows <- list(); pooled <- list()

for (r in seq_len(reps)) {
  set.seed(20261204 + r)
  fold_id <- integer(nrow(freq))
  for (s in levels(strat)) {
    idx <- which(strat == s)
    fold_id[idx] <- sample(rep(1:folds, length.out = length(idx)))
  }
  oof_pp <- rep(NA_real_, nrow(freq))

  for (k in seq_len(folds)) {
    tr <- freq[fold_id != k, ]; te <- freq[fold_id == k, ]
    ctr <- claims[claims$IDpol %in% tr$IDpol, ]
    m_nb <- tryCatch(glm.nb(f_freq, data = tr, control = glm.control(maxit = 60)),
                     error = function(e) NULL)
    m_gamma <- tryCatch(glm(f_sev, family = Gamma(link = "log"), data = ctr),
                        error = function(e) NULL)
    if (is.null(m_nb) || is.null(m_gamma)) {
      cat("rep", r, "fold", k, "跳过：模型拟合失败\n")
      next
    }
    rate <- as.numeric(predict(m_nb, newdata = te, type = "response")) / te$Exposure
    sev <- as.numeric(predict(m_gamma, newdata = te, type = "response"))
    pp <- rate * sev
    te_pp <- pp
    oof_pp[fold_id == k] <- te_pp
    rows[[length(rows) + 1]] <- data.frame(
      repeat_id = r, fold = k, n_test = nrow(te),
      gini_body = gini_u(pp, te$total_claim_win),
      gini_body_expo = gini_w(pp, te$total_claim_win, te$Exposure),
      top10_body = top_policy(pp, te$total_claim_win),
      top10_body_expo = top_expo(pp, te$total_claim_win, te$Exposure),
      gini_raw = gini_u(pp, te$total_claim),
      gini_raw_expo = gini_w(pp, te$total_claim, te$Exposure),
      top10_raw = top_policy(pp, te$total_claim),
      top10_raw_expo = top_expo(pp, te$total_claim, te$Exposure)
    )
    cat("rep", r, "fold", k, "完成\n")
  }
  pooled[[length(pooled) + 1]] <- data.frame(
    repeat_id = r,
    gini_body = gini_u(oof_pp, freq$total_claim_win),
    gini_body_expo = gini_w(oof_pp, freq$total_claim_win, freq$Exposure),
    top10_body = top_policy(oof_pp, freq$total_claim_win),
    top10_body_expo = top_expo(oof_pp, freq$total_claim_win, freq$Exposure),
    gini_raw = gini_u(oof_pp, freq$total_claim),
    gini_raw_expo = gini_w(oof_pp, freq$total_claim, freq$Exposure),
    top10_raw = top_policy(oof_pp, freq$total_claim),
    top10_raw_expo = top_expo(oof_pp, freq$total_claim, freq$Exposure)
  )
}

rep_tab <- do.call(rbind, rows); pool_tab <- do.call(rbind, pooled)
write.csv(rep_tab, file.path(resdir, "v2_repeated_cv.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(pool_tab, file.path(resdir, "v2_repeated_cv_summary.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(pool_tab, digits = 4)

# ---------- 2. 分类复核的业务价值 ----------
set.seed(20261205)
fold_id <- integer(nrow(freq))
for (s in levels(strat)) {
  idx <- which(strat == s)
  fold_id[idx] <- sample(rep(1:folds, length.out = length(idx)))
}
oof_p <- rep(NA_real_, nrow(freq))
for (k in seq_len(folds)) {
  tr <- freq[fold_id != k, ]; te <- freq[fold_id == k, ]
  m <- glm(f_cls, family = binomial("cloglog"), data = tr)
  oof_p[fold_id == k] <- as.numeric(predict(m, newdata = te, type = "response"))
}
platt <- glm(y ~ lp, data = data.frame(
  y = freq$claim_occurred,
  lp = qlogis(pmin(pmax(oof_p, 1e-6), 1 - 1e-6))
), family = binomial)

# 测试集：训练集拟合，再用 OOF Platt
tr <- freq[-readRDS(file.path(resdir, "split.rds"))$test, ]
m_test <- glm(f_cls, family = binomial("cloglog"), data = tr)
freq_te <- freq[readRDS(file.path(resdir, "split.rds"))$test, ]
p_test_raw <- as.numeric(predict(m_test, newdata = freq_te, type = "response"))
p_test_cal <- as.numeric(predict(platt, newdata = data.frame(
  lp = qlogis(pmin(pmax(p_test_raw, 1e-6), 1 - 1e-6))
), type = "response"))

review_one <- function(y, amount, p, label, fracs = c(0.05, 0.10, 0.20)) {
  o <- order(p, decreasing = TRUE)
  base_rate <- mean(y)
  out <- lapply(fracs, function(f) {
    k <- ceiling(f * length(y))
    top <- o[1:k]
    captured <- sum(y[top])
    data.frame(set = label, frac = f, n_review = k,
               precision = mean(y[top]), recall = captured / sum(y),
               lift = mean(y[top]) / base_rate,
               captured_claim = captured,
               avg_amount_captured = if (captured > 0) mean(amount[top][y[top] == 1]) else NA_real_)
  })
  do.call(rbind, out)
}

review_tab <- rbind(
  review_one(freq$claim_occurred, freq$total_claim_win, oof_p, "OOF cloglog"),
  review_one(freq_te$claim_occurred, freq_te$total_claim_win, p_test_cal, "Test cloglog+Platt")
)
write.csv(review_tab, file.path(resdir, "v2_review_value.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(review_tab, digits = 4)

# 盈亏平衡：复核成本 / 平均主体赔款；用于解释 Top-k 是否值得做
avg_body_claim <- mean(freq_te$total_claim_win[freq_te$claim_occurred == 1])
break_tab <- data.frame(
  scenario = c("低成本复核", "中成本复核", "高成本复核"),
  review_cost = c(25, 50, 100),
  avg_body_claim = avg_body_claim,
  break_even_precision = c(25, 50, 100) / avg_body_claim
)
write.csv(break_tab, file.path(resdir, "v2_review_break_even.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(break_tab, digits = 4)

cat("\nSTABILITY_VALUE_DONE\n")
sink()
cat("STABILITY_VALUE_DONE\n")
