# ============================================================
# 11_review_value.R
# 分类复核的业务价值：OOF 与测试集的 Top-k 捕获、精确率、提升与盈亏平衡
# 运行：Rscript code/11_review_value.R
# 产出：results/v2_review_value.csv / v2_review_break_even.csv
# ============================================================

set.seed(20261205)
suppressPackageStartupMessages({ library(dplyr); library(pROC) })

.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
.code_dir <- if (length(.script)) dirname(.script) else "code"
source(file.path(.code_dir, "00_paths.R"))
root <- project_root(); resdir <- file.path(root, "results")

freq <- read.csv(file.path(root, "data", "processed", "freq_sample.csv"), stringsAsFactors = FALSE)
claims <- read.csv(file.path(root, "data", "processed", "claims_sample.csv"), stringsAsFactors = FALSE)

prep_freq <- function(d) {
  d$Area <- factor(d$Area); d$VehPower <- factor(d$VehPower); d$VehBrand <- factor(d$VehBrand)
  d$VehGas <- factor(d$VehGas, levels = c("Regular", "Diesel")); d$Region <- factor(d$Region)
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
freq <- left_join(freq, body_win, by = "IDpol"); freq$total_claim_win[is.na(freq$total_claim_win)] <- 0

rhs_full <- paste("Area + VehPower + veh_age_group + driv_age_group + bm_group +",
                  "VehBrand + VehGas + log_density + Region")
f_cls <- as.formula(paste("claim_occurred ~", rhs_full, "+ offset(log(Exposure))"))
strat <- interaction(freq$Region, freq$claim_occurred, drop = TRUE)
folds <- 5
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

# Platt：用 OOF 线性预测器与标签拟合，避免在测试集上泄漏
platt <- glm(y ~ lp, data = data.frame(
  y = freq$claim_occurred,
  lp = qlogis(pmin(pmax(oof_p, 1e-6), 1 - 1e-6))
), family = binomial)

split <- readRDS(file.path(resdir, "split.rds"))
tr <- freq[-split$test, ]; te <- freq[split$test, ]
m_test <- glm(f_cls, family = binomial("cloglog"), data = tr)
p_test_raw <- as.numeric(predict(m_test, newdata = te, type = "response"))
p_test_cal <- as.numeric(predict(platt, newdata = data.frame(
  lp = qlogis(pmin(pmax(p_test_raw, 1e-6), 1 - 1e-6))
), type = "response"))

review_one <- function(y, amount, p, label, fracs = c(0.05, 0.10, 0.20)) {
  o <- order(p, decreasing = TRUE); base_rate <- mean(y)
  out <- lapply(fracs, function(f) {
    k <- ceiling(f * length(y)); top <- o[1:k]; captured <- sum(y[top])
    data.frame(set = label, frac = f, n_review = k,
               precision = mean(y[top]), recall = captured / sum(y),
               lift = mean(y[top]) / base_rate, captured_claim = captured,
               avg_amount_captured = if (captured > 0) mean(amount[top][y[top] == 1]) else NA_real_)
  })
  do.call(rbind, out)
}

review_tab <- rbind(
  review_one(freq$claim_occurred, freq$total_claim_win, oof_p, "OOF cloglog"),
  review_one(te$claim_occurred, te$total_claim_win, p_test_cal, "Test cloglog+Platt")
)
write.csv(review_tab, file.path(resdir, "v2_review_value.csv"), row.names = FALSE, fileEncoding = "UTF-8")

avg_body_claim <- mean(te$total_claim_win[te$claim_occurred == 1])
break_tab <- data.frame(
  scenario = c("低成本复核", "中成本复核", "高成本复核"),
  review_cost = c(25, 50, 100),
  avg_body_claim = avg_body_claim,
  break_even_precision = c(25, 50, 100) / avg_body_claim
)
write.csv(break_tab, file.path(resdir, "v2_review_break_even.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(review_tab, digits = 4); print(break_tab, digits = 4)
cat("REVIEW_VALUE_DONE\n")
