# ============================================================
# 01_preprocess.R
# 车险定价与风险分层 —— 数据预处理流水线
# 输入: data/raw/freMTPL2freq.arff, freMTPL2sev.arff
# 输出: data/processed/freq_sample.csv   (分层抽样后的保单级分析样本)
#       data/processed/claims_sample.csv (抽样保单的赔付级样本, 已关联保单特征)
#       data/processed/preprocess_log.txt
# ============================================================

set.seed(20261203)
suppressPackageStartupMessages({
  library(foreign)
  library(dplyr)
})

.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
.code_dir <- if (length(.script)) dirname(.script) else "code"
source(file.path(.code_dir, "00_paths.R"))
root <- project_root()

rawf <- file.path(root, "data", "raw", "freMTPL2freq.arff")
raws <- file.path(root, "data", "raw", "freMTPL2sev.arff")
outf <- file.path(root, "data", "processed", "freq_sample.csv")
outc <- file.path(root, "data", "processed", "claims_sample.csv")
logf <- file.path(root, "data", "processed", "preprocess_log.txt")

sink(logf, split = TRUE)
cat("================ 预处理日志 ================\n")
cat("时间:", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n\n")

# ---------- 1. 读取原始数据 ----------
cat("== Step 1 读取 ARFF ==\n")
freq <- read.arff(rawf)
sev  <- read.arff(raws)
cat("freq 原始维度:", nrow(freq), "x", ncol(freq), "\n")
cat("sev  原始维度:", nrow(sev), "x", ncol(sev), "\n")
cat("freq 列名:", paste(names(freq), collapse = ", "), "\n\n")

# ---------- 2. 类型整理 ----------
cat("== Step 2 类型整理 ==\n")
freq$VehGas   <- factor(freq$VehGas, levels = c("Regular", "Diesel"))
freq$VehPower <- factor(freq$VehPower, ordered = TRUE)  # 语义上是有序分类(马力档)
freq$Area     <- factor(freq$Area)
freq$Region   <- factor(freq$Region)
freq$VehBrand <- factor(freq$VehBrand)
cat("VehPower 档位:", paste(levels(freq$VehPower), collapse = ","), "\n")
cat("VehBrand 品牌数:", nlevels(freq$VehBrand), "\n")
cat("Region 地区数:", nlevels(freq$Region), "\n\n")

# ---------- 3. 数据质量过滤 ----------
cat("== Step 3 数据质量过滤 ==\n")
n_exp_hi <- sum(freq$Exposure > 1)
cat("Exposure > 1 的行数:", n_exp_hi, "-> 剔除(暴露期物理上不应超过 1 年)\n")
freq <- freq[freq$Exposure <= 1, ]

# 赔付次数长尾：ClaimNb > 4 共
n_tail <- sum(freq$ClaimNb > 4)
cat("ClaimNb > 4 的行数:", n_tail, "-> 缩尾到 4(极端大额多赔对 Poisson 拟合有强杠杆效应)\n")
freq$ClaimNb <- pmin(freq$ClaimNb, 4)

cat("过滤后 freq 维度:", nrow(freq), "x", ncol(freq), "\n\n")

# ---------- 4. 特征工程 ----------
cat("== Step 4 特征工程 ==\n")
# 出险二分类标签
freq$claim_occurred <- freq$ClaimNb > 0
# 对数密度(密度右偏严重)
freq$log_density <- log(freq$Density)
# 奖惩系数分组(100 为中性)
freq$malus <- freq$BonusMalus > 100
# 车龄/驾龄分组(用于应用层解读)
freq$driv_age_group <- cut(freq$DrivAge,
                           breaks = c(0, 25, 35, 45, 55, 65, Inf),
                           right = FALSE,
                           labels = c("<25", "25-35", "35-45", "45-55", "55-65", "65+"))
cat("出险率(全量):", round(mean(freq$claim_occurred) * 100, 2), "%\n")
cat("log_density 范围:", round(range(freq$log_density), 3), "\n")
cat("driv_age_group 分布:\n"); print(table(freq$driv_age_group, useNA = "ifany"))
cat("\n")

# ---------- 5. 分层抽样(控制在 10MB 以内) ----------
cat("== Step 5 分层抽样 ==\n")
n_target <- 100000
f_samp   <- n_target / nrow(freq)
cat("目标样本量:", n_target, ", 抽样比例:", round(f_samp, 4), "\n")
freq_s <- freq %>%
  group_by(Region, claim_occurred) %>%
  slice_sample(prop = f_samp) %>%
  ungroup()
cat("抽样后 freq 维度:", nrow(freq_s), "x", ncol(freq_s), "\n")
cat("抽样后出险率:", round(mean(freq_s$claim_occurred) * 100, 2), "%\n")
cat("抽样后 Region 数:", nlevels(droplevels(freq_s$Region)), "\n")
# 抽样是否丢失任何 Region × 出险组合
comb_full <- freq %>% group_by(Region, claim_occurred) %>% summarise(.groups = "drop")
comb_samp <- freq_s %>% group_by(Region, claim_occurred) %>% summarise(.groups = "drop")
cat("抽样丢失的 Region×出险组合数:", nrow(anti_join(comb_full, comb_samp)), "\n\n")

# ---------- 6. 关联赔付数据 ----------
cat("== Step 6 关联赔付数据 ==\n")
# 6.1 保单级总赔付金额(纯保费拆解用) + 已决赔案数(定价口径)
sev_agg <- sev %>%
  group_by(IDpol) %>%
  summarise(total_claim = sum(ClaimAmount),
            paid_claim_n = n(),
            .groups = "drop")
freq_s <- left_join(freq_s, sev_agg, by = "IDpol")
freq_s$total_claim[is.na(freq_s$total_claim)] <- 0
freq_s$paid_claim_n[is.na(freq_s$paid_claim_n)] <- 0
freq_s$paid_occurred <- as.integer(freq_s$paid_claim_n > 0)

# 6.2 赔付级样本: 仅保留抽样保单的赔付记录, 并关联保单特征
claims_s <- sev %>%
  inner_join(freq_s, by = "IDpol")
cat("抽样保单中发生赔付的保单数:", sum(freq_s$claim_occurred), "\n")
cat("赔付级样本行数:", nrow(claims_s), "\n")
cat("赔付金额(赔付级)中位数:", round(median(claims_s$ClaimAmount), 2), "\n")

# 6.3 报案-已决口径审计
n_sev_out <- sum(!sev$IDpol %in% freq$IDpol)
n_reported <- sum(freq_s$ClaimNb)
n_paid    <- sum(freq_s$paid_claim_n)
cat("全量 sev 中不在 freq 的 IDpol:", n_sev_out, "-> 无保单特征, 不参与关联\n")
cat("抽样保单报案次数:", n_reported, ", 已决赔案数:", n_paid,
    ", 赔付转化率:", round(n_paid / n_reported, 4), "\n")
cat("报案但无已决记录的保单:", sum(freq_s$claim_occurred & freq_s$paid_claim_n == 0),
    "(", round(mean(freq_s$claim_occurred & freq_s$paid_claim_n == 0) * 100, 2), "% of claiming policies )\n\n")

# 赔付金额缩尾: 99% 分位(重度右偏, 大额赔付对 Gamma 拟合强杠杆)
q99 <- quantile(claims_s$ClaimAmount, 0.99)
n_win <- sum(claims_s$ClaimAmount > q99)
claims_s$ClaimAmount_win <- pmin(claims_s$ClaimAmount, q99)
cat("赔付金额 99% 分位:", round(q99, 2), ", 缩尾行数:", n_win,
    "(", round(n_win / nrow(claims_s) * 100, 2), "% )\n\n")

# ---------- 7. 落盘(压缩写入格式, 控制在 10MB 以内) ----------
cat("== Step 7 落盘 ==\n")
freq_s$claim_occurred <- as.integer(freq_s$claim_occurred)
freq_s$paid_occurred  <- as.integer(freq_s$paid_occurred)
freq_s$malus          <- as.integer(freq_s$malus)
freq_s$log_density    <- round(freq_s$log_density, 4)
freq_s$total_claim    <- round(freq_s$total_claim, 2)
write.csv(freq_s, outf, fileEncoding = "UTF-8", row.names = FALSE)
write.csv(claims_s, outc, fileEncoding = "UTF-8", row.names = FALSE)
cat("已写出 freq_sample.csv   (", round(file.info(outf)$size / 1e6, 2), "MB )\n")
cat("已写出 claims_sample.csv (", round(file.info(outc)$size / 1e6, 2), "MB )\n")
cat("freq_sample 列:\n"); print(names(freq_s))
sink()
cat("PREPROCESS_DONE\n")
