# ============================================================
# 02_eda.R
# 车险定价与风险分层 —— 探索性可视化
# 输入: data/processed/freq_sample.csv, claims_sample.csv
# 输出: figures/01-09
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})

.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
.code_dir <- if (length(.script)) dirname(.script) else "code"
source(file.path(.code_dir, "00_paths.R"))
root <- project_root()

freq <- read.csv(file.path(root, "data", "processed", "freq_sample.csv"),
                 stringsAsFactors = FALSE)
claims <- read.csv(file.path(root, "data", "processed", "claims_sample.csv"),
                   stringsAsFactors = FALSE)
figdir <- file.path(root, "figures")
dir.create(figdir, showWarnings = FALSE)

freq$Area      <- factor(freq$Area)
freq$VehPower  <- factor(freq$VehPower, ordered = TRUE)
freq$VehGas    <- factor(freq$VehGas)
freq$Region    <- factor(freq$Region)
freq$VehBrand  <- factor(freq$VehBrand)
freq$driv_age_group <- factor(freq$driv_age_group,
                              levels = c("<25","25-35","35-45","45-55","55-65","65+"))
freq$claim_occurred <- as.logical(freq$claim_occurred)

pal <- c("#2C7FB8", "#D73027")

save_fig <- function(p, fname, w = 7, h = 4.5) {
  ggsave(file.path(figdir, fname), p, width = w, height = h, dpi = 150)
  cat("已生成:", fname, "\n")
}

cat("== 01 ClaimNb 分布(过离散证据) ==\n")
d1 <- freq %>% count(ClaimNb)
p1 <- ggplot(d1, aes(x = factor(ClaimNb), y = n)) +
  geom_col(fill = "#2C7FB8") +
  geom_text(aes(label = n), vjust = -0.4, size = 3) +
  labs(x = "赔付次数 ClaimNb", y = "保单数",
       title = "赔付次数分布：绝大部分保单 0 次赔付",
       subtitle = "方差远大于均值，是 Poisson 过离散的直接信号") +
  theme_minimal()
save_fig(p1, "01_claim_count_dist.png")

cat("== 02 Exposure 分布 ==\n")
p2 <- ggplot(freq, aes(x = Exposure)) +
  geom_histogram(bins = 50, fill = "#2C7FB8", alpha = 0.85) +
  labs(x = "暴露期 Exposure（年）", y = "保单数",
       title = "暴露期分布：多数保单接近满年承保") +
  theme_minimal()
save_fig(p2, "02_exposure_hist.png")

cat("== 03 各 Area 出险率 ==\n")
d3 <- freq %>%
  group_by(Area) %>%
  summarise(rate = mean(claim_occurred) * 100, n = n(), .groups = "drop")
p3 <- ggplot(d3, aes(x = reorder(Area, rate), y = rate)) +
  geom_col(fill = "#2C7FB8") +
  geom_text(aes(label = sprintf("%.2f%%", rate)), hjust = -0.1, size = 3) +
  coord_flip() +
  labs(x = "地区 Area", y = "出险率（%）",
       title = "各 Area 出险率：城乡梯度明显",
       subtitle = "A(农村) → F(城市中心)") +
  theme_minimal()
save_fig(p3, "03_freq_by_area.png")

cat("== 04 驾龄分组出险率 ==\n")
d4 <- freq %>%
  group_by(driv_age_group) %>%
  summarise(rate = mean(claim_occurred) * 100, .groups = "drop")
p4 <- ggplot(d4, aes(x = driv_age_group, y = rate, group = 1)) +
  geom_line(color = "#2C7FB8", size = 1.1) +
  geom_point(color = "#2C7FB8", size = 2.5) +
  labs(x = "驾龄分组 DrivAge", y = "出险率（%）",
       title = "出险率随驾龄呈 U 型：年轻与高龄司机风险更高") +
  theme_minimal()
save_fig(p4, "04_freq_by_drivage.png")

cat("== 05 车龄分组出险率 ==\n")
freq$veh_age_group <- cut(freq$VehAge, breaks = c(0, 2, 5, 8, 12, 20, Inf),
                          right = FALSE,
                          labels = c("0-2","2-5","5-8","8-12","12-20","20+"))
d5 <- freq %>%
  group_by(veh_age_group) %>%
  summarise(rate = mean(claim_occurred) * 100, .groups = "drop")
p5 <- ggplot(d5, aes(x = veh_age_group, y = rate, group = 1)) +
  geom_line(color = "#D73027", size = 1.1) +
  geom_point(color = "#D73027", size = 2.5) +
  labs(x = "车龄分组 VehAge", y = "出险率（%）",
       title = "出险率随车龄上升：老旧车辆风险更高") +
  theme_minimal()
save_fig(p5, "05_freq_by_vehage.png")

cat("== 06 BonusMalus 分组出险率 ==\n")
freq$bm_group <- cut(freq$BonusMalus, breaks = c(0, 50, 60, 70, 80, 90, 100, 120, 150, 250),
                     right = TRUE)
d6 <- freq %>%
  group_by(bm_group) %>%
  summarise(rate = mean(claim_occurred) * 100, .groups = "drop")
p6 <- ggplot(d6, aes(x = bm_group, y = rate, group = 1)) +
  geom_line(color = "#2C7FB8", size = 1.1) +
  geom_point(color = "#2C7FB8", size = 2.5) +
  labs(x = "奖惩系数 BonusMalus 分组", y = "出险率（%）",
       title = "出险率随奖惩系数单调上升：BonusMalus 是最强风险因子") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
save_fig(p6, "06_freq_by_bonusmalus.png")

cat("== 07 燃油类型 × 马力档 出险率 ==\n")
d7 <- freq %>%
  group_by(VehGas, VehPower) %>%
  summarise(rate = mean(claim_occurred) * 100, .groups = "drop")
p7 <- ggplot(d7, aes(x = VehPower, y = rate, color = VehGas, group = VehGas)) +
  geom_line(size = 1) + geom_point(size = 2) +
  scale_color_manual(values = pal) +
  labs(x = "车辆马力档 VehPower", y = "出险率（%）", color = "燃油",
       title = "马力与燃油对出险率的影响") +
  theme_minimal()
save_fig(p7, "07_freq_by_gas_power.png")

cat("== 08 赔付金额分布 ==\n")
p8 <- ggplot(claims, aes(x = ClaimAmount)) +
  geom_histogram(bins = 60, fill = "#D73027", alpha = 0.8) +
  scale_x_log10() +
  labs(x = "赔付金额 ClaimAmount（对数刻度）", y = "赔付次数",
       title = "赔付金额呈重度右偏分布（对数刻度下近似对数正态）") +
  theme_minimal()
save_fig(p8, "08_severity_hist.png")

cat("== 09 各 Area 赔付强度 ==\n")
claims$Area <- factor(claims$Area)
p9 <- ggplot(claims, aes(x = reorder(Area, ClaimAmount, median), y = ClaimAmount)) +
  geom_boxplot(fill = "#FDCC8A", outlier.size = 0.6) +
  scale_y_log10() +
  coord_flip() +
  labs(x = "地区 Area", y = "赔付金额（对数刻度）",
       title = "各 Area 赔付强度：城市地区单次赔付金额更高") +
  theme_minimal()
save_fig(p9, "09_severity_by_area.png")

cat("EDA_DONE\n")
