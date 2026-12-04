# ============================================================
# 05_bayesian.R
# 车险定价与风险分层 —— Poisson–Gamma 贝叶斯可信度（s12 扩展）
# 输入: data/processed/freq_sample.csv
# 输出: results/bayes_*.csv, figures/21-23
#
# 思路：把每个 Region 的已决赔付率视为 Gamma 先验下的 Poisson 观测，
# 用经验贝叶斯（负二项边际似然）估先验参数，得到后验赔付率。
# 小样本地区被“收缩”到组合均值，避免极端报价；这是精算可信度理论
# 与课程贝叶斯方法的结合点。
# ============================================================

set.seed(20261203)
suppressPackageStartupMessages({
  library(dplyr); library(ggplot2); library(MASS); library(scales); library(tidyr)
})

.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
.code_dir <- if (length(.script)) dirname(.script) else "code"
source(file.path(.code_dir, "00_paths.R"))
root <- project_root()
resdir <- file.path(root, "results"); figdir <- file.path(root, "figures")

sink(file.path(resdir, "bayes_log.txt"), split = TRUE)
cat("================ 贝叶斯可信度日志 ================\n")
cat("时间:", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n\n")

freq <- read.csv(file.path(root, "data", "processed", "freq_sample.csv"), stringsAsFactors = FALSE)
freq$Area <- factor(freq$Area); freq$VehPower <- factor(freq$VehPower)
freq$VehBrand <- factor(freq$VehBrand)
freq$VehGas <- factor(freq$VehGas, levels = c("Regular", "Diesel"))
freq$Region <- factor(freq$Region)
freq$driv_age_group <- factor(freq$driv_age_group,
                              levels = c("<25", "25-35", "35-45", "45-55", "55-65", "65+"))
freq$veh_age_group <- cut(freq$VehAge, breaks = c(0, 2, 5, 8, 12, 20, Inf), right = FALSE,
                          labels = c("0-2", "2-5", "5-8", "8-12", "12-20", "20+"))
freq$bm_group <- cut(freq$BonusMalus, breaks = c(0, 50, 60, 70, 80, 90, 100, 120, 150, Inf),
                     right = TRUE,
                     labels = c("<=50", "50-60", "60-70", "70-80", "80-90",
                                "90-100", "100-120", "120-150", "150+"))

# ---------- 1. 地区级经验贝叶斯 ----------
reg <- freq %>%
  group_by(Region) %>%
  summarise(policies = n(), E = sum(Exposure), Y = sum(paid_claim_n), .groups = "drop")
mu0 <- sum(reg$Y) / sum(reg$E)
cat("组合已决赔付率 mu0 =", round(mu0, 4), " 次/保单年\n")

m_prior <- glm.nb(Y ~ 1 + offset(log(E)), data = reg)
alpha <- m_prior$theta
beta  <- alpha / mu0
cat("先验 Gamma(shape =", round(alpha, 2), ", rate =", round(beta, 4), ")",
    " 先验均值 =", round(alpha / beta, 4), "\n\n")

reg <- reg %>%
  mutate(raw = Y / E,
         Z = E / (E + beta),
         post = (alpha + Y) / (beta + E),
         ci_low = qgamma(0.025, shape = alpha + Y, rate = beta + E),
         ci_high = qgamma(0.975, shape = alpha + Y, rate = beta + E),
         shrink_pct = (post - raw) / raw * 100,
         premium_index = post / mu0)
print(reg %>% arrange(desc(post)) %>% dplyr::select(Region, policies, E, Y, raw, post, Z, shrink_pct))
write.csv(reg, file.path(resdir, "bayes_region.csv"), row.names = FALSE, fileEncoding = "UTF-8")

cat("\n收缩效应最大的地区（|变化| 排序）:\n")
print(reg %>% arrange(desc(abs(shrink_pct))) %>% head(5) %>%
        dplyr::select(Region, policies, E, raw, post, Z, shrink_pct))

# ---------- 2. 交叉单元（Area × VehBrand）的经验贝叶斯 ----------
cell <- freq %>%
  group_by(Area, VehBrand) %>%
  summarise(policies = n(), E = sum(Exposure), Y = sum(paid_claim_n), .groups = "drop") %>%
  filter(E > 0)
mu_c <- sum(cell$Y) / sum(cell$E)
m_cell <- tryCatch(glm.nb(Y ~ 1 + offset(log(E)), data = cell), error = function(e) NULL)
if (is.null(m_cell)) {
  alpha_c <- 1; beta_c <- 1 / mu_c
} else {
  alpha_c <- m_cell$theta; beta_c <- alpha_c / mu_c
}
cell <- cell %>%
  mutate(raw = Y / E, Z = E / (E + beta_c), post = (alpha_c + Y) / (beta_c + E),
         post_vs_raw = post / raw)
cat("\n交叉单元数:", nrow(cell), " 先验 shape =", round(alpha_c, 2),
    " 曝光最小/中位/最大:", round(min(cell$E), 2), round(median(cell$E), 2), round(max(cell$E), 2), "\n")
cat("单元内 Z 范围:", round(range(cell$Z), 3), "\n")
write.csv(cell, file.path(resdir, "bayes_cell.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 3. 与频率 GLM 的地区效应比较 ----------
models <- readRDS(file.path(resdir, "models_train.rds"))
newd <- data.frame(
  Area = factor(levels(freq$Area)[1], levels = levels(freq$Area)),
  VehPower = factor(levels(freq$VehPower)[1], levels = levels(freq$VehPower)),
  veh_age_group = factor(levels(freq$veh_age_group)[1], levels = levels(freq$veh_age_group)),
  driv_age_group = factor(levels(freq$driv_age_group)[1], levels = levels(freq$driv_age_group)),
  bm_group = factor(levels(freq$bm_group)[1], levels = levels(freq$bm_group)),
  VehBrand = factor(levels(freq$VehBrand)[1], levels = levels(freq$VehBrand)),
  VehGas = factor(levels(freq$VehGas)[1], levels = levels(freq$VehGas)),
  log_density = mean(freq$log_density), Exposure = 1,
  Region = factor(reg$Region, levels = levels(freq$Region))
)
glm_rate <- predict(models$m_nb, newdata = newd, type = "response")
cmp <- data.frame(Region = reg$Region, post = reg$post, glm_rate = as.numeric(glm_rate))
cat("\n后验赔付率与 NB 地区相对率 Spearman:",
    round(cor(cmp$post, cmp$glm_rate, method = "spearman"), 3), "\n")
write.csv(cmp, file.path(resdir, "bayes_vs_glm.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 4. 图 ----------
pal <- c("#2C7FB8", "#D73027")

p1 <- ggplot(reg, aes(x = raw, y = post)) +
  geom_abline(slope = 1, intercept = 0, linetype = 2, color = "grey40") +
  geom_point(aes(size = E, color = Z)) +
  scale_color_gradient(low = "#9ECAE1", high = "#08306B", name = "可信度 Z") +
  scale_size_continuous(range = c(2, 9), guide = "none") +
  labs(x = "原始赔付率（Y/E）", y = "后验赔付率",
       title = "经验贝叶斯收缩：小地区被拉向组合均值",
       subtitle = "点大小=曝光量；45°线表示不收缩") +
  theme_minimal(base_size = 11)
ggsave(file.path(figdir, "21_shrinkage_region.png"), p1, width = 7, height = 4.6, dpi = 150)

p2 <- ggplot(reg, aes(x = E, y = Z)) +
  geom_point(color = "#2C7FB8", size = 2.2) +
  geom_hline(yintercept = 0.5, linetype = 2, color = "grey50") +
  scale_x_log10(labels = comma) +
  labs(x = "地区总曝光（保单年，对数）", y = "可信度权重 Z = E/(E+β)",
       title = "可信度随样本量上升：数据越多越相信自身经验") +
  theme_minimal(base_size = 11)
ggsave(file.path(figdir, "22_credibility_weight.png"), p2, width = 7, height = 4.2, dpi = 150)

# 三个代表性地区的先验/后验密度
sel <- reg %>% arrange(E) %>% slice(c(1, 11, n())) %>% pull(Region)
dens <- do.call(rbind, lapply(sel, function(r) {
  row <- reg[reg$Region == r, ]
  x <- seq(0, max(0.35, row$ci_high * 1.2), length.out = 300)
  data.frame(Region = r, rate = x,
             prior = dgamma(x, shape = alpha, rate = beta),
             posterior = dgamma(x, shape = alpha + row$Y, rate = beta + row$E))
}))
dens_long <- tidyr::pivot_longer(dens, c("prior", "posterior"), names_to = "type", values_to = "density")
p3 <- ggplot(dens_long, aes(x = rate, y = density, color = type)) +
  geom_line(linewidth = 1) +
  facet_wrap(~Region, scales = "free_y") +
  scale_color_manual(values = c(prior = "grey45", posterior = "#D73027"),
                     labels = c("先验", "后验")) +
  labs(x = "赔付率（次/保单年）", y = "密度", color = "",
       title = "代表性地区的先验与后验：后验由先验与本地数据共同决定") +
  theme_minimal(base_size = 11)
ggsave(file.path(figdir, "23_prior_posterior.png"), p3, width = 9, height = 3.6, dpi = 150)

# ---------- 5. 决策解读 ----------
cat("\n== 决策解读 ==\n")
hi <- reg %>% arrange(desc(raw)) %>% slice(1)
lo <- reg %>% arrange(raw) %>% slice(1)
cat("原始赔付率最高地区:", as.character(hi$Region), round(hi$raw, 4), "-> 后验", round(hi$post, 4),
    "(变化", round(hi$shrink_pct, 1), "%)\n")
cat("原始赔付率最低地区:", as.character(lo$Region), round(lo$raw, 4), "-> 后验", round(lo$post, 4),
    "(变化", round(lo$shrink_pct, 1), "%)\n")
cat("若直接按原始率报价，最高/最低地区费率比为", round(hi$raw / lo$raw, 2),
    "；后验口径为", round(hi$post / lo$post, 2), "\n")

cat("\nBAYES_DONE\n")
sink()
cat("BAYES_DONE\n")
