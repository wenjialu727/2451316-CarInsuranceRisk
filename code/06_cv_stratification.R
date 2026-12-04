# ============================================================
# 06_cv_stratification.R
# 用 5 折交叉验证的 out-of-fold 预测重做风险分层，
# 避免单次 70/30 切分被测试集极端赔款放大。
# 输入: results/cv_pred.rds, data/processed/freq_sample.csv
# 输出: results/tier_table_cv.csv, decile_table_cv.csv, cv_strat_summary.csv,
#       figures/24_tier_cv.png, 25_lorenz_cv.png
# ============================================================

suppressPackageStartupMessages({
  library(dplyr); library(ggplot2); library(scales)
})

.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
.code_dir <- if (length(.script)) dirname(.script) else "code"
source(file.path(.code_dir, "00_paths.R"))
root <- project_root()
resdir <- file.path(root, "results"); figdir <- file.path(root, "figures")

freq <- read.csv(file.path(root, "data", "processed", "freq_sample.csv"), stringsAsFactors = FALSE)
claims <- read.csv(file.path(root, "data", "processed", "claims_sample.csv"), stringsAsFactors = FALSE)
body <- claims %>% group_by(IDpol) %>% summarise(body_loss = sum(ClaimAmount_win), .groups = "drop")
freq <- left_join(freq, body, by = "IDpol")
freq$body_loss[is.na(freq$body_loss)] <- 0
cv <- readRDS(file.path(resdir, "cv_pred.rds"))
stopifnot(nrow(freq) == nrow(cv))
freq$pred_pp_cv <- cv$pred_pp_nb
freq$pred_tw_cv <- cv$pred_pp_tw
freq$pred_rate_cv <- cv$pred_rate_nb

gini_loss <- function(pred, loss) {
  o <- order(pred, decreasing = TRUE)
  cl <- cumsum(loss[o]) / sum(loss); cn <- seq_along(loss) / length(loss)
  area <- sum(diff(c(0, cn)) * (head(c(0, cl), -1) + tail(c(0, cl), -1)) / 2)
  2 * area - 1
}

cat("OOF Gini:", round(gini_loss(freq$pred_pp_cv, freq$total_claim), 4), "\n")

tiers <- freq %>%
  mutate(tier = cut(pred_pp_cv, breaks = quantile(pred_pp_cv, seq(0, 1, 0.2)),
                    include.lowest = TRUE,
                    labels = c("A 低风险", "B 中低", "C 中风险", "D 中高", "E 高风险"))) %>%
  group_by(tier) %>%
  summarise(n = n(), exposure = sum(Exposure),
            pred_pp = weighted.mean(pred_pp_cv, Exposure),
            obs_cost = sum(total_claim) / sum(Exposure),
            obs_body_cost = sum(body_loss) / sum(Exposure),
            loss_share = sum(total_claim) / sum(freq$total_claim),
            avg_claim_rate = sum(paid_claim_n) / sum(Exposure), .groups = "drop") %>%
  mutate(lift = obs_cost / (sum(freq$total_claim) / sum(freq$Exposure)),
         premium_index = pred_pp / weighted.mean(pred_pp, exposure))
print(tiers)
write.csv(tiers, file.path(resdir, "tier_table_cv.csv"), row.names = FALSE, fileEncoding = "UTF-8")

dec <- freq %>%
  mutate(decile = ntile(pred_pp_cv, 10)) %>%
  group_by(decile) %>%
  summarise(n = n(), exposure = sum(Exposure),
            pred_pp = weighted.mean(pred_pp_cv, Exposure),
            pred_rate = weighted.mean(pred_rate_cv, Exposure),
            obs_cost = sum(total_claim) / sum(Exposure),
            obs_body_cost = sum(body_loss) / sum(Exposure),
            obs_rate = sum(paid_claim_n) / sum(Exposure),
            loss_share = sum(total_claim) / sum(freq$total_claim), .groups = "drop") %>%
  mutate(lift = obs_cost / (sum(freq$total_claim) / sum(freq$Exposure)))
print(dec)
write.csv(dec, file.path(resdir, "decile_table_cv.csv"), row.names = FALSE, fileEncoding = "UTF-8")

top_share <- dec$loss_share[dec$decile == 10]
summary_cv <- data.frame(
  item = c("Gini(OOF, pooled)", "Top10%赔付捕获", "E档/A档成本比", "E档赔付占比",
           "最高十分位提升", "OOF 平均纯保费"),
  value = c(round(gini_loss(freq$pred_pp_cv, freq$total_claim), 4),
            round(top_share * 100, 1),
            round(tiers$obs_cost[tiers$tier == "E 高风险"] / tiers$obs_cost[tiers$tier == "A 低风险"], 2),
            round(tiers$loss_share[tiers$tier == "E 高风险"] * 100, 1),
            round(dec$lift[dec$decile == 10], 2),
            round(weighted.mean(freq$pred_pp_cv, freq$Exposure), 1))
)
print(summary_cv)
write.csv(summary_cv, file.path(resdir, "cv_strat_summary.csv"), row.names = FALSE, fileEncoding = "UTF-8")

lorenz <- local({
  o <- order(freq$pred_pp_cv, decreasing = TRUE)
  data.frame(cum_policy = seq_along(o) / length(o),
             cum_loss = cumsum(freq$total_claim[o]) / sum(freq$total_claim))
})
p24 <- ggplot(tiers, aes(x = tier, y = obs_cost, fill = tier)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.0f 元\n提升 %.2fx", obs_cost, lift)), vjust = -0.25, size = 3) +
  scale_fill_brewer(palette = "Blues") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "风险档位（OOF 预测五分位）", y = "实测赔付成本（元/保单年）",
       title = "交叉验证下的五档成本",
       subtitle = "OOF 预测避免单次切分对极端赔款的依赖") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 15, hjust = 1))
ggsave(file.path(figdir, "24_tier_cv.png"), p24, width = 7.2, height = 4.8, dpi = 150)

p25 <- ggplot(lorenz, aes(x = cum_policy, y = cum_loss)) +
  geom_line(color = "#2C7FB8", linewidth = 1.1) +
  geom_abline(slope = 1, intercept = 0, linetype = 2, color = "grey50") +
  scale_x_continuous(labels = percent) + scale_y_continuous(labels = percent) +
  labs(x = "按 OOF 预测风险从高到低累计的保单占比", y = "累计赔付占比",
       title = "OOF Lorenz 曲线",
       subtitle = sprintf("Gini = %.3f；Top10%% 捕获 %.1f%% 赔付",
                          gini_loss(freq$pred_pp_cv, freq$total_claim), top_share * 100)) +
  theme_minimal(base_size = 11)
ggsave(file.path(figdir, "25_lorenz_cv.png"), p25, width = 6.8, height = 4.6, dpi = 150)

cat("CV_STRAT_DONE\n")
