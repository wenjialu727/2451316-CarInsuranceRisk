# ============================================================
# code/07_ranking_comparison.R
# 目的：把“谁排序更好”拆成频率、组合纯保费、Tweedie、仅出险概率四个口径，
#       同时报告 Gini 与 Top10% 捕获，避免只用单一指标下结论。
# 输出：results/ranking_comparison.csv
# ============================================================

freq <- read.csv("data/processed/freq_sample.csv", stringsAsFactors = FALSE)
cv   <- readRDS("results/cv_pred.rds")
test <- readRDS("results/test_predictions.rds")

gini <- function(score, loss) {
  ok <- is.finite(score) & is.finite(loss)
  s <- score[ok]; y <- loss[ok]
  r <- rank(s, ties.method = "average")
  n <- length(y)
  sum((2 * r - n - 1) * y) / (n * sum(y))
}

top10 <- function(score, loss) {
  ok <- is.finite(score) & is.finite(loss)
  s <- score[ok]; y <- loss[ok]
  k <- round(0.1 * length(y))
  idx <- order(s, decreasing = TRUE)[1:k]
  sum(y[idx]) / sum(y)
}

rows <- list(
  data.frame(set = "OOF", basis = "频率（NB）",
             gini = gini(cv$pred_rate_nb, freq$total_claim),
             top10 = top10(cv$pred_rate_nb, freq$total_claim)),
  data.frame(set = "OOF", basis = "频率 × 强度",
             gini = gini(cv$pred_pp_nb, freq$total_claim),
             top10 = top10(cv$pred_pp_nb, freq$total_claim)),
  data.frame(set = "OOF", basis = "Tweedie 纯保费",
             gini = gini(cv$pred_pp_tw, freq$total_claim),
             top10 = top10(cv$pred_pp_tw, freq$total_claim)),
  data.frame(set = "OOF", basis = "仅出险概率",
             gini = gini(cv$pred_p_claim, freq$total_claim),
             top10 = top10(cv$pred_p_claim, freq$total_claim)),
  data.frame(set = "测试", basis = "频率（NB）",
             gini = gini(test$pred_rate_nb, test$total_claim),
             top10 = top10(test$pred_rate_nb, test$total_claim)),
  data.frame(set = "测试", basis = "频率 × 强度",
             gini = gini(test$pred_pp_nb, test$total_claim),
             top10 = top10(test$pred_pp_nb, test$total_claim)),
  data.frame(set = "测试", basis = "Tweedie 纯保费",
             gini = gini(test$pred_pp_tw, test$total_claim),
             top10 = top10(test$pred_pp_tw, test$total_claim)),
  data.frame(set = "测试", basis = "仅出险概率",
             gini = gini(test$pred_p_claim, test$total_claim),
             top10 = top10(test$pred_p_claim, test$total_claim))
)

out <- do.call(rbind, rows)
out$gini <- round(out$gini, 4)
out$top10 <- round(out$top10 * 100, 2)
write.csv(out, "results/ranking_comparison.csv", row.names = FALSE, fileEncoding = "UTF-8")
print(out)
cat("RANKING_COMPARISON_DONE\n")
