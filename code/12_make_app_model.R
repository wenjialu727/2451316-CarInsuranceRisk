# 从 models_v2.rds 提取部署所需的轻量模型对象，供 Shiny 原型与提交包使用。
# 仅保留 predict() 需要的系数、项信息与分层规则，去掉训练数据、QR 与拟合残差。
set.seed(20261204)
root <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))), ".."))
src <- file.path(root, "results", "models_v2.rds")
dst <- file.path(root, "results", "models_app.rds")
obj <- readRDS(src)

strip_glm <- function(m) {
  for (nm in c("data", "model", "qr", "effects", "fitted.values", "residuals",
               "linear.predictors", "weights", "prior.weights", "y", "x", "offset")) {
    m[[nm]] <- NULL
  }
  m
}
for (nm in c("m_nb", "m_gamma", "m_logit")) obj[[nm]] <- strip_glm(obj[[nm]])
obj$m_tw <- NULL
saveRDS(obj, dst, compress = "xz")

predict_slim <- function(model, newdata, offset = NULL) {
  X <- model.matrix(delete.response(model$terms), newdata,
                    contrasts.arg = model$contrasts, xlev = model$xlevels)
  eta <- drop(X %*% model$coefficients)
  if (!is.null(offset)) eta <- eta + offset
  model$family$linkinv(eta)
}

# 冒烟：轻量对象必须给出与完整对象一致的预测
full <- readRDS(src)
freq <- read.csv(file.path(root, "data", "processed", "freq_sample.csv"), stringsAsFactors = FALSE)
freq$Area <- factor(freq$Area); freq$VehPower <- factor(freq$VehPower)
freq$VehBrand <- factor(freq$VehBrand)
freq$VehGas <- factor(freq$VehGas, levels = c("Regular", "Diesel"))
freq$Region <- factor(freq$Region)
freq$driv_age_group <- factor(freq$driv_age_group, levels = c("<25", "25-35", "35-45", "45-55", "55-65", "65+"))
freq$veh_age_group <- cut(freq$VehAge, breaks = c(0, 2, 5, 8, 12, 20, Inf), right = FALSE,
                          labels = c("0-2", "2-5", "5-8", "8-12", "12-20", "20+"))
freq$bm_group <- cut(freq$BonusMalus, breaks = c(0, 50, 60, 70, 80, 90, 100, 120, 150, Inf),
                     right = TRUE, labels = c("<=50", "50-60", "60-70", "70-80", "80-90",
                                              "90-100", "100-120", "120-150", "150+"))
sub <- freq[1:200, ]
p1 <- predict(full$m_nb, newdata = sub, type = "response")
p2 <- predict_slim(obj$m_nb, sub, offset = log(sub$Exposure))
stopifnot(isTRUE(all.equal(p1, p2, tolerance = 1e-8)))
g1 <- predict(full$m_gamma, newdata = sub, type = "response")
g2 <- predict_slim(obj$m_gamma, sub)
stopifnot(isTRUE(all.equal(g1, g2, tolerance = 1e-8)))
l1 <- predict(full$m_logit, newdata = sub, type = "response")
l2 <- predict_slim(obj$m_logit, sub, offset = log(sub$Exposure))
stopifnot(isTRUE(all.equal(l1, l2, tolerance = 1e-8)))
cat("APP_MODEL_OK", file.info(dst)$size, "\n")
