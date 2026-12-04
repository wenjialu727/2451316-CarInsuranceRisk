# ============================================================
# app/smoke_test.R
# 不启动界面，直接验证报价引擎：单保单报价与敏感性网格
# 运行：Rscript app/smoke_test.R
# ============================================================

args <- commandArgs(trailingOnly = FALSE)
this_file <- sub("--file=", "", grep("--file=", args, value = TRUE))
APP_DIR <- if (length(this_file)) normalizePath(dirname(this_file)) else normalizePath("app")
ROOT <- normalizePath(file.path(APP_DIR, ".."))
source(file.path(APP_DIR, "R", "pricing.R"))

model_file <- file.path(ROOT, "results", "models_app.rds")
if (!file.exists(model_file)) model_file <- file.path(ROOT, "results", "models_v2.rds")
if (!file.exists(model_file)) model_file <- file.path(ROOT, "results", "models.rds")
models <- readRDS(model_file)
freq <- read.csv(file.path(ROOT, "data", "processed", "freq_sample.csv"), stringsAsFactors = FALSE)
freq$Area <- factor(freq$Area); freq$VehPower <- factor(freq$VehPower)
freq$VehBrand <- factor(freq$VehBrand); freq$VehGas <- factor(freq$VehGas, levels = c("Regular", "Diesel"))
freq$Region <- factor(freq$Region)
freq$driv_age_group <- factor(freq$driv_age_group, levels = c("<25", "25-35", "35-45", "45-55", "55-65", "65+"))
freq$veh_age_group <- cut(freq$VehAge, breaks = c(0, 2, 5, 8, 12, 20, Inf), right = FALSE,
                          labels = c("0-2", "2-5", "5-8", "8-12", "12-20", "20+"))
freq$bm_group <- cut(freq$BonusMalus, breaks = c(0, 50, 60, 70, 80, 90, 100, 120, 150, Inf),
                     right = TRUE,
                     labels = c("<=50", "50-60", "60-70", "70-80", "80-90", "90-100", "100-120", "120-150", "150+"))

pred_rate <- as.numeric(predict_glm(models$m_nb, freq, log(freq$Exposure))) / freq$Exposure
TIER_BREAKS <- if (!is.null(models$tier_breaks_freq)) models$tier_breaks_freq else
  quantile(pred_rate, probs = seq(0, 1, 0.2), na.rm = TRUE)

levels_list <- list(
  Area = levels(freq$Area), VehPower = levels(freq$VehPower),
  veh_age_group = levels(freq$veh_age_group), driv_age_group = levels(freq$driv_age_group),
  bm_group = levels(freq$bm_group), VehBrand = levels(freq$VehBrand),
  VehGas = levels(freq$VehGas), Region = levels(freq$Region)
)

mk_input <- function(area = "C", region = "R24", power = "6", brand = "B12",
                     gas = "Regular", age = 6, driv = 40, bm = 50, density = 500) {
  list(area = area, region = region, veh_power = power, veh_brand = brand,
       veh_gas = gas, veh_age = age, driv_age = driv, bonus_malus = bm,
       density = density,
       veh_age_group = as.character(cut(age, c(0, 2, 5, 8, 12, 20, Inf), right = FALSE,
                                        labels = levels_list$veh_age_group)),
       driv_age_group = as.character(cut(driv, c(0, 25, 35, 45, 55, 65, Inf), right = FALSE,
                                         labels = levels_list$driv_age_group)),
       bm_group = as.character(cut(bm, c(0, 50, 60, 70, 80, 90, 100, 120, 150, Inf), right = TRUE,
                                   labels = levels_list$bm_group)))
}

make_profile <- function(x) {
  data.frame(
    Exposure = 1, Area = factor(x$area, levels_list$Area),
    VehPower = factor(x$veh_power, levels_list$VehPower),
    VehAge = x$veh_age, DrivAge = x$driv_age, BonusMalus = x$bonus_malus,
    veh_age_group = factor(x$veh_age_group, levels_list$veh_age_group),
    driv_age_group = factor(x$driv_age_group, levels_list$driv_age_group),
    bm_group = factor(x$bm_group, levels_list$bm_group),
    VehBrand = factor(x$veh_brand, levels_list$VehBrand),
    VehGas = factor(x$veh_gas, levels_list$VehGas),
    log_density = log(max(x$density, 1)), Region = factor(x$region, levels_list$Region)
  )
}

profiles <- list(
  baseline = mk_input(),
  young_high_power = mk_input(power = "14", age = 1, driv = 22, bm = 120, density = 3000),
  older_low_power = mk_input(power = "4", age = 18, driv = 70, bm = 40, density = 100)
)

for (nm in names(profiles)) {
  q <- quote_policy(models, make_profile(profiles[[nm]]), TIER_BREAKS, models$load_large)
  stopifnot(is.finite(q$rate), is.finite(q$severity), is.finite(q$pp),
            is.finite(q$suggested), q$tier %in% TIER_LABELS,
            abs(q$suggested - q$pp * PREMIUM_LOADING) < 1e-8)
  cat(sprintf("%-18s rate=%.4f severity=%7.0f pp=%6.0f premium=%6.0f tier=%s\n",
              nm, q$rate, q$severity, q$pp, q$suggested, q$tier))
}

for (v in c("BonusMalus", "VehAge", "DrivAge")) {
  g <- sensitivity_grid(models, make_profile(profiles$baseline), TIER_BREAKS,
                        models$load_large, var = v, delta = c(-20, 0, 20))
  stopifnot(nrow(g) == 3, all(is.finite(g$suggested)))
  cat(sprintf("sensitivity %-10s: %s\n", v, paste(round(g$suggested), collapse = " / ")))
}

cat("SMOKE_TEST_PASS\n")
