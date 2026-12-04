# ============================================================
# app/R/pricing.R
# 报价规则的唯一来源：费用附加、安全边际、档位切分与单保单报价。
# 这些常数是教学假设（见 ADR-0004），不在界面中散落。
# ============================================================

EXPENSE_LOADING <- 1.25   # 费用附加 25%
SAFETY_MARGIN   <- 1.08   # 安全边际 8%
PREMIUM_LOADING <- EXPENSE_LOADING * SAFETY_MARGIN  # 1.35

TIER_LABELS <- c("A 低风险", "B 中低", "C 中风险", "D 中高", "E 高风险")
TIER_ACTION <- c(
  "A 低风险" = "标准承保，可给续保折扣",
  "B 中低"   = "标准承保",
  "C 中风险" = "常规核保",
  "D 中高"   = "加强核保，考虑免赔额",
  "E 高风险" = "人工复核或高加载，不单靠加价"
)

#' 由界面输入构造一行符合模型因子水平的 newdata
build_profile <- function(input, levels_list, exposure = 1) {
  data.frame(
    Exposure      = exposure,
    Area          = factor(input$area, levels = levels_list$Area),
    VehPower      = factor(input$veh_power, levels = levels_list$VehPower),
    VehAge        = input$veh_age,
    DrivAge       = input$driv_age,
    BonusMalus    = input$bonus_malus,
    veh_age_group = factor(input$veh_age_group, levels = levels_list$veh_age_group),
    driv_age_group = factor(input$driv_age_group, levels = levels_list$driv_age_group),
    bm_group      = factor(input$bm_group, levels = levels_list$bm_group),
    VehBrand      = factor(input$veh_brand, levels = levels_list$VehBrand),
    VehGas        = factor(input$veh_gas, levels = levels_list$VehGas),
    log_density   = log(max(input$density, 1)),
    Region        = factor(input$region, levels = levels_list$Region),
    stringsAsFactors = FALSE
  )
}

#' 轻量模型预测：只依赖系数、terms、contrasts、xlevels 与 family，
#' 不依赖 glm 对象的 qr/model 字段，便于把模型随提交包分发。
predict_glm <- function(model, newdata, offset = NULL) {
  X <- model.matrix(delete.response(model$terms), newdata,
                    contrasts.arg = model$contrasts, xlev = model$xlevels)
  eta <- drop(X %*% model$coefficients)
  if (!is.null(offset)) eta <- eta + offset
  model$family$linkinv(eta)
}

#' 单保单报价：返回频率、主体强度、纯保费、建议保费与档位
#' tier_breaks 是频率分数的五等分切点，不是纯保费切点。
#' 档位用于核保动作与风险沟通，不直接乘到连续纯保费上。
quote_policy <- function(models, profile, tier_breaks, large_loss_load) {
  rate       <- as.numeric(predict_glm(models$m_nb, profile, log(profile$Exposure))) / profile$Exposure
  severity   <- as.numeric(predict_glm(models$m_gamma, profile))
  pp_body    <- rate * severity
  pp         <- pp_body * large_loss_load
  suggested  <- pp * PREMIUM_LOADING
  p_raw      <- as.numeric(predict_glm(models$m_logit, profile, log(profile$Exposure)))
  p_claim    <- if (!is.null(models$platt_coef)) {
    plogis(models$platt_coef[1] + models$platt_coef[2] * qlogis(pmin(pmax(p_raw, 1e-6), 1 - 1e-6)))
  } else p_raw
  brks       <- c(-Inf, tier_breaks[2:5], Inf)
  tier       <- cut(rate, breaks = brks, include.lowest = TRUE, labels = TIER_LABELS)
  list(rate = rate, severity = severity, pp_body = pp_body, pp = pp,
       suggested = suggested, p_claim = p_claim, p_claim_raw = p_raw,
       tier = as.character(tier), tier_action = unname(TIER_ACTION[as.character(tier)]))
}

#' 敏感性：保持其他条件不变，改变某一因子后的纯保费变化
sensitivity_grid <- function(models, profile, tier_breaks, large_loss_load,
                            var = "BonusMalus", delta = c(-40, -20, 0, 20, 40)) {
  base_num <- switch(var, BonusMalus = profile$BonusMalus, VehAge = profile$VehAge, DrivAge = profile$DrivAge)
  out <- lapply(delta, function(d) {
    p <- profile
    if (var == "BonusMalus") p$bm_group <- cut(base_num + d, breaks = c(0, 50, 60, 70, 80, 90, 100, 120, 150, Inf),
                                               right = TRUE, labels = levels(profile$bm_group))
    if (var == "VehAge") p$veh_age_group <- cut(max(0, base_num + d), breaks = c(0, 2, 5, 8, 12, 20, Inf),
                                                right = FALSE, labels = levels(profile$veh_age_group))
    if (var == "DrivAge") p$driv_age_group <- cut(base_num + d, breaks = c(0, 25, 35, 45, 55, 65, Inf),
                                                  right = FALSE, labels = levels(profile$driv_age_group))
    q <- quote_policy(models, p, tier_breaks, large_loss_load)
    data.frame(delta = d, pp = q$pp, suggested = q$suggested)
  })
  do.call(rbind, out)
}
