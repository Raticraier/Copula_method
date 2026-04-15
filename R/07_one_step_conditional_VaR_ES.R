# R/07_one_step_conditional_VaR_ES.R
# (Вариант A) — единый one_step_forecast() с использованием:
# 03: маргинали, 04: порядок, 05: fit_dvine, 06: cond_sim_dvine

source("~/Copula_method_code/R/00_config_article.R")

library(data.table)
library(rugarch)
library(VineCopula)

# --- Маргинали (03) ---
mhlp <- readRDS("~/Copula_method_code/data/processed/_marginal_helpers.rds")
fit_one_marginal    <- mhlp$fit_one_marginal
get_std_resid       <- mhlp$get_std_resid
cdf_innov           <- mhlp$cdf_innov
q_innov             <- mhlp$q_innov
forecast_mu_sigma   <- mhlp$forecast_mu_sigma

# --- Порядок + фит (04/05) ---
dv_fit_hlp <- readRDS("~/Copula_method_code/data/processed/_dvine_fit_helpers.rds")
get_dvine_order <- dv_fit_hlp$get_dvine_order
fit_dvine       <- dv_fit_hlp$fit_dvine

# --- Условная симуляция (06) ---
cond_sim_dvine <- readRDS("~/Copula_method_code/data/processed/_cond_sim_dvine.rds")

clip_u01 <- function(u, eps = 1e-6) pmin(pmax(u, eps), 1 - eps)

# Эмпирические VaR и ES:
# VaR_alpha(x) = квантиль уровня alpha
# ES_alpha(x)  = среднее значений x, которые не больше VaR_alpha(x)
VaR_emp <- function(x, alpha) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  as.numeric(stats::quantile(x, probs = alpha, type = 1, names = FALSE))
}

ES_emp <- function(x, alpha) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  v <- VaR_emp(x, alpha)
  tail_part <- x[x <= v]
  if (length(tail_part) == 0) return(v)
  mean(tail_part)
}

# ------------------------------------------------------------
# one_step_forecast()
# window_dt: data.table/data.frame с колонками:
#   - date
#   - stress_index (например "IMOEX")
#   - доходности секторов (остальные колонки)
#
# alpha_I: значение U_{stress} (стресс-уровень на шкале копулы)
#
# Модель:
# 1) Для каждой колонки j:
#    - строим ARMA-GARCH и получаем стандартизированные инновации z_{t,j}
#    - U_{t,j} = F_j(z_{t,j})  (F_j — CDF инноваций)
# 2) Подбираем D-vine copula для U_{t,1..d}
# 3) Симулируем U_{t+1, sectors} | U_{t+1, stress} = alpha_I
# 4) Возвращаем доходности:
#    r_{t+1,j} = mu_{t+1,j} + sigma_{t+1,j} * F_j^{-1}(U_{t+1,j})
#    где:
#      r_{t+1,j} — доходность j на следующий шаг
#      mu_{t+1,j} — прогноз среднего из ARMA
#      sigma_{t+1,j} — прогноз волатильности из GARCH
#      F_j^{-1} — квантиль инноваций
# 5) Потери портфеля: L = - sum_j w_j * r_{t+1,j}
# 6) VaR/ES считаем на уровне alpha_risk (из конфига)
# ------------------------------------------------------------
one_step_forecast <- function(window_dt,
                              alpha_I,
                              weights   = NULL,
                              familyset = NA,
                              S         = 1000,
                              cdepth    = 2,
                              eps_u     = 1e-6) {
  stopifnot(is.data.frame(window_dt) || is.data.table(window_dt))
  stopifnot("date" %in% names(window_dt))
  stopifnot(stress_index %in% names(window_dt))
  
  cols_all <- setdiff(names(window_dt), "date")  # сектора + стресс-индекс
  sector_cols <- setdiff(cols_all, stress_index)
  
  d_all <- length(cols_all)
  d_sec <- length(sector_cols)
  stopifnot(d_all >= 2)
  stopifnot(d_sec >= 1)
  
  # веса портфеля
  if (is.null(weights)) weights <- rep(1 / d_sec, d_sec)
  weights <- as.numeric(weights)
  stopifnot(length(weights) == d_sec)
  if (!isTRUE(all.equal(sum(weights), 1, tolerance = 1e-6))) {
    # не обязаны суммироваться в 1, но лучше предупредить через нормировку
    weights <- weights / sum(weights)
  }
  
  # 1) Маргинали -> U и прогнозы mu/sigma
  U <- matrix(NA_real_, nrow = nrow(window_dt), ncol = d_all)
  colnames(U) <- cols_all
  
  fits <- vector("list", d_all)
  names(fits) <- cols_all
  
  fc_mu  <- setNames(rep(NA_real_, d_all), cols_all)
  fc_sig <- setNames(rep(NA_real_, d_all), cols_all)
  
  for (nm in cols_all) {
    x <- as.numeric(window_dt[[nm]])
    f <- fit_one_marginal(x)
    fits[[nm]] <- f
    
    z <- get_std_resid(f)
    U[, nm] <- clip_u01(cdf_innov(z, f), eps = eps_u)
    
    fc <- forecast_mu_sigma(f, 1L)
    fc_mu[nm]  <- as.numeric(fc$mu)
    fc_sig[nm] <- as.numeric(fc$sigma)
  }
  
  # 2) Порядок D-vine
  ord_names <- get_dvine_order(U, idx_col = stress_index, cdepth = cdepth)
  ord_idx <- match(ord_names, colnames(U))
  stopifnot(all(is.finite(ord_idx)))
  
  # 3) Фит D-vine (RVineMatrix), данные U остаются в исходном порядке cols_all
  dv_fit <- fit_dvine(
    U         = U,
    order_idx = ord_idx,
    familyset = familyset,
    selectioncrit = "AIC",
    indeptest = TRUE,
    level = 0.05
  )
  
  # 4) Условная симуляция U_{-I} | U_I = alpha_I
  cond_idx <- which(cols_all == stress_index)
  U_sim <- cond_sim_dvine(
    rvm      = dv_fit,
    cond_var = cond_idx,
    cond_val = alpha_I,
    S        = S,
    eps      = eps_u
  )
  colnames(U_sim) <- cols_all
  
  # 5) Обратно в доходности (только сектора; стресс-индекс в портфель не входит)
  ret_sim <- matrix(NA_real_, nrow = S, ncol = d_sec)
  colnames(ret_sim) <- sector_cols
  
  for (nm in sector_cols) {
    qv <- q_innov(U_sim[, nm], fits[[nm]])
    ret_sim[, nm] <- fc_mu[nm] + fc_sig[nm] * as.numeric(qv)
  }
  
  # 6) Потери портфеля
  portf_loss <- -as.numeric(ret_sim %*% weights)
  
  # 7) VaR/ES на уровне alpha_risk (НЕ alpha_I)
  VaR <- VaR_emp(portf_loss, alpha_risk)
  ES  <- ES_emp(portf_loss, alpha_risk)
  
  list(
    VaR = VaR,
    ES  = ES,
    dv_fit = dv_fit,
    order_names = ord_names
  )
}

# (опционально) сохранить функцию, если удобно дальше подгружать
saveRDS(one_step_forecast, "~/Copula_method_code/data/processed/_one_step_forecast.rds")