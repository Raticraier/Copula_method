# R/03_marginals_arma_garch.R

source("~/Copula_method_code/R/00_config_article.R")

library(data.table)
library(rugarch)

fit_one_marginal <- function(x) {
  spec <- ugarchspec(
    variance.model = list(model = "sGARCH", garchOrder = c(1,1)),
    mean.model     = list(armaOrder = c(1,1), include.mean = TRUE),
    distribution.model = "sstd"
  )
  fit <- ugarchfit(spec, data = x, solver = "hybrid", fit.control = list(scale = 1))
  fit
}

# из ugarchfit вытаскиваем standardized residuals z_t = (x_t - mu_t)/sigma_t
get_std_resid <- function(fit) {
  as.numeric(residuals(fit, standardize = TRUE))
}

# CDF и Quantile для sstd в rugarch:
# pdistribution/qdistribution работают с параметрами из fit (shape, skew)
cdf_innov <- function(z, fit) {
  # z должен быть числовым вектором
  z <- as.numeric(z)
  if (length(z) == 0) stop("z пустой")
  
  cf <- coef(fit)
  
  # Если shape/skew отсутствуют — ставим дефолты
  shape <- if ("shape" %in% names(cf)) as.numeric(cf["shape"]) else 6
  skew  <- if ("skew"  %in% names(cf)) as.numeric(cf["skew"])  else 1
  
  # Защита от NA/NULL
  if (!is.finite(shape)) shape <- 6
  if (!is.finite(skew))  skew  <- 1
  
  u <- rugarch::pdist("sstd", z, shape = shape, skew = skew)
  
  # Защита от 0/1 (для qnorm и инверсий копулы)
  u <- pmin(pmax(u, 1e-6), 1 - 1e-6)
  u
}

q_innov <- function(u, fit) {
  u <- as.numeric(u)
  if (length(u) == 0) stop("u пустой")
  
  cf <- coef(fit)
  shape <- if ("shape" %in% names(cf)) as.numeric(cf["shape"]) else 6
  skew  <- if ("skew"  %in% names(cf)) as.numeric(cf["skew"])  else 1
  if (!is.finite(shape)) shape <- 6
  if (!is.finite(skew))  skew  <- 1
  
  u <- pmin(pmax(u, 1e-6), 1 - 1e-6)
  rugarch::qdist("sstd", u, shape = shape, skew = skew)
}

# прогноз mu_{t+1} и sigma_{t+1}
forecast_mu_sigma <- function(fit, n.ahead = 1L) {
  fc <- ugarchforecast(fit, n.ahead = n.ahead)
  mu <- as.numeric(fitted(fc))
  sig <- as.numeric(sigma(fc))
  list(mu = mu[1], sigma = sig[1])
}

saveRDS(
  list(
    fit_one_marginal = fit_one_marginal,
    get_std_resid = get_std_resid,
    cdf_innov = cdf_innov,
    q_innov = q_innov,
    forecast_mu_sigma = forecast_mu_sigma
  ),
  "~/Copula_method_code/data/processed/_marginal_helpers.rds"
)
