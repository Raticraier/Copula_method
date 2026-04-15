# R/04_fit_copula_by_sectors.R

source("~/Copula_method_code/R/Inner_R/00_config_sectors.R")

library(data.table)
library(copula)

sec_wide <- readRDS("data/processed/sector_returns_wide_complete.rds")
sec_wide <- as.data.table(sec_wide)

sector_names <- setdiff(names(sec_wide), "date")
X <- as.matrix(sec_wide[, ..sector_names])
n <- nrow(X)
d <- ncol(X)

# Псевдо-наблюдения U в (0,1): rank/(n+1)
U <- apply(X, 2, function(x) rank(x, ties.method = "average") / (length(x) + 1))

# 1) Gaussian copula
gauss_cop <- normalCopula(dim = d, dispstr = "un")
fit_gauss <- fitCopula(gauss_cop, data = U, method = "ml")

# 2) t-copula
t_cop <- tCopula(dim = d, dispstr = "un", df = 4, df.fixed = FALSE)
fit_t <- fitCopula(t_cop, data = U, method = "ml")

saveRDS(list(
  sector_names = sector_names,
  fit_gauss = fit_gauss,
  fit_t = fit_t
), "data/processed/copula_fit_sectors.rds")

message("Копулы оценены и сохранены: data/processed/copula_fit_sectors.rds")

# Короткий вывод
print(fit_gauss@estimate)
print(fit_t@estimate)
