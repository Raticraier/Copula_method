# R/00_config_article.R

options(download.file.method = "libcurl")

start_date <- as.Date("2021-01-01")
end_date   <- as.Date("2025-12-31")

# Стресс-фактор: индекс IMOEX (МосБиржи)
stress_index <- "IMOEX"

# Риск-меры
alpha_risk <- 0.025        # уровень для VaR/ES портфеля (например 2.5%)
alpha_I_vec <- c(0.05, 0.1, 0.25, 0.5)  # "квантильные" стресс-уровни (copula scale)

# Симуляции
S <- 20000  # начни с 20000; потом можно 100000 как в статье (тяжелее)

# Окна (как в статье: training Γ, usage γ, vine usage κ)
Gamma <- 750  # размер обучающего окна (пример)
gamma_use <- 50
kappa_vine <- 50

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
