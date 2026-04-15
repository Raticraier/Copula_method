# 04_save_data.R — сохранение данных

# Подключаем настройки
source("~/Copula_method_code/config/00_config.R")

# Сохраняем обработанные данные в файлы
saveRDS(sync_data_alpha_vantage, file = "data/processed/alpha_vantage_returns.rds")
