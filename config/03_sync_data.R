# 03_sync_data.R — синхронизация данных
# R/03_align_save.R


source("~/Copula_method_code/config/00_config.R")
library(data.table)

ret_long <- readRDS("data/processed/moex_returns_long.rds")
ret_long <- as.data.table(ret_long)

# Широкий формат: строка = дата, столбец = бумага
ret_wide <- dcast(ret_long, date ~ secid, value.var = "ret")

# Для копул обычно удобно взять пересечение дат: убираем строки, где есть NA
ret_wide_complete <- na.omit(ret_wide)

saveRDS(ret_wide_complete, "data/processed/moex_returns_wide_complete.rds")

message("Итоговая матрица: ", nrow(ret_wide_complete), " дат × ", (ncol(ret_wide_complete) - 1), " активов")
