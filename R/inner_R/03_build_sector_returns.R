# R/03_build_sector_returns.R

source("~/Copula_method_code/R/Inner_R/00_config_sectors.R")
library(data.table)

sector_tickers_ok <- readRDS("data/processed/sector_tickers_ok.rds")
rets_long <- readRDS("data/processed/company_returns_long.rds")
rets_long <- as.data.table(rets_long)

# Маппинг ticker -> sector
map_dt <- rbindlist(lapply(names(sector_tickers_ok), function(sec) {
  data.table(sector = sec, secid = sector_tickers_ok[[sec]])
}))

rets_long <- merge(rets_long, map_dt, by = "secid", all.x = TRUE, allow.cartesian=TRUE)
rets_long <- rets_long[!is.na(sector)]

# Секторная доходность: среднее по компаниям сектора в каждый день
sector_ret_long <- rets_long[, .(
  ret_sector = mean(ret, na.rm = TRUE),
  k = .N
), by = .(date, sector)]

# В широкую матрицу: date × sector
sector_ret_wide <- dcast(sector_ret_long, date ~ sector, value.var = "ret_sector")

# Для копул удобнее оставить только даты без NA (пересечение всех секторов)
sector_ret_wide_complete <- na.omit(sector_ret_wide)

saveRDS(sector_ret_wide_complete, "data/processed/sector_returns_wide_complete.rds")
fwrite(sector_ret_wide_complete, "data/processed/sector_returns_wide_complete.csv")

message("Секторная матрица: ", nrow(sector_ret_wide_complete), " дат × ", (ncol(sector_ret_wide_complete) - 1), " секторов")
