# 02_process_data.R — обработка данных

# R/02_make_returns.R


source("~/Copula_method_code/config/00_config.R")
library(data.table)

make_log_returns <- function(dt) {
  dt <- as.data.table(dt)
  setorder(dt, date)
  
  # Формула лог-доходности:
  # r_t = ln( P_t / P_{t-1} )
  #
  # где:
  # r_t  - лог-доходность в день t
  # P_t  - цена закрытия (close) в день t
  # P_{t-1} - цена закрытия (close) в предыдущий торговый день t-1
  # ln(.) - натуральный логарифм
  
  dt[, close := as.numeric(close)]
  dt[, ret := log(close / shift(close, 1L))]
  
  dt <- dt[!is.na(ret), .(date, secid, ret)]
  return(dt)
}

all_ret <- rbindlist(lapply(tickers_moex, function(secid) {
  raw_file <- file.path("data/raw", paste0("candles_", secid, ".rds"))
  dt <- readRDS(raw_file)
  make_log_returns(dt)
}))

saveRDS(all_ret, "data/processed/moex_returns_long.rds")
