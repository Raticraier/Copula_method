# R/02_download_returns_company.R

source("~/Copula_method_code/R/Inner_R/00_config_sectors.R")
library(data.table)
library(jsonlite)

source("~/Copula_method_code/R/Inner_R/01_validate_universe.R") # чтобы были moex_get_candles() и sector_tickers_ok

calc_log_returns <- function(candles_dt) {
  dt <- copy(as.data.table(candles_dt))
  setorder(dt, date)
  dt[, close := as.numeric(close)]
  dt[, ret := log(close / shift(close, 1L))]
  dt <- dt[is.finite(ret), .(date, secid, ret)]
  dt
}

all_tickers <- sort(unique(unlist(sector_tickers_ok)))
message("Будем качать тикеров: ", length(all_tickers))

rets_list <- lapply(all_tickers, function(tk) {
  cd <- moex_get_candles(tk, as.character(start_date), as.character(end_date), interval = 24)
  if (is.null(cd)) return(NULL)
  calc_log_returns(cd)
})

rets_long <- rbindlist(rets_list, use.names = TRUE, fill = TRUE)
saveRDS(rets_long, "data/processed/company_returns_long.rds")
fwrite(rets_long, "data/processed/company_returns_long.csv")

message("Готово: data/processed/company_returns_long.(rds/csv)")
