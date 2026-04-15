# R/01_validate_universe.R

source("~/Copula_method_code/R/Inner_R/00_config_sectors.R")

library(data.table)
library(jsonlite)

moex_get_candles <- function(secid, from, till, interval = 24, limit = 5000) {
  # MOEX ISS candles: JSON, pagination with start=
  base <- paste0(
    "https://iss.moex.com/iss/engines/stock/markets/shares/securities/",
    secid, "/candles.json"
  )
  
  start <- 0
  out <- list()
  
  repeat {
    url <- paste0(
      base,
      "?from=", from,
      "&till=", till,
      "&interval=", interval,
      "&start=", start,
      "&iss.meta=off"
    )
    
    txt <- tryCatch(readLines(url, warn = FALSE), error = function(e) NULL)
    if (is.null(txt)) break
    
    js <- fromJSON(paste(txt, collapse = ""))
    if (is.null(js$candles) || is.null(js$candles$data) || length(js$candles$data) == 0) break
    
    dt <- as.data.table(js$candles$data)
    setnames(dt, js$candles$columns)
    out[[length(out) + 1]] <- dt
    
    if (nrow(dt) < 500) break
    start <- start + nrow(dt)
    
    if (start > limit) break
  }
  
  if (length(out) == 0) return(NULL)
  dt <- rbindlist(out, use.names = TRUE, fill = TRUE)
  dt[, secid := secid]
  dt[, date := as.Date(begin)]
  dt[]
}

has_data_in_period <- function(secid) {
  dt <- moex_get_candles(secid, as.character(start_date), as.character(end_date), interval = 24)
  if (is.null(dt)) return(FALSE)
  # Нам важно, чтобы было хотя бы N дней (скажем, >= 50), иначе совсем “пустышка”
  return(nrow(dt) >= 50)
}

validated <- rbindlist(lapply(names(sectors), function(sec) {
  ticks <- unique(sectors[[sec]])
  ok <- vapply(ticks, has_data_in_period, logical(1))
  data.table(sector = sec, ticker = ticks, ok = ok)
}))

fwrite(validated, "outputs/tables/sector_universe_validation.csv")

# Оставляем только ok тикеры
sector_tickers_ok <- split(validated[ok == TRUE, ticker], validated[ok == TRUE, sector])

saveRDS(sector_tickers_ok, "data/processed/sector_tickers_ok.rds")

message("Проверка завершена. Сохранено: outputs/tables/sector_universe_validation.csv")
print(lapply(sector_tickers_ok, length))
