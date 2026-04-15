# R/01_get_imoex_returns.R

source("~/Copula_method_code/R/00_config_article.R")

library(data.table)
library(jsonlite)

moex_get_candles_index <- function(secid, from, till, interval = 24) {
  # индексы на MOEX обычно лежат в markets/index
  base <- paste0(
    "https://iss.moex.com/iss/engines/stock/markets/index/securities/",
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
    if (is.null(js$candles$data) || length(js$candles$data) == 0) break
    
    dt <- as.data.table(js$candles$data)
    setnames(dt, js$candles$columns)
    out[[length(out) + 1]] <- dt
    
    if (nrow(dt) < 500) break
    start <- start + nrow(dt)
  }
  
  if (length(out) == 0) return(NULL)
  
  dt <- rbindlist(out, use.names = TRUE, fill = TRUE)
  dt[, date := as.Date(begin)]
  dt[, close := as.numeric(close)]
  dt <- dt[order(date)]
  dt
}

calc_logret <- function(dt) {
  dt[, ret := log(close / shift(close, 1L))]
  dt <- dt[is.finite(ret), .(date, ret)]
  dt
}

imoex <- moex_get_candles_index(stress_index, as.character(start_date), as.character(end_date))
stopifnot(!is.null(imoex), nrow(imoex) > 50)

imoex_ret <- calc_logret(imoex)
saveRDS(imoex_ret, "data/processed/imoex_returns.rds")
