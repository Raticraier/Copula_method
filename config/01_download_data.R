# 01_download_data.R — скачивание данных
# R/01_download_moex.R

source("~/Copula_method_code/config/00_config.R")

library(data.table)
library(readr)

moex_candles_year <- function(secid, year) {
  # interval=24 -> 1 day candles (дневные свечи)
  url <- paste0(
    "https://iss.moex.com/iss/engines/stock/markets/shares/securities/",
    secid,
    "/candles.csv?interval=24&from=", year, "-01-01&till=", year, "-12-31"
  )
  
  # У MOEX candles.csv обычно ; и служебные строки в начале (поэтому skip = 2).
  # Если формат вдруг поменяется — это место, которое правится первым.
  dt <- tryCatch(
    {
      suppressMessages(
        read_delim(
          file = url,
          delim = ";",
          skip = 2,
          show_col_types = FALSE,
          progress = FALSE
        )
      )
    },
    error = function(e) {
      warning(sprintf("Не удалось скачать %s за %s: %s", secid, year, e$message))
      return(NULL)
    }
  )
  
  if (is.null(dt) || nrow(dt) == 0) return(NULL)
  
  dt <- as.data.table(dt)
  dt[, secid := secid]
  return(dt)
}

download_one_ticker <- function(secid) {
  out_file <- file.path("data/raw", paste0("candles_", secid, ".rds"))
  if (file.exists(out_file)) {
    message("RAW уже есть, пропускаю: ", secid)
    return(invisible(out_file))
  }
  
  parts <- list()
  for (y in years) {
    parts[[as.character(y)]] <- moex_candles_year(secid, y)
    Sys.sleep(0.2)  # вежливо к серверу
  }
  
  dt <- rbindlist(parts, use.names = TRUE, fill = TRUE)
  if (nrow(dt) == 0) stop("Пустые данные для ", secid)
  
  # Приводим ключевые поля
  # begin обычно содержит дату/время начала свечи
  if ("begin" %in% names(dt)) dt[, date := as.Date(begin)]
  dt <- unique(dt, by = c("secid", "date"))
  setorder(dt, date)
  
  saveRDS(dt, out_file)
  message("Скачано и сохранено: ", secid, " (строк: ", nrow(dt), ")")
  invisible(out_file)
}

lapply(tickers_moex, download_one_ticker)
