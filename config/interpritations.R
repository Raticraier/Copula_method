# R/10_export_interpret_viz.R

source("~/Copula_method_code/config/00_config.R")

library(data.table)
library(jsonlite)

# 1) Загружаем итоговую матрицу
ret_wide <- readRDS("data/processed/moex_returns_wide_complete.rds")
ret_wide <- as.data.table(ret_wide)

# Проверки
stopifnot("date" %in% names(ret_wide))
stopifnot(all(complete.cases(ret_wide)))

# 2) Экспорт в CSV
f_csv <- "data/processed/moex_returns_wide_complete.csv"
fwrite(ret_wide, f_csv)

# 3) Экспорт в Parquet (опционально)
if (requireNamespace("arrow", quietly = TRUE)) {
  arrow::write_parquet(ret_wide, "data/processed/moex_returns_wide_complete.parquet")
}

# 4) Метаданные (очень полезно для отчётов и воспроизводимости)
meta <- list(
  dataset_name = "MOEX daily log-returns (intersection dates, complete cases)",
  start_date = as.character(min(ret_wide$date)),
  end_date   = as.character(max(ret_wide$date)),
  n_dates    = nrow(ret_wide),
  assets     = setdiff(names(ret_wide), "date"),
  price_field = "close",
  return_definition = "r_t = ln(P_t / P_{t-1}), where P_t is close price",
  notes = c(
    "Data source: MOEX ISS candles",
    "Prices are close, not adjusted for dividends/splits",
    "Rows are dates where all assets have returns (intersection of calendars)"
  )
)
writeLines(toJSON(meta, pretty = TRUE, auto_unbox = TRUE),
           "data/processed/moex_returns_metadata.json")

message("Сохранено: ", f_csv)
message("Сохранены метаданные: data/processed/moex_returns_metadata.json")
