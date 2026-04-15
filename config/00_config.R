# 00_options.R — общие настройки

# R/00_config.R

options(download.file.method = "libcurl")  # чтобы сетевые загрузки были стабильнее

start_date <- as.Date("2021-01-01")
end_date   <- as.Date("2025-12-31")
years      <- 2021:2025

tickers_moex <- c("SBER", "GAZP", "LKOH", "GMKN", "ROSN", "NVTK", "TATN")

dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
