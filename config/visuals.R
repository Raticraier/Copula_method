# В конце R/10_export_interpret_viz.R

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
library(ggplot2)

# Long-формат для ggplot
ret_long <- melt(ret_wide, id.vars = "date", variable.name = "asset", value.name = "ret")

# 1) Доходности во времени
p1 <- ggplot(ret_long, aes(x = date, y = ret)) +
  geom_line() +
  facet_wrap(~ asset, scales = "free_y", ncol = 1) +
  labs(title = "Дневные лог-доходности (MOEX)", x = "Дата", y = "log-return")

ggsave("outputs/figures/returns_timeseries.png", p1, width = 10, height = 12)

# 2) Накопленная лог-доходность: sum(r_t)
ret_long[, cumret := cumsum(ret), by = asset]
p2 <- ggplot(ret_long, aes(x = date, y = cumret)) +
  geom_line() +
  facet_wrap(~ asset, scales = "free_y", ncol = 1) +
  labs(title = "Накопленная лог-доходность (сумма)", x = "Дата", y = "cum log-return")

ggsave("outputs/figures/cum_returns.png", p2, width = 10, height = 12)

# 3) Корреляции (тепловая карта) — Kendall как более “копульно-родственная”
cor_k <- cor_kendall
cor_dt <- as.data.table(as.table(cor_k))
setnames(cor_dt, c("asset1","asset2","kendall"))

p3 <- ggplot(cor_dt, aes(x = asset1, y = asset2, fill = kendall)) +
  geom_tile() +
  coord_equal() +
  labs(title = "Kendall корреляции (тепловая карта)", x = "", y = "")

ggsave("outputs/figures/kendall_heatmap.png", p3, width = 7, height = 6)

# 4) Распределения
p4 <- ggplot(ret_long, aes(x = ret)) +
  geom_histogram(bins = 80) +
  facet_wrap(~ asset, scales = "free", ncol = 2) +
  labs(title = "Распределение дневных лог-доходностей", x = "log-return", y = "count")

ggsave("outputs/figures/returns_hist.png", p4, width = 10, height = 8)

message("Графики сохранены в outputs/figures/")
