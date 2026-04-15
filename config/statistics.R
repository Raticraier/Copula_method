# продолжение файла R/10_export_interpret_viz.R (можно вставить ниже)

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

assets <- setdiff(names(ret_wide), "date")

# Функции моментов
skewness <- function(x) {
  x <- x[is.finite(x)]
  m <- mean(x); s <- sd(x)
  mean(((x - m) / s)^3)
}
excess_kurtosis <- function(x) {
  x <- x[is.finite(x)]
  m <- mean(x); s <- sd(x)
  mean(((x - m) / s)^4) - 3
}

stats <- rbindlist(lapply(assets, function(a) {
  x <- ret_wide[[a]]
  m <- mean(x)
  s <- sd(x)
  data.table(
    asset = a,
    n = length(x),
    mean_daily = m,
    sd_daily = s,
    mean_annual_approx = 252 * m,
    sd_annual_approx = sqrt(252) * s,
    skewness = skewness(x),
    excess_kurtosis = excess_kurtosis(x),
    min = min(x),
    q01 = quantile(x, 0.01),
    q05 = quantile(x, 0.05),
    median = median(x),
    q95 = quantile(x, 0.95),
    q99 = quantile(x, 0.99),
    max = max(x)
  )
}))

f_stats <- "outputs/tables/summary_stats.csv"
fwrite(stats, f_stats)
message("Сохранена таблица статистик: ", f_stats)

# Корреляции (важно для сравнения с копулами)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

X <- as.matrix(ret_wide[, ..assets])
cor_pearson  <- cor(X, use = "pairwise.complete.obs", method = "pearson")
cor_spearman <- cor(X, use = "pairwise.complete.obs", method = "spearman")
cor_kendall  <- cor(X, use = "pairwise.complete.obs", method = "kendall")

saveRDS(list(pearson=cor_pearson, spearman=cor_spearman, kendall=cor_kendall),
        "outputs/tables/cor_matrices.rds")
