# R/04_dvine_ordering_article.R

source("~/Copula_method_code/R/00_config_article.R")

library(data.table)

# Частичная корреляция через обратную ковариацию
partial_cor <- function(x, y, Z) {
  # x,y — векторы; Z — матрица (может быть 0 столбцов)
  if (is.null(Z) || ncol(Z) == 0) {
    return(cor(x, y, use = "pairwise.complete.obs"))
  }
  # регрессируем x~Z, y~Z и берём корреляцию остатков
  rx <- lm(x ~ Z)$residuals
  ry <- lm(y ~ Z)$residuals
  cor(rx, ry, use = "pairwise.complete.obs")
}

# Greedy ordering с cutoff depth
dvine_order_greedy <- function(Nmat, idx_col, cdepth = 2) {
  # Nmat: T x (d+1), includes sectors + index
  # idx_col: column name of index
  cols <- colnames(Nmat)
  sectors <- setdiff(cols, idx_col)
  
  # Step 1: choose j1 maximizing corr with index
  cor_to_I <- sapply(sectors, function(s) abs(cor(Nmat[, s], Nmat[, idx_col], use="pairwise")))
  j1 <- sectors[which.max(cor_to_I)]
  chosen <- c(j1)
  
  # Step k: choose next that maximizes sum of edge weights up to depth
  remaining <- setdiff(sectors, chosen)
  
  while (length(remaining) > 0) {
    best <- NULL
    best_score <- -Inf
    
    for (cand in remaining) {
      # строим score по аналогии: учитываем связи cand с последними выбранными и с индексом
      # упрощение: считаем веса для деревьев до глубины cdepth
      score <- 0
      
      # depth 1: corr(cand, last chosen)
      score <- score + abs(cor(Nmat[, cand], Nmat[, tail(chosen,1)], use="pairwise"))
      
      # depth 1: corr(cand, I | chosen[1]) ~ частичная
      if (cdepth >= 2 && length(chosen) >= 1) {
        Z <- as.matrix(Nmat[, chosen, drop=FALSE])
        score <- score + abs(partial_cor(Nmat[, cand], Nmat[, idx_col], Z))
      } else {
        score <- score + abs(cor(Nmat[, cand], Nmat[, idx_col], use="pairwise"))
      }
      
      if (score > best_score) {
        best_score <- score
        best <- cand
      }
    }
    
    chosen <- c(best, chosen) # добавляем слева, чтобы порядок был ... - j1 - I
    remaining <- setdiff(sectors, chosen)
  }
  
  # Возвращаем порядок: A1 - A2 - ... - Ad - I
  c(rev(chosen), idx_col)
}

saveRDS(dvine_order_greedy, "~/Copula_method_code/data/processed/_dvine_order_greedy.rds")
