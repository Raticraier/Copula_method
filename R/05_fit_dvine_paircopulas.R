# R/05_fit_dvine_paircopulas.R
# (Вариант A) — фит D-vine в виде RVineMatrix + функции для порядка

source("~/Copula_method_code/R/00_config_article.R")

library(data.table)
library(VineCopula)

# greedy-порядок (из 04-го файла)
dvine_order_greedy <- readRDS("~/Copula_method_code/data/processed/_dvine_order_greedy.rds")

# Защита для U(0,1): уводим от 0 и 1
clip_u01 <- function(u, eps = 1e-6) pmin(pmax(u, eps), 1 - eps)

# 1) Получить порядок D-vine "как в статье":
#    возвращает имена, где stress_index строго последний.
get_dvine_order <- function(U, idx_col = stress_index, cdepth = 2) {
  stopifnot(is.matrix(U) || is.data.frame(U))
  U <- as.matrix(U)
  stopifnot(idx_col %in% colnames(U))
  
  # N = Phi^{-1}(U): Phi — стандартная нормальная функция распределения
  # N_{t,j} = qnorm(U_{t,j})
  N <- qnorm(clip_u01(U))
  N <- as.data.frame(N)
  colnames(N) <- colnames(U)
  
  ord_names <- dvine_order_greedy(Nmat = N, idx_col = idx_col, cdepth = cdepth)
  stopifnot(length(ord_names) == ncol(U))
  stopifnot(tail(ord_names, 1) == idx_col)
  
  ord_names
}

# 2) Подогнать D-vine, возвращая RVineMatrix (VineCopula)
# order_idx — это порядок цепочки D-vine в терминах индексов столбцов U (1..d)
fit_dvine <- function(U, order_idx, familyset = NA,
                      selectioncrit = "AIC", indeptest = TRUE, level = 0.05) {
  stopifnot(is.matrix(U) || is.data.frame(U))
  U <- as.matrix(U)
  U <- clip_u01(U)
  
  d <- ncol(U)
  stopifnot(length(order_idx) == d)
  stopifnot(all(order_idx %in% 1:d))
  stopifnot(length(unique(order_idx)) == d)
  
  # Число парных копул: d*(d-1)/2
  dd <- d * (d - 1) / 2
  
  # Строим структуру D-vine заданного порядка
  base_rvm <- VineCopula::D2RVine(
    order  = order_idx,
    family = rep(0, dd),
    par    = rep(0, dd),
    par2   = rep(0, dd)
  )
  
  # Подбор парных копул и параметров при фиксированной структуре
  rvm <- VineCopula::RVineCopSelect(
    data          = U,
    Matrix        = base_rvm$Matrix,
    familyset     = familyset,
    selectioncrit = selectioncrit,
    indeptest     = indeptest,
    level         = level
  )
  
  if (is.null(rvm) || !inherits(rvm, "RVineMatrix")) {
    stop("fit_dvine(): не удалось получить объект класса RVineMatrix")
  }
  
  rvm
}

# Сохраняем обе функции для использования в 07
saveRDS(
  list(
    get_dvine_order = get_dvine_order,
    fit_dvine       = fit_dvine
  ),
  "~/Copula_method_code/data/processed/_dvine_fit_helpers.rds"
)