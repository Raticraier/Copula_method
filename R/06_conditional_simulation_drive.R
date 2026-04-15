# R/06_conditional_simulation_drive.R
# (Вариант A, фикс) — условная симуляция без RVineCondSim:
# берём нужное условие через отбор из RVineSim.

source("~/Copula_method_code/R/00_config_article.R")

library(VineCopula)

clip_u01 <- function(u, eps = 1e-6) pmin(pmax(u, eps), 1 - eps)

# rvm: RVineMatrix
# cond_var: индекс условной переменной (1..d)
# cond_val: значение квантиля (0..1)
# S: нужное число условных симуляций
#
# mode = "auto_tail":
#   если cond_val <= 0.5 -> отбираем U_cond <= cond_val (левый хвост)
#   если cond_val >  0.5 -> отбираем U_cond >= cond_val (правый хвост)
#
# mode = "interval":
#   отбираем |U_cond - cond_val| <= tol  (медленнее)
cond_sim_dvine <- function(rvm,
                           cond_var,
                           cond_val,
                           S,
                           mode = c("auto_tail", "interval"),
                           tol = 0.005,
                           batch_size = 5000L,
                           max_batches = 200L,
                           eps = 1e-6) {
  stopifnot(inherits(rvm, "RVineMatrix"))
  mode <- match.arg(mode)
  
  d <- nrow(rvm$Matrix)
  cond_var <- as.integer(cond_var)
  stopifnot(is.finite(cond_var) && cond_var >= 1 && cond_var <= d)
  
  cond_val <- clip_u01(as.numeric(cond_val), eps = eps)
  stopifnot(is.finite(S) && S >= 1)
  S <- as.integer(S)
  
  batch_size <- as.integer(batch_size)
  max_batches <- as.integer(max_batches)
  
  keep <- NULL
  n_keep <- 0L
  
  for (b in 1:max_batches) {
    sim <- RVineSim(N = batch_size, RVM = rvm)
    sim <- as.matrix(sim)
    sim <- clip_u01(sim, eps = eps)
    
    u <- sim[, cond_var]
    
    ok <- switch(
      mode,
      auto_tail = {
        if (cond_val <= 0.5) u <= cond_val else u >= cond_val
      },
      interval = {
        abs(u - cond_val) <= tol
      }
    )
    
    if (any(ok)) {
      add <- sim[ok, , drop = FALSE]
      if (is.null(keep)) keep <- add else keep <- rbind(keep, add)
      n_keep <- nrow(keep)
      if (n_keep >= S) {
        keep <- keep[1:S, , drop = FALSE]
        return(keep)
      }
    }
  }
  
  stop(
    "cond_sim_dvine(): не удалось набрать S=", S,
    " условных симуляций за max_batches=", max_batches,
    ". Попробуй увеличить batch_size/max_batches или (если mode='interval') увеличить tol."
  )
}

saveRDS(cond_sim_dvine, "~/Copula_method_code/data/processed/_cond_sim_dvine.rds")