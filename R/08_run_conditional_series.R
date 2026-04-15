# R/08_run_conditional_series.R
# Финальный прогон: серия one-step условных VaR/ES по скользящему окну

source("~/Copula_method_code/R/00_config_article.R")
library(data.table)

# --- Проверим, что нужные артефакты уже созданы (03→04→05→06→07) ---
need_files <- c(
  "~/Copula_method_code/data/processed/_marginal_helpers.rds",
  "~/Copula_method_code/data/processed/_dvine_order_greedy.rds",
  "~/Copula_method_code/data/processed/_dvine_fit_helpers.rds",
  "~/Copula_method_code/data/processed/_cond_sim_dvine.rds"
)
missing <- need_files[!file.exists(need_files)]
if (length(missing) > 0) {
  stop("Не найдены нужные файлы. Сначала запусти 03→04→05→06.\n", paste(missing, collapse = "\n"))
}

# --- Загрузим one_step_forecast() ---
fp_fun <- "~/Copula_method_code/data/processed/_one_step_forecast.rds"
if (file.exists(fp_fun)) {
  one_step_forecast <- readRDS(fp_fun)
} else {
  source("~/Copula_method_code/R/07_one_step_conditional_VaR_ES.R")
}
stopifnot(exists("one_step_forecast"))

# --- Данные ---
fp_joint <- "~/Copula_method_code/data/processed/joint_sector_plus_index.rds"
if (!file.exists(fp_joint)) stop("Не найден joint_sector_plus_index.rds в data/processed.")
joint <- as.data.table(readRDS(fp_joint))

stopifnot("date" %in% names(joint))
stopifnot(exists("stress_index") && stress_index %in% names(joint))
stopifnot(exists("Gamma") && nrow(joint) > Gamma)

# --- Настройки прогона ---
results_dir <- "outputs/tables"
dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)

# Можно переопределить для быстрого теста:
S_run <- as.integer(S)           # например: S_run <- min(5000L, as.integer(S))
alpha_run <- alpha_I_vec         # например: alpha_run <- c(0.05, 0.10)

# Прогон по всем возможным шагам:
Tn <- nrow(joint)
n_steps <- Tn - Gamma
forecast_dates <- joint$date[(Gamma + 1):Tn]   # дата t+1 для каждого окна

# Веса портфеля (в портфель не включаем стресс-индекс)
sector_cols <- setdiff(names(joint), c("date", stress_index))
if (length(sector_cols) < 1) stop("Нет секторных колонок: кроме date и stress_index ничего не осталось.")
w <- rep(1 / length(sector_cols), length(sector_cols))

# Как часто сохранять промежуточно
save_every <- 10L
set.seed(123)

cat("RUN CONDITIONAL SERIES\n")
cat("T =", Tn, " Gamma =", Gamma, " n_steps =", n_steps, "\n")
cat("Stress index:", stress_index, "\n")
cat("alpha_risk:", alpha_risk, "\n")
cat("alpha_I:", paste(alpha_run, collapse = ", "), "\n")
cat("S_run:", S_run, "\n")
cat("Sectors:", paste(sector_cols, collapse = ", "), "\n\n")

# --- Таблица результатов (long format) ---
out <- CJ(step = 1:n_steps, alpha_I = alpha_run)
out[, `:=`(
  date = forecast_dates[step],
  ok = NA,
  VaR = NA_real_,
  ES  = NA_real_,
  warning = "",
  error = ""
)]

# --- запуск одной точки с ловлей warning/error ---
run_one <- function(window_dt, aI) {
  warn <- character(0)
  
  val <- withCallingHandlers(
    tryCatch(
      one_step_forecast(
        window_dt = window_dt,
        alpha_I   = aI,
        weights   = w,
        familyset = NA,
        S         = S_run
      ),
      error = function(e) e
    ),
    warning = function(w) {
      warn <<- c(warn, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  
  if (inherits(val, "error")) {
    return(list(ok = FALSE, VaR = NA_real_, ES = NA_real_,
                warn = paste(unique(warn), collapse = " | "),
                err  = conditionMessage(val)))
  }
  
  list(ok = TRUE,
       VaR = as.numeric(val$VaR),
       ES  = as.numeric(val$ES),
       warn = paste(unique(warn), collapse = " | "),
       err  = "")
}

# --- основной цикл ---
for (k in 1:n_steps) {
  window_dt <- joint[k:(k + Gamma - 1L)]
  
  for (aI in alpha_run) {
    ans <- run_one(window_dt, aI)
    
    out[step == k & alpha_I == aI, `:=`(
      ok = ans$ok,
      VaR = ans$VaR,
      ES  = ans$ES,
      warning = ans$warn,
      error = ans$err
    )]
  }
  
  if (k %% save_every == 0L || k == n_steps) {
    # long
    saveRDS(
      list(
        meta = list(
          stress_index = stress_index,
          alpha_risk   = alpha_risk,
          alpha_I      = alpha_run,
          Gamma        = Gamma,
          S_run        = S_run,
          sectors      = sector_cols
        ),
        series_long = out
      ),
      file = file.path(results_dir, "conditional_VaR_ES_series_long.rds")
    )
    
    # wide (удобно смотреть)
    wide <- dcast(out, date + step ~ alpha_I, value.var = c("VaR", "ES", "ok"))
    saveRDS(wide, file = file.path(results_dir, "conditional_VaR_ES_series_wide.rds"))
    
    # csv (на всякий)
    fwrite(out, file.path(results_dir, "conditional_VaR_ES_series_long.csv"))
    
    cat(sprintf("Saved checkpoint: step %d / %d\n", k, n_steps))
  }
  
  if (k %% 5L == 0L) {
    cat(sprintf("Progress: %d / %d\n", k, n_steps))
  }
}

cat("\nDONE.\n")
cat("Saved:\n")
cat(" -", file.path(results_dir, "conditional_VaR_ES_series_long.rds"), "\n")
cat(" -", file.path(results_dir, "conditional_VaR_ES_series_wide.rds"), "\n")
cat(" -", file.path(results_dir, "conditional_VaR_ES_series_long.csv"), "\n")
