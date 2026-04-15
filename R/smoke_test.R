# 10_smoke_test_grid_one_step_forecast.R
# Расширенный тест: несколько окон + несколько alpha_I.
# Цель: быстро поймать "фатальные" окна, NA, а также оценить устойчивость.

source("~/Copula_method_code/R/00_config_article.R")
library(data.table)

# --- проверки артефактов ---
need_files <- c(
  "~/Copula_method_code/data/processed/_marginal_helpers.rds",
  "~/Copula_method_code/data/processed/_dvine_order_greedy.rds",
  "~/Copula_method_code/data/processed/_dvine_fit_helpers.rds",
  "~/Copula_method_code/data/processed/_cond_sim_dvine.rds"
)
missing <- need_files[!file.exists(need_files)]
if (length(missing) > 0) {
  stop("Сначала запусти 03→04→05→06.\n", paste(missing, collapse = "\n"))
}

# --- загружаем one_step_forecast() ---
fp_fun <- "~/Copula_method_code/data/processed/_one_step_forecast.rds"
if (file.exists(fp_fun)) {
  one_step_forecast <- readRDS(fp_fun)
} else {
  source("~/Copula_method_code/R/07_one_step_conditional_VaR_ES.R")
}
stopifnot(exists("one_step_forecast"))

# --- данные ---
fp_joint <- "~/Copula_method_code/data/processed/joint_sector_plus_index.rds"
if (!file.exists(fp_joint)) stop("Не найден joint_sector_plus_index.rds")
joint <- as.data.table(readRDS(fp_joint))

stopifnot("date" %in% names(joint))
stopifnot(exists("stress_index") && stress_index %in% names(joint))
stopifnot(exists("Gamma") && nrow(joint) > Gamma)

# --- параметры теста ---
# alpha_I для теста (если в конфиге есть alpha_I_vec — используем его, иначе дефолт)
alpha_test <- if (exists("alpha_I_vec")) alpha_I_vec else c(0.05, 0.5, 0.95)
alpha_test <- unique(alpha_test)
alpha_test <- alpha_test[alpha_test > 0 & alpha_test < 1]

# берём 4 окна: начало, 1/3, 2/3, ближе к концу
Tn <- nrow(joint)
max_k <- Tn - Gamma
k_grid <- unique(pmax(1L, pmin(max_k, as.integer(c(1, round(max_k/3), round(2*max_k/3), max_k)))))
k_grid <- sort(k_grid)

# ускоряем тест
S_test <- if (exists("S")) min(500L, as.integer(S)) else 500L

# веса портфеля (сектора, кроме стресс-индекса)
sector_cols <- setdiff(names(joint), c("date", stress_index))
stopifnot(length(sector_cols) >= 1)
w <- rep(1/length(sector_cols), length(sector_cols))

cat("GRID SMOKE TEST\n")
cat("Windows k:", paste(k_grid, collapse = ", "), "\n")
cat("alpha_I:", paste(alpha_test, collapse = ", "), "\n")
cat("Gamma:", Gamma, "   S:", S_test, "\n")
cat("Stress index:", stress_index, "\n")
cat("Sectors:", paste(sector_cols, collapse = ", "), "\n\n")

# --- утилита: запуск с ловлей предупреждений/ошибок ---
run_one <- function(window_dt, aI) {
  warn <- character(0)
  
  val <- withCallingHandlers(
    tryCatch(
      one_step_forecast(
        window_dt = window_dt,
        alpha_I   = aI,
        weights   = w,
        familyset = NA,
        S         = S_test
      ),
      error = function(e) e
    ),
    warning = function(w) {
      warn <<- c(warn, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  
  if (inherits(val, "error")) {
    return(list(ok = FALSE, VaR = NA_real_, ES = NA_real_, warn = paste(unique(warn), collapse = " | "),
                err = conditionMessage(val)))
  }
  
  list(
    ok = TRUE,
    VaR = as.numeric(val$VaR),
    ES  = as.numeric(val$ES),
    warn = paste(unique(warn), collapse = " | "),
    err = ""
  )
}

# --- основной прогон ---
res <- data.table()

for (k in k_grid) {
  window_dt <- joint[k:(k + Gamma - 1L)]
  f_date <- joint$date[k + Gamma]  # дата "следующего шага"
  
  for (aI in alpha_test) {
    ans <- run_one(window_dt, aI)
    
    res <- rbind(
      res,
      data.table(
        k = k,
        date = f_date,
        alpha_I = aI,
        ok = ans$ok,
        VaR = ans$VaR,
        ES  = ans$ES,
        warning = ans$warn,
        error = ans$err
      )
    )
    cat(sprintf("k=%d  date=%s  alpha_I=%.3f  ok=%s  VaR=%.6f  ES=%.6f\n",
                k, as.character(f_date), aI, ans$ok, ans$VaR, ans$ES))
    if (!ans$ok) cat("  ERROR:", ans$err, "\n")
    if (nzchar(ans$warn)) cat("  WARN :", ans$warn, "\n")
  }
}

cat("\n--- SUMMARY ---\n")
cat("Total runs:", nrow(res), "\n")
cat("OK:", sum(res$ok), "  FAIL:", sum(!res$ok), "\n")

if (any(!res$ok)) {
  cat("\nFailures:\n")
  print(res[ok == FALSE, .(k, date, alpha_I, error)])
}

# (опционально) сохранить результаты теста
out_fp <- "outputs/tables/smoke_test_grid_results.csv"
fwrite(res, out_fp)
cat("\nSaved:", out_fp, "\n")