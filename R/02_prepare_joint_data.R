# R/02_prepare_joint_data.R

source("~/Copula_method_code/R/00_config_article.R")

library(data.table)

sec <- readRDS("~/Copula_method_code/R/Inner_R/sector_returns_wide_complete.rds")
sec <- as.data.table(sec)

imoex_ret <- readRDS("~/Copula_method_code/R/Inner_R/imoex_returns.rds")
imoex_ret <- as.data.table(imoex_ret)
setnames(imoex_ret, "ret", stress_index)

# merge по датам, оставляем пересечение
joint <- merge(sec, imoex_ret, by = "date", all = FALSE)
joint <- na.omit(joint)

saveRDS(joint, "~/Copula_method_code/data/processed/joint_sector_plus_index.rds")
