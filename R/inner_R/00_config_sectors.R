# R/00_config_sectors.R

options(download.file.method = "libcurl")

start_date <- as.Date("2021-01-01")
end_date   <- as.Date("2025-12-31")

dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

# Кандидатные тикеры (можешь расширять/менять).
# Дальше мы автоматически отфильтруем те, по которым MOEX ISS реально отдаёт свечи 2021-2025.
sectors <- list(
  raw_materials = c("GAZP","LKOH","ROSN","NVTK","SNGS","TATN","SIBN","GMKN","ALRS","PLZL","POLY","CHMF","RASP","MTLR","BANE"),
  industry      = c("NLMK","MAGN","CHMF","RUAL","TRMK","PHOR","AKRN","KMAZ","SVAV","KZOS","KAZT","IRKT","UNAC","RNFT","TGKA"),
  it_tech       = c("YNDX","VKCO","POSI","ASTR","SOFL","HHRU","CIAN","DIAS","IVAT","DATA"),
  construction  = c("PIKK","SMLT","LSRG","ETLN","HALS"),
  trade         = c("MGNT","FIVE","LENT","FIXP","OZON","MVID","APTK"),
  services      = c("SBER","VTBR","MOEX","AFLT","FLOT","GLTR","MDMG","RENI","QIWI","TCSG","DELI"),
  agriculture   = c("AGRO","CHER","ABRD","AQUA")
)
