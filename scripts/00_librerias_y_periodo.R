# Cargar librerias
library(tidyverse)
library(survey)
library(here)
library(openxlsx)

# Elegir período de trabajo: 2024 o 2025 (3.er trimestre EPH Total Urbano)
if (!exists("anio_eph")) {
  anio_eph <- 2024
}

# Tabla de parámetros por período (CBT Hogar Tipo 2 GBA - valores mensuales)
params_periodos <- list(
  "2024" = list(
    anio       = 2024L,
    anio_corto = "24",
    trimestre  = "3T",
    txt_eph    = here::here("datos", "EPH_Tot_Urbano_3T_2024", "personas_tot.urb_3T_2024.txt"),
    cbt_meses  = c(
      julio      = 900647.6457,
      agosto     = 939886.6596,
      septiembre = 964619.82
    )
  ),
  "2025" = list(
    anio       = 2025L,
    anio_corto = "25",
    trimestre  = "3T",
    txt_eph    = here::here("datos", "EPH_Tot_Urbano_3T_2025", "personas_tot.urb_3T_2025.txt"),
    cbt_meses  = c(
      julio      = 1149352.9083,
      agosto     = 1160780.0373,
      septiembre = 1176852.0543
    )
  )
)

cfg <- params_periodos[[as.character(anio_eph)]]

if (is.null(cfg)) {
  stop("Período no configurado en scripts/00_config.R: ", anio_eph)
}

# Parámetros de ingreso (1,5 * promedio trimestral de CBT)
cbt_promedio <- mean(cfg$cbt_meses)
umbral_cbt   <- 1.5 * cbt_promedio

rutas <- list(
  base_filtrada      = here::here("temp", paste0("base_er_", anio_eph, ".rds")),
  base_ep_sin_filtro = here::here("temp", paste0("base_er_", anio_eph, "_ep_sin_filtro.rds")),
  base_ep_final      = here::here("temp", paste0("base_er_", anio_eph, "_ep_final.rds")),
  base_final_ep_si   = here::here("temp", paste0("base_er_", anio_eph, "_final_ep_si.rds")),
  base_final_matrices = here("temp", paste0("base_final_matrices_", anio_eph, ".rds")),
  excel_ep_total     = here::here("output", paste0("resultados_ep_total_", anio_eph, ".xlsx")),
  excel_matrices     = here::here("output", paste0("resultados_matrices_", anio_eph, ".xlsx")),
  excel_resumen_si   = here::here("output", paste0("resumen_sector_informal_", anio_eph, ".xlsx"))
)
