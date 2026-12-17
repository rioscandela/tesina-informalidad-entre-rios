library(here)

periodos_a_correr <- c(2024, 2025)

scripts_pipeline <- c(
  "01_importar_y_filtrar.R",
  "02_subpoblaciones_ep.R",
  "03_analisis_ep.R",
  "04_sector_informal.R",
  "05_cruces_finales.R"
)

for (anio in periodos_a_correr) {
  message("Procesando ", anio)
  anio_eph <- anio
  for (sc in scripts_pipeline) {
    source(here::here("scripts", sc), encoding = "UTF-8")
  }
  message(anio, " terminado")
}

message("Proceso finalizado")
