# Cargar librerias y configuración de periodo

source(here::here("scripts", "00_librerias_y_periodo.R"))

# Importar datos y convertir todos a character

base_completa <- read.csv2(
  file = cfg$txt_eph,
  colClasses = "character")

# Filtrar solo Entre Ríos y convertir las variables numéricas

base_er <- base_completa |> 
  filter(PROVINCIA == "30") |> 
mutate(across(any_of(c(
  "PROVINCIA", "AGLOMERADO", "PONDERA", "ESTADO", "CAT_OCUP", "NIVEL_ED",
  "PP05I", "PP05J", "PP05K", "PP06E", "PP06E1", "PP07H",
  "PP07I2", "PP07I3", "PP07I4", "PP04A", "PP04B1", "PP05B3",
  "PP04C", "PP04C99", "PP07B1_01", "PP11N", "V5_01_M", "V5_02_M", "V5_03_M", "P21"
)), as.numeric))

# Guardar el archivo filtrado

saveRDS(base_er, rutas$base_filtrada)
