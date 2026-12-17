# Cargar librerias y configuración de periodo
source(here::here("scripts", "00_librerias_y_periodo.R"))

# Abrir la base de Economia Popular
base_er <- readRDS(rutas$base_ep_final)

# Clasificación oficial usando EMPLEO y SECTOR
base_er <- base_er |> 
  mutate(
    # EMPLEO: Formalidad del puesto de trabajo
    empleo_formal    = ESTADO == 1 & EMPLEO == 1,
    empleo_informal  = ESTADO == 1 & EMPLEO == 2,
    empleo_ignorado  = ESTADO == 1 & EMPLEO == 9,
    
    # SECTOR: Sector institucional de la unidad económica
    sector_formal    = ESTADO == 1 & SECTOR == 1,
    sector_informal  = ESTADO == 1 & SECTOR == 2,
    sector_hogares   = ESTADO == 1 & SECTOR == 3,
    sector_ignorado  = ESTADO == 1 & SECTOR == 9
  )

# Tabla 1: Distribución de ocupados por EMPLEO
tabla_empleo_er <- base_er |> 
  filter(ESTADO == 1) |> 
  mutate(
    categoria_empleo = case_when(
      EMPLEO == 1 ~ "1. Empleo Formal",
      EMPLEO == 2 ~ "2. Empleo Informal",
      EMPLEO == 9 ~ "9. Empleo Ignorado",
      TRUE        ~ "Sin dato"
    )
  ) |> 
  group_by(categoria_empleo) |> 
  summarise(
    casos_muestra      = n(),
    ocupados_ponderado = sum(PONDERA, na.rm = TRUE),
    .groups = "drop"
  ) |> 
  mutate(
    pct_total_ocupados  = (ocupados_ponderado / sum(ocupados_ponderado)) * 100,
    pct_empleos_validos = if_else(
      categoria_empleo != "9. Empleo Ignorado",
      (ocupados_ponderado / sum(ocupados_ponderado[categoria_empleo != "9. Empleo Ignorado"])) * 100,
      NA_real_
    )
  )

# Tabla 2: Distribución de ocupados por SECTOR
tabla_sector_er <- base_er |> 
  filter(ESTADO == 1) |> 
  mutate(
    categoria_sector = case_when(
      SECTOR == 1 ~ "1. Sector Formal",
      SECTOR == 2 ~ "2. Sector Informal",
      SECTOR == 3 ~ "3. Sector Hogares",
      SECTOR == 9 ~ "9. Sector Ignorado",
      TRUE        ~ "Sin dato"
    )
  ) |> 
  group_by(categoria_sector) |> 
  summarise(
    casos_muestra      = n(),
    ocupados_ponderado = sum(PONDERA, na.rm = TRUE),
    .groups = "drop"
  ) |> 
  mutate(
    pct_total_ocupados   = (ocupados_ponderado / sum(ocupados_ponderado)) * 100,
    pct_sectores_validos = if_else(
      categoria_sector != "9. Sector Ignorado",
      (ocupados_ponderado / sum(ocupados_ponderado[categoria_sector != "9. Sector Ignorado"])) * 100,
      NA_real_
    )
  )

# Tabla 3: Cruce oficial Formalidad del empleo vs. Sector de la unidad
tabla_empleo_sector_er <- base_er |> 
  filter(ESTADO == 1) |> 
  mutate(
    condicion_empleo = case_when(
      EMPLEO == 1 ~ "1. Empleo Formal",
      EMPLEO == 2 ~ "2. Empleo Informal",
      EMPLEO == 9 ~ "9. Empleo Ignorado"
    ),
    categoria_sector = case_when(
      SECTOR == 1 ~ "1. Sector Formal",
      SECTOR == 2 ~ "2. Sector Informal",
      SECTOR == 3 ~ "3. Sector Hogares",
      SECTOR == 9 ~ "9. Sector Ignorado"
    )
  ) |> 
  group_by(condicion_empleo, categoria_sector) |> 
  summarise(
    casos_muestra      = n(),
    ocupados_ponderado = sum(PONDERA, na.rm = TRUE),
    .groups = "drop"
  ) |> 
  mutate(
    pct_total_ocupados = (ocupados_ponderado / sum(ocupados_ponderado)) * 100
  )

# Tabla 4: Indicadores resumen de informalidad en Entre Ríos
resumen_informalidad_er <- base_er |> 
  summarise(
    ocupados_totales       = sum(PONDERA[ESTADO == 1], na.rm = TRUE),
    ocupados_empleo_valido = sum(PONDERA[ESTADO == 1 & EMPLEO %in% c(1, 2)], na.rm = TRUE),
    ocupados_sector_valido = sum(PONDERA[ESTADO == 1 & SECTOR %in% c(1, 2, 3)], na.rm = TRUE),
    
    # Absolutos
    empleo_informal_abs    = sum(PONDERA[empleo_informal], na.rm = TRUE),
    sector_informal_abs    = sum(PONDERA[sector_informal], na.rm = TRUE),
    sector_hogares_abs     = sum(PONDERA[sector_hogares], na.rm = TRUE),
    
    # Tasas oficiales (excluyendo ignorados del denominador, criterio INDEC)
    tasa_empleo_informal   = (empleo_informal_abs / ocupados_empleo_valido) * 100,
    tasa_sector_informal   = (sector_informal_abs / ocupados_sector_valido) * 100
  )

# Guardar la base final completa (con variables de EP + Empleo/Sector Informal)
saveRDS(base_er, rutas$base_final_ep_si)

# Exportar los 4 cuadros resumen a Excel
writexl::write_xlsx(
  list(
    distribucion_empleo = tabla_empleo_er,
    distribucion_sector = tabla_sector_er,
    cruce_empleo_sector = tabla_empleo_sector_er,
    indicadores_resumen = resumen_informalidad_er
  ),
  path = rutas$excel_resumen_si
)
