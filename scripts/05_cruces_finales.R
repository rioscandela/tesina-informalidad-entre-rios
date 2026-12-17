# Cargar librerias y configuración de periodo
source(here::here("scripts", "00_librerias_y_periodo.R"))

# Abrir la base de Economia Popular
base_er <- readRDS(rutas$base_final_ep_si)

# Clasificar a los ocupados en ambas matrices según sector y empleo (fila por fila).
ocupados_er <- base_er |> 
  filter(ESTADO == 1) |> 
  mutate(
    # A. Matriz 1: Economía Popular vs. Formalidad del Empleo (EMPLEO)
    cruce_ep_empleo = case_when(
      ep_ocupada & EMPLEO == 2          ~ "1. Núcleo superpuesto (EP con Empleo Informal)",
      ep_ocupada & EMPLEO == 1          ~ "2. Solo EP (EP con Empleo Formal)",
      !ep_ocupada & EMPLEO == 2         ~ "3. Solo Empleo Informal (Fuera de la EP)",
      !ep_ocupada & EMPLEO == 1         ~ "4. Empleo Formal (Fuera de ambos)",
      EMPLEO == 9                       ~ "5. Empleo Ignorado (INDEC)",
      TRUE                              ~ "Sin dato"
    ),
    
    # B. Matriz 2: Economía Popular vs. Sector Institucional (SECTOR)
    cruce_ep_sector = case_when(
      ep_ocupada & SECTOR == 2          ~ "1. Núcleo superpuesto (EP y Sector Informal)",
      ep_ocupada & SECTOR == 1          ~ "2a. EP en Sector Formal (Monot. social / microunidad reg.)",
      ep_ocupada & SECTOR == 3          ~ "2b. EP en Sector Hogares (Servicio doméstico)",
      !ep_ocupada & SECTOR == 2         ~ "3. Solo Sector Informal (No EP)",
      !ep_ocupada & SECTOR %in% c(1, 3) ~ "4. Sector Formal / Hogares (Fuera de ambos)",
      SECTOR == 9                       ~ "5. Sector Ignorado (INDEC)",
      TRUE                              ~ "Sin dato"
    )
  )

# Tablas resumen de ambas matrices (porcentaje principal sobre casos válidos)
tabla_matriz_ep_empleo <- ocupados_er |> 
  group_by(cruce_ep_empleo) |> 
  summarise(
    casos_muestra      = n(),
    ocupados_ponderado = sum(PONDERA, na.rm = TRUE),
    .groups = "drop"
  ) |> 
  mutate(
    pct_empleos_validos = if_else(
      cruce_ep_empleo != "5. Empleo Ignorado (INDEC)",
      (ocupados_ponderado / sum(ocupados_ponderado[cruce_ep_empleo != "5. Empleo Ignorado (INDEC)"])) * 100,
      NA_real_
    )
  )

tabla_matriz_ep_sector <- ocupados_er |> 
  group_by(cruce_ep_sector) |> 
  summarise(
    casos_muestra      = n(),
    ocupados_ponderado = sum(PONDERA, na.rm = TRUE),
    .groups = "drop"
  ) |> 
  mutate(
    pct_sectores_validos = if_else(
      cruce_ep_sector != "5. Sector Ignorado (INDEC)",
      (ocupados_ponderado / sum(ocupados_ponderado[cruce_ep_sector != "5. Sector Ignorado (INDEC)"])) * 100,
      NA_real_
    )
  )

# Tabla unificada de indicadores de solapamiento (sobre casos válidos)
tabla_solapamientos <- bind_rows(
  ocupados_er |> 
    filter(EMPLEO %in% c(1, 2)) |> 
    summarise(
      dimension                  = "1. Empleo Informal (EMPLEO == 2)",
      total_ep_valida            = sum(PONDERA[ep_ocupada], na.rm = TRUE),
      total_informal_indec       = sum(PONDERA[EMPLEO == 2], na.rm = TRUE),
      nucleo_superpuesto         = sum(PONDERA[ep_ocupada & EMPLEO == 2], na.rm = TRUE),
      pct_indec_explicado_por_ep = (nucleo_superpuesto / total_informal_indec) * 100,
      pct_ep_captada_por_indec   = (nucleo_superpuesto / total_ep_valida) * 100
    ),
  
  ocupados_er |> 
    filter(SECTOR %in% c(1, 2, 3)) |> 
    summarise(
      dimension                  = "2. Sector Informal (SECTOR == 2)",
      total_ep_valida            = sum(PONDERA[ep_ocupada], na.rm = TRUE),
      total_informal_indec       = sum(PONDERA[SECTOR == 2], na.rm = TRUE),
      nucleo_superpuesto         = sum(PONDERA[ep_ocupada & SECTOR == 2], na.rm = TRUE),
      pct_indec_explicado_por_ep = (nucleo_superpuesto / total_informal_indec) * 100,
      pct_ep_captada_por_indec   = (nucleo_superpuesto / total_ep_valida) * 100
    )
)


# COMPOSICIÓN INTERNA E INCIDENCIA (SOBRE CASOS VÁLIDOS)

# 1. Preparar datos
ocupados_perfil <- ocupados_er |> 
  mutate(
    # Unificar 2a y 2b en Sector para mantener robustez muestral en los cruces
    cruce_sector_4cat = case_when(
      cruce_ep_sector == "1. Núcleo superpuesto (EP y Sector Informal)"  ~ "1. Núcleo superpuesto (EP y Sector Informal)",
      str_starts(cruce_ep_sector, "2")                               ~ "2. Solo EP (Sector Formal / Hogares)",
      cruce_ep_sector == "3. Solo Sector Informal (No EP)"             ~ "3. Solo Sector Informal (No EP)",
      cruce_ep_sector == "4. Sector Formal / Hogares (Fuera de ambos)" ~ "4. Sector Formal / Hogares (Fuera de ambos)",
      TRUE                                                           ~ "5. Sector Ignorado (INDEC)"
    ),
    
    # 1. Territorio (EPH Total Urbano - Entre Ríos)
    territorio = case_when(
      AGLOMERADO == 6  ~ "1. Gran Paraná",
      AGLOMERADO == 14 ~ "2. Concordia",
      AGLOMERADO == 46 ~ "3. Resto Urbano Entre Ríos",
      TRUE             ~ "Sin dato"
    ),
    
    # 2. Sexo
    sexo = case_when(
      CH04 == 1 ~ "Varones",
      CH04 == 2 ~ "Mujeres",
      TRUE      ~ "Sin dato"
    ),
    
    # 3. Edad (Criterio INDEC: hasta 29, 30 a 64, 65 y más)
    grupo_edad = case_when(
      CH06 >= 14 & CH06 <= 29 ~ "1. Jóvenes (hasta 29 años)",
      CH06 >= 30 & CH06 <= 64 ~ "2. Adultos (30 a 64 años)",
      CH06 >= 65              ~ "3. Adultos mayores (65 años y más)",
      TRUE                    ~ "Sin dato"
    ),
    
    # 4. Nivel educativo (Criterio INDEC: 4 categorías)
    nivel_educativo = case_when(
      NIVEL_ED %in% c(1, 2, 3, 7) ~ "1. Hasta secundario incompleto",
      NIVEL_ED == 4               ~ "2. Secundario completo",
      NIVEL_ED == 5               ~ "3. Superior y universitario incompleto",
      NIVEL_ED == 6               ~ "4. Superior y universitario completo",
      TRUE                        ~ "Sin dato"
    ),
    
    # 5. Calificación ocupacional CNO (5.º dígito de PP04D_COD)
    calif_cno = str_sub(str_pad(as.character(PP04D_COD), width = 5, pad = "0"), 5, 5),
    calificacion = case_when(
      calif_cno == "1" ~ "1. Profesional",
      calif_cno == "2" ~ "2. Técnica",
      calif_cno == "3" ~ "3. Operativa",
      calif_cno == "4" ~ "4. No calificada",
      TRUE             ~ "Sin dato / No definido"
    ),
    
    # 6. Categoría ocupacional (códigos 1 a 4)
    categoria_ocup = case_when(
      CAT_OCUP == 1 ~ "1. Patrón",
      CAT_OCUP == 2 ~ "2. Cuenta propia",
      CAT_OCUP == 3 ~ "3. Asalariado",
      CAT_OCUP == 4 ~ "4. Trabajador familiar sin remuneración",
      TRUE          ~ "Sin dato"
    ),
    
    # 7. Rama de actividad (CAES 2 dígitos - 10 ramas)
    cod_rama_2d = as.integer(str_sub(str_pad(as.character(PP04B_COD), width = 4, pad = "0"), 1, 2)),
    rama_actividad = case_when(
      PP04B1 == 1 | cod_rama_2d %in% c(97, 98) ~ "09. Empleo doméstico",
      cod_rama_2d %in% 1:9                     ~ "01. Agricultura y minería",
      cod_rama_2d %in% 10:33                   ~ "02. Industria manufacturera",
      cod_rama_2d %in% 41:43                   ~ "03. Construcción",
      cod_rama_2d %in% 45:47                   ~ "04. Comercio",
      cod_rama_2d %in% 49:53                   ~ "05. Transporte y almacenamiento",
      cod_rama_2d %in% 55:56                   ~ "06. Hotelería y gastronomía",
      cod_rama_2d == 84                        ~ "07. Administración pública",
      cod_rama_2d %in% 85:88                   ~ "08. Enseñanza y salud",
      cod_rama_2d == 99 | is.na(cod_rama_2d)   ~ "11. No bien especificada / Sin dato",
      TRUE                                     ~ "10. Otras ramas"
    )
  )

# 2. Función para calcular COMPOSICIÓN e INCIDENCIA
calcular_composicion <- function(df, var_cruce, var_dim, etiqueta_ignorado) {
  df |> 
    filter(.data[[var_cruce]] != etiqueta_ignorado) |> 
    group_by(cuadrante = .data[[var_cruce]], categoria = .data[[var_dim]]) |> 
    summarise(
      casos_muestra      = n(),
      ocupados_ponderado = sum(PONDERA, na.rm = TRUE),
      .groups = "drop"
    ) |> 
    # A. Composición interna: suma 100% dentro de cada cuadrante
    group_by(cuadrante) |> 
    mutate(
      pct_composicion = (ocupados_ponderado / sum(ocupados_ponderado)) * 100
    ) |> 
    # B. Incidencia: suma 100% dentro de cada categoría (sobre ocupados válidos)
    group_by(categoria) |> 
    mutate(
      pct_incidencia = (ocupados_ponderado / sum(ocupados_ponderado)) * 100
    ) |> 
    ungroup()
}

# 3. Tablas de composición e incidencia para Matriz 1 (EP x Empleo)
empleo_territorio <- calcular_composicion(ocupados_perfil, "cruce_ep_empleo", "territorio", "5. Empleo Ignorado (INDEC)")
empleo_sexo       <- calcular_composicion(ocupados_perfil, "cruce_ep_empleo", "sexo", "5. Empleo Ignorado (INDEC)")
empleo_edad       <- calcular_composicion(ocupados_perfil, "cruce_ep_empleo", "grupo_edad", "5. Empleo Ignorado (INDEC)")
empleo_educacion  <- calcular_composicion(ocupados_perfil, "cruce_ep_empleo", "nivel_educativo", "5. Empleo Ignorado (INDEC)")
empleo_calif      <- calcular_composicion(ocupados_perfil, "cruce_ep_empleo", "calificacion", "5. Empleo Ignorado (INDEC)")
empleo_cat_ocup   <- calcular_composicion(ocupados_perfil, "cruce_ep_empleo", "categoria_ocup", "5. Empleo Ignorado (INDEC)")
empleo_rama       <- calcular_composicion(ocupados_perfil, "cruce_ep_empleo", "rama_actividad", "5. Empleo Ignorado (INDEC)")

# 4. Tablas de composición e incidencia para Matriz 2 (EP x Sector)
sector_territorio <- calcular_composicion(ocupados_perfil, "cruce_sector_4cat", "territorio", "5. Sector Ignorado (INDEC)")
sector_sexo       <- calcular_composicion(ocupados_perfil, "cruce_sector_4cat", "sexo", "5. Sector Ignorado (INDEC)")
sector_edad       <- calcular_composicion(ocupados_perfil, "cruce_sector_4cat", "grupo_edad", "5. Sector Ignorado (INDEC)")
sector_educacion  <- calcular_composicion(ocupados_perfil, "cruce_sector_4cat", "nivel_educativo", "5. Sector Ignorado (INDEC)")
sector_calif      <- calcular_composicion(ocupados_perfil, "cruce_sector_4cat", "calificacion", "5. Sector Ignorado (INDEC)")
sector_cat_ocup   <- calcular_composicion(ocupados_perfil, "cruce_sector_4cat", "categoria_ocup", "5. Sector Ignorado (INDEC)")
sector_rama       <- calcular_composicion(ocupados_perfil, "cruce_sector_4cat", "rama_actividad", "5. Sector Ignorado (INDEC)")


# EXPORTAR RESULTADOS A EXCEL

dir.create(here("output"), showWarnings = FALSE)

tablas_exportar <- list(
  # Resumen general y solapamientos
  "01_Matriz_EP_Empleo"      = tabla_matriz_ep_empleo,
  "02_Matriz_EP_Sector"      = tabla_matriz_ep_sector,
  "03_Solapamientos"         = tabla_solapamientos,
  
  # Perfiles Matriz 1 (EP x Empleo)
  "04_Empleo_Territorio"     = empleo_territorio,
  "05_Empleo_Sexo"           = empleo_sexo,
  "06_Empleo_Edad"           = empleo_edad,
  "07_Empleo_Educacion"      = empleo_educacion,
  "08_Empleo_Calif_CNO"      = empleo_calif,
  "09_Empleo_Cat_Ocup"       = empleo_cat_ocup,
  "10_Empleo_Rama"           = empleo_rama,
  
  # Perfiles Matriz 2 (EP x Sector)
  "11_Sector_Territorio"     = sector_territorio,
  "12_Sector_Sexo"           = sector_sexo,
  "13_Sector_Edad"           = sector_edad,
  "14_Sector_Educacion"      = sector_educacion,
  "15_Sector_Calif_CNO"      = sector_calif,
  "16_Sector_Cat_Ocup"       = sector_cat_ocup,
  "17_Sector_Rama"           = sector_rama
)

writexl::write_xlsx(
  tablas_exportar,
  path = rutas$excel_matrices
)

saveRDS(ocupados_perfil, rutas$base_final_matrices)
