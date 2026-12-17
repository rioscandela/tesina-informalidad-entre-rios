# Cargar librerias y configuración de periodo
source(here::here("scripts", "00_librerias_y_periodo.R"))

# Abrir la base de Economia Popular
base_er <- readRDS(rutas$base_ep_sin_filtro)

# Aplicar filtro transversal de ingresos (1,5 CBT)
base_er <- base_er |> 
  mutate(
    # Excluye no respuesta (P21 == -9) y conserva ingresos nulos válidos (P21 == 0, ej. TFSR)
    cumple_ingreso_ep = !is.na(P21) & P21 >= 0 & P21 <= umbral_cbt,
    
    # Subpoblaciones con filtro aplicado
    subpob_1_f = subpoblacion_1 & cumple_ingreso_ep,
    subpob_2_f = subpoblacion_2, # queda exenta del filtro
    subpob_3_f = subpoblacion_3 & cumple_ingreso_ep,
    subpob_4_f = subpoblacion_4 & cumple_ingreso_ep,
    subpob_5_f = subpoblacion_5 & cumple_ingreso_ep,
    subpob_6_f = subpoblacion_6 & cumple_ingreso_ep,
    
    # Unión final de la Economía Popular (cada persona se cuenta una vez)
    economia_popular = subpob_1_f | subpob_2_f | subpob_3_f | 
      subpob_4_f | subpob_5_f | subpob_6_f,
    
    # Componente ocupado de la Economía Popular
    ep_ocupada = ESTADO == 1 & economia_popular
  )
# Ponderación con PONDERA: desagregado por subpoblación y totales
resumen_ep_er <- base_er |> 
  summarise(pea_er = sum(PONDERA[ESTADO %in% c(1, 2)], na.rm = TRUE),
            ocupados_er = sum(PONDERA[ESTADO == 1], na.rm = TRUE),
            
            # Subpoblaciones individuales (con filtro 1,5 CBT)
            s1_final = sum(PONDERA[subpob_1_f], na.rm = TRUE),
            s2_final = sum(PONDERA[subpob_2_f], na.rm = TRUE),
            s3_final = sum(PONDERA[subpob_3_f], na.rm = TRUE),
            s4_final = sum(PONDERA[subpob_4_f], na.rm = TRUE),
            s5_final = sum(PONDERA[subpob_5_f], na.rm = TRUE),
            s6_final = sum(PONDERA[subpob_6_f], na.rm = TRUE),
            
            # Totales comparativos (sin corte vs. con corte 1,5 CBT)
            ep_sin_corte_ing = sum(PONDERA[ep_sin_filtro_ingresos], na.rm = TRUE),
            ep_total_1_5cbt = sum(PONDERA[economia_popular], na.rm = TRUE),
            ep_ocupada_1_5cbt = sum(PONDERA[ep_ocupada], na.rm = TRUE)
  )

# Detalle por subpoblación: sin filtro vs. con filtro de ingresos
detalle_subpoblaciones_ep <- tibble(
  subpoblacion = c(
    "1. Cuentapropistas y TFSR no prof.",
    "2. Desocupados no prof.",
    "3. Servicio doméstico no reg.",
    "4. Asalariados con programas de empleo",
    "5. Asalariados inf. en microunidades",
    "6. Patrones no prof. en microunidades",
    "TOTAL ECONOMÍA POPULAR (unión)",
    "EP OCUPADA (ESTADO == 1)"
  ),
  sin_filtro_ingresos = c(
    sum(base_er$PONDERA[base_er$subpoblacion_1], na.rm = TRUE),
    sum(base_er$PONDERA[base_er$subpoblacion_2], na.rm = TRUE),
    sum(base_er$PONDERA[base_er$subpoblacion_3], na.rm = TRUE),
    sum(base_er$PONDERA[base_er$subpoblacion_4], na.rm = TRUE),
    sum(base_er$PONDERA[base_er$subpoblacion_5], na.rm = TRUE),
    sum(base_er$PONDERA[base_er$subpoblacion_6], na.rm = TRUE),
    sum(base_er$PONDERA[base_er$ep_sin_filtro_ingresos], na.rm = TRUE),
    sum(base_er$PONDERA[base_er$ESTADO == 1 & base_er$ep_sin_filtro_ingresos], na.rm = TRUE)
  ),
  con_filtro_1_5cbt = c(
    sum(base_er$PONDERA[base_er$subpob_1_f], na.rm = TRUE),
    sum(base_er$PONDERA[base_er$subpob_2_f], na.rm = TRUE),
    sum(base_er$PONDERA[base_er$subpob_3_f], na.rm = TRUE),
    sum(base_er$PONDERA[base_er$subpob_4_f], na.rm = TRUE),
    sum(base_er$PONDERA[base_er$subpob_5_f], na.rm = TRUE),
    sum(base_er$PONDERA[base_er$subpob_6_f], na.rm = TRUE),
    sum(base_er$PONDERA[base_er$economia_popular], na.rm = TRUE),
    sum(base_er$PONDERA[base_er$ep_ocupada], na.rm = TRUE)
  )
) |> 
  mutate(diferencia = con_filtro_1_5cbt - sin_filtro_ingresos)

# Composición e incidencia de la Economía Popular TOTAL (sobre PEA válida)
pea_perfil <- base_er |> 
  filter(ESTADO %in% c(1, 2)) |> 
  mutate(
    condicion_ep = if_else(economia_popular, "1. Economía Popular Total", "2. Resto de la PEA"),
    
    # 1. Territorio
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
    
    # 3. Edad (Criterio INDEC)
    grupo_edad = case_when(
      CH06 >= 14 & CH06 <= 29 ~ "1. Jóvenes (hasta 29 años)",
      CH06 >= 30 & CH06 <= 64 ~ "2. Adultos (30 a 64 años)",
      CH06 >= 65              ~ "3. Adultos mayores (65 años y más)",
      TRUE                    ~ "Sin dato"
    ),
    
    # 4. Nivel educativo (Criterio INDEC)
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
    
    # 7. Rama de actividad (Criterio Observatorio Entre Ríos - CAES 2 dígitos)
    cod_rama_2d = as.integer(str_sub(str_pad(as.character(PP04B_COD), width = 4, pad = "0"), 1, 2)),
    rama_actividad = case_when(
      (!is.na(PP04B1) & PP04B1 == 1) | cod_rama_2d %in% c(97, 98) ~ "09. Empleo doméstico",
      cod_rama_2d %in% 1:9                                        ~ "01. Agricultura y minería",
      cod_rama_2d %in% 10:33                                      ~ "02. Industria manufacturera",
      cod_rama_2d %in% 41:43                                      ~ "03. Construcción",
      cod_rama_2d %in% 45:47                                      ~ "04. Comercio",
      cod_rama_2d %in% 49:53                                      ~ "05. Transporte y almacenamiento",
      cod_rama_2d %in% 55:56                                      ~ "06. Hotelería y gastronomía",
      cod_rama_2d == 84                                           ~ "07. Administración pública",
      cod_rama_2d %in% 85:88                                      ~ "08. Enseñanza y salud",
      cod_rama_2d == 99 | is.na(cod_rama_2d)                      ~ "11. No bien especificada / Sin dato",
      TRUE                                                        ~ "10. Otras ramas"
    )
  )

calcular_perfil_ep <- function(df, var_dim) {
  df |> 
    group_by(grupo_ep = condicion_ep, categoria = .data[[var_dim]]) |> 
    summarise(
      casos_muestra      = n(),
      pea_ponderada      = sum(PONDERA, na.rm = TRUE),
      .groups = "drop"
    ) |> 
    group_by(grupo_ep) |> 
    mutate(pct_composicion = (pea_ponderada / sum(pea_ponderada)) * 100) |> 
    group_by(categoria) |> 
    mutate(pct_incidencia_pea = (pea_ponderada / sum(pea_ponderada)) * 100) |> 
    ungroup()
}

ep_total_territorio <- calcular_perfil_ep(pea_perfil, "territorio")
ep_total_sexo       <- calcular_perfil_ep(pea_perfil, "sexo")
ep_total_edad       <- calcular_perfil_ep(pea_perfil, "grupo_edad")
ep_total_educacion  <- calcular_perfil_ep(pea_perfil, "nivel_educativo")
ep_total_calif      <- calcular_perfil_ep(pea_perfil, "calificacion")
ep_total_cat_ocup   <- calcular_perfil_ep(pea_perfil, "categoria_ocup")
ep_total_rama       <- calcular_perfil_ep(pea_perfil, "rama_actividad")

# Exportar perfiles y detalle de Economía Popular Total (sobre PEA)
writexl::write_xlsx(
  list(
    "01_Resumen_EP"     = resumen_ep_er,
    "02_Detalle_Subpob" = detalle_subpoblaciones_ep,
    "03_EP_Territorio"  = ep_total_territorio,
    "04_EP_Sexo"        = ep_total_sexo,
    "05_EP_Edad"        = ep_total_edad,
    "06_EP_Educacion"   = ep_total_educacion,
    "07_EP_Calif_CNO"   = ep_total_calif,
    "08_EP_Cat_Ocup"    = ep_total_cat_ocup,
    "09_EP_Rama"        = ep_total_rama
  ),
  path = rutas$excel_ep_total
)

# Guardar el archivo final de Economia Popular
saveRDS(base_er, rutas$base_ep_final)
