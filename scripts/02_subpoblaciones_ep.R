# Cargar librerias y configuración de periodo

source(here::here("scripts", "00_librerias_y_periodo.R"))

# Abrir la base de Entre Ríos
base_er <- readRDS(rutas$base_filtrada)

# Subpoblación 1: Cuentapropistas y TFSR no profesionales

# Extraer el 5to dígito del CNO (completando con 0 a la izquierda los 5 digitos) 
base_er <- base_er |> 
  mutate(cno_5 = as.numeric(substr(str_pad(as.character(PP04D_COD),
                                           width = 5, side = "left", pad = "0"), 5, 5)),
    
# Definir pertenencia a Subpoblación 1
    subpoblacion_1 = case_when(
      ESTADO == 1 & 
        CAT_OCUP %in% c(2, 4) & 
        (!is.na(cno_5) & cno_5 != 1) & 
        ((cno_5 %in% c(3, 4)) | (cno_5 == 2 & PP05I %in% c(2, 4))) ~ TRUE,
      TRUE ~ FALSE  ))

# Subpoblación 2: Desocupados no profesionales
base_er <- base_er |> 
  mutate(
    subpoblacion_2 = case_when(
  ESTADO == 2 & 
    (NIVEL_ED != 6 | is.na(NIVEL_ED)) &
    (CAT_OCUP %in% c(2, 4, 9)| is.na(CAT_OCUP) |
       (CAT_OCUP == 3 & PP11N %in% c(2, 9))) ~ TRUE,
TRUE ~ FALSE))

# Subpoblación 3: Trabajadores del servicio doméstico no registrado
base_er <- base_er |> 
  mutate(
    subpoblacion_3 = case_when(
      ESTADO == 1 & CAT_OCUP == 3 & PP04B1 == 1 & PP07H == 2 ~ TRUE,
    TRUE ~ FALSE))

# Subpoblación 4: Asalariados no registrados vinculados a programas de empleo o ayuda social
base_er <- base_er |> 
  mutate(
    # Limpiamos NA y -9 de las variables monetarias V5 y sumamos fila por fila
    suma_v5 = pmax(V5_01_M, 0, na.rm = TRUE) + 
      pmax(V5_02_M, 0, na.rm = TRUE) +
      pmax(V5_03_M, 0, na.rm = TRUE),
    
    subpoblacion_4 = case_when(
      ESTADO == 1 & CAT_OCUP == 3 & PP07H == 2 &
        ((P21 > 0 & suma_v5 >= (P21 *0.5)) |
           (PP07B1_01 == 1)) ~ TRUE,
    TRUE ~ FALSE ) )
      
# Subpoblación 5: Asalariados no registrados en microestablecimientos
base_er <- base_er |> 
  mutate(
    subpoblacion_5 = case_when(
      ESTADO == 1 & CAT_OCUP == 3 & PP07H == 2 &
       ((PP04C %in% 1:5) | (PP04C == 99 & PP04C99 == 1)) &
        cno_5 %in% c(2, 3, 4) ~ TRUE,
      TRUE ~ FALSE ) )

# Subpoblación 6: Patrones en microestablecimientos

base_er <- base_er |> 
  mutate(
    subpoblacion_6 = case_when(
      ESTADO == 1 & CAT_OCUP == 1 &
        ((PP04C %in% 1:5) | (PP04C == 99 & PP04C99 == 1)) &
        cno_5 %in% c(2, 3, 4) ~ TRUE,
      TRUE ~ FALSE ) )

# Unión de las 6 subpoblaciones (cada persona se cuenta una única vez)

base_er <- base_er |> 
  mutate(
    ep_sin_filtro_ingresos = subpoblacion_1 | subpoblacion_2 | subpoblacion_3 | 
      subpoblacion_4 | subpoblacion_5 | subpoblacion_6)

# Guardar el archivo filtrado: queda la base de economia popular sin filtro de ingresos

saveRDS(base_er, rutas$base_ep_sin_filtro)
