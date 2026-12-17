# Tesina: Trabajadores en condiciones de informalidad en Entre Ríos

Pipeline para el procesamiento de microdatos de la EPH Total Urbano 2024-2025, según Metodología INDEC Nº 43.
Datos de Informalidad y Economía Popular.

## Estructura de scripts (`scripts/`)
- `00_librerias_y_periodo.R`: cargar librerías, parámetros por período y rutas de archivos.
- `01_importar_y_filtrar.R`: importación de la base y recorte provincial de Entre Ríos.
- `02_subpoblaciones_ep.R`: creación de subpoblaciones de la Economía Popular.
- `03_analisis_ep.R`: análisis de Economía Popular.
- `04_sector_informal.R`: clasificación de empleo informal y sector informal.
- `05_cruces_finales.R`: cruces entre Economía Popular e informalidad y datos de composición e incidencia.
- `06_correr_todo.R`: ejecución iterativa del pipeline para los períodos configurados.
