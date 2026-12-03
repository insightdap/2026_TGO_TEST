
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(lubridate)
library(googlesheets4)
library(googledrive)
# library(arrow)

source("R/auth.R")
source("R/theme_tgo.R")
source("R/utils_data.R")
source("R/utils_metrics.R")
source("R/utils_export.R")

`%||%` <- function(x, y) if (length(x) == 0 || is.na(x)) y else x

config <- tgo_config()
cliente <- config$cliente$nombre
offset_horas <- config$encuesta$zona_horaria_offset_horas
min_n <- config$reglas_negocio$min_n_grupo
confianza <- config$reglas_negocio$moe_confianza
p_moe <- config$reglas_negocio$moe_p



# =============================================================================
# 1. Extracción -------------------------------
# =============================================================================

tgo_auth(config)

sheets <- config$google_sheets

respuestas <- read_sheet(sheets$respuestas_id) |>
  mutate(
    `Submitted at` = as.POSIXct(`Submitted at`),
    fecha = `Submitted at` - hours(offset_horas)
  ) |> 
  relocate(fecha,.after = `Submitted at`) |> 
  filter(!is.na(rf)) #Eliminando capturas de datos sin referencia de colaborador

base_personas <- read_sheet(sheets$base_personas_id) |>
  # `user_login` llega como columna de lista (artefacto de la hoja origen); se aplana.
  mutate(user_login = purrr::map_chr(user_login, ~ as.character(.x[1])))

modelo <- read_sheet(sheets$catalogos_id, sheet = "modelo")

#Demográficos de la encuesta
key_genero <- read_sheet(sheets$catalogos_id, sheet = "genero")
key_jerarquia <- read_sheet(sheets$catalogos_id, sheet = "jerarquia")
key_tiempo_laboral <- read_sheet(sheets$catalogos_id, sheet = "tiempo_laboral")
key_edad <- read_sheet(sheets$catalogos_id, sheet = "edad")
key_nps <- read_sheet(sheets$catalogos_id, sheet = "nps")

base_personas <- base_personas |>
  mutate(respondio = rf %in% respuestas$rf)

cols_area_con_datos <- base_personas |>
  select(starts_with("area_")) |>
  select(where(~ any(!is.na(.x)))) |>
  names()

segmentos_base <- c("pais", cols_area_con_datos)

# =============================================================================
# 2. respuestas_long (joins) + catálogo de niveles/orden demográficos ---------
# =============================================================================
respuestas_long <- build_respuestas_long(respuestas, base_personas, modelo)

niveles_demo <- bind_rows(
  tibble(segmento = "dem_genero", nivel = ordenar_categorias(key_genero)),
  tibble(segmento = "dem_jerarquia", nivel = ordenar_categorias(key_jerarquia)),
  tibble(segmento = "dem_tiempo_laboral", nivel = ordenar_categorias(key_tiempo_laboral)),
  tibble(segmento = "dem_edad", nivel = ordenar_categorias(key_edad)),
  tibble(segmento = "dem_nps", nivel = c("Promotores", "Pasivos", "Detractores", "Sin responder"))
) |>
  group_by(segmento) |>
  mutate(orden = row_number()) |>
  ungroup()

segmentos_demo <- c("dem_genero", "dem_jerarquia", "dem_tiempo_laboral", "dem_edad", "dem_nps")

# =============================================================================
# 3. RESULTADOS: favorabilidad total y segmentada -----------------------------
# =============================================================================
resultados_total <- bind_rows(
  resumir_favorabilidad(respuestas_long,"modelo") |> mutate(nivel = "global"),
  resumir_favorabilidad(respuestas_long, c("dimension","modelo")) |> mutate(nivel = "dimension"),
  resumir_favorabilidad(respuestas_long, c("dimension", "factor","modelo")) |> mutate(nivel = "factor"),
  resumir_favorabilidad(respuestas_long, c("id_cuestionario", "pregunta", "dimension", "factor", "orden_reporte", "modelo")) |>
    mutate(nivel = "pregunta")
)

# El semáforo se calibra con el %alto de las 50 preguntas ESTÁNDAR (nivel pregunta, total)
breaks_semaforo <- resultados_total |>
  filter(nivel == "pregunta", modelo == "estandar") |>
  pull(pct_alto) |>
  compute_semaforo_breaks()

resultados_total <- resultados_total |>
  mutate(semaforo = if_else(is.na(pct_alto), NA_character_, clasificar_semaforo(pct_alto, breaks_semaforo)))

resultados_segmento <- map_dfr(segmentos_demo, function(seg) {
  datos_seg <- respuestas_long |> mutate(grupo = limpiar_grupo(.data[[seg]]))
  bind_rows(
    resumir_favorabilidad(datos_seg,  c("modelo", "grupo")) |> mutate(nivel = "global"),
    resumir_favorabilidad(datos_seg, c("dimension", "modelo", "grupo")) |> mutate(nivel = "dimension"),
    resumir_favorabilidad(datos_seg, c("dimension", "factor", "modelo", "grupo")) |> mutate(nivel = "factor"),
    resumir_favorabilidad(datos_seg, c("id_cuestionario", "pregunta", "dimension", "factor", "orden_reporte", "modelo", "grupo")) |>
      mutate(nivel = "pregunta")
  ) |> mutate(segmento = seg)
}) |>
  mutate(
    across(c(promedio, pct_bajo, pct_medio, pct_alto), ~ suprimir_si_n_insuficiente(.x, n_validas, min_n)),
    semaforo = if_else(is.na(pct_alto), NA_character_, clasificar_semaforo(pct_alto, breaks_semaforo))
  )

resultados_segmento_base <- map_dfr(segmentos_base, function(seg) {
  datos_seg <- respuestas_long |> mutate(grupo = limpiar_grupo(.data[[seg]]))
  bind_rows(
    resumir_favorabilidad(datos_seg,  c("modelo", "grupo")) |> mutate(nivel = "global"),
    resumir_favorabilidad(datos_seg, c("dimension", "modelo", "grupo")) |> mutate(nivel = "dimension"),
    resumir_favorabilidad(datos_seg, c("dimension", "factor", "modelo", "grupo")) |> mutate(nivel = "factor"),
    resumir_favorabilidad(datos_seg, c("id_cuestionario", "pregunta", "dimension", "factor", "orden_reporte", "modelo", "grupo")) |>
      mutate(nivel = "pregunta")
  ) |> mutate(segmento = seg)
}) |>
  mutate(
    across(c(promedio, pct_bajo, pct_medio, pct_alto), ~ suprimir_si_n_insuficiente(.x, n_validas, min_n)),
    semaforo = if_else(is.na(pct_alto), NA_character_, clasificar_semaforo(pct_alto, breaks_semaforo))
  )


# =============================================================================
# 4. NPS ----------------------------------------------------------------------
# =============================================================================
nps_resumen <- respuestas |>
  filter(!is.na(nps_question)) |>
  mutate(
    categoria_nps = case_when(
      nps_question >= 9 ~ "Promotores",
      nps_question >= 7 ~ "Pasivos",
      TRUE ~ "Detractores"
    )
  ) |>
  count(categoria_nps) |>
  mutate(pct = round(100 * n / sum(n),digits = 0))

nps_score <- (nps_resumen$pct[nps_resumen$categoria_nps == "Promotores"] %||% 0) -
  (nps_resumen$pct[nps_resumen$categoria_nps == "Detractores"] %||% 0)

nps_numeros <- respuestas %>% 
  filter(!is.na(nps_question)) |>
  count(nps_question) %>% 
  mutate(pct = round(n/sum(n)*100,digits = 0),
         color_nps = case_when(nps_question<=6 ~ "#d73027",
                                 nps_question<=8 ~ "#fee08b",
                                 nps_question<=10 ~ "#1a9850"))


nps_segmento <- map_dfr(segmentos_demo, function(seg) {
  
  datos_seg <- respuestas_long |> mutate(grupo = limpiar_grupo(.data[[seg]]))
  
  resumir_nps(datos_seg,  "grupo") |> mutate(nivel = "global") |> 
    mutate(segmento = seg)
  
}) |> 
  mutate(
    across(c(promedio, pct_detractores, pct_pasivos, pct_promotores, nps_score), ~ suprimir_si_n_insuficiente(.x, n_validas, min_n))
  )

# =============================================================================
# 6. Comentarios: consolidado + categorización preliminar por palabra clave----
# =============================================================================
reglas_tema <- tribble(
  ~tema, ~patron,
  "Liderazgo", "l[ií]der|jefe|supervisor|gerente",
  "Compensación y beneficios", "salari|sueldo|beneficio|compensaci",
  "Comunicación", "comunicaci|informaci[oó]n",
  "Ambiente y cultura", "ambiente|cultura|compa[ñn]er|clima",
  "Crecimiento y desarrollo", "crecimiento|desarroll|capacitaci|aprend",
  "Carga laboral / bienestar", "carga laboral|estr[ée]s|balance|bienestar|horario"
)

clasificar_tema <- function(texto) {
  if (is.na(texto) || str_trim(texto) == "") return(NA_character_)
  texto_low <- str_to_lower(texto)
  for (i in seq_len(nrow(reglas_tema))) {
    if (str_detect(texto_low, reglas_tema$patron[i])) return(reglas_tema$tema[i])
  }
  "Otro"
}

comentarios <- respuestas |>
  select(rf, dem_genero, dem_jerarquia, dem_tiempo_laboral, dem_edad,
         comentario_1, comentario_2, nps_comentario) |>
  pivot_longer(
    cols = c(comentario_1, comentario_2, nps_comentario),
    names_to = "origen", values_to = "texto"
  ) |>
  filter(!is.na(texto), str_trim(texto) != "") |>
  mutate(tema = map_chr(texto, clasificar_tema))

# =============================================================================
# 7. Excel exportable (misma matriz y colores que los dashboards) -------------
# =============================================================================
# metricas_pregunta_segmento <- resultados_segmento |>
#   filter(nivel == "pregunta") |>
#   select(segmento, grupo, pregunta, orden_reporte, n_validas, pct_alto) |>
#   mutate(pct_alto = round(pct_alto,0)) |>
#   arrange(orden_reporte)
# 
# metricas_factor_global <- resultados_total |>
#   filter(nivel == "factor") |>
#   select(factor, n_validas, pct_alto) |> 
#   mutate(pct_alto = round(pct_alto,0))
# 
# wb_excel <- construir_excel_resultados(
#   metricas_pregunta_segmento, metricas_factor_global,
#   breaks = breaks_semaforo, min_n = min_n
# )
# 
# # archivo <- file.path("exports", paste0("resultados_matriz_", format(Sys.Date(), "%Y%m%d"), ".xlsx"))
# archivo <- file.path("exports", paste0("resultados_matriz_",".xlsx"))
# wb_save(wb_excel, archivo, overwrite = TRUE)



