# =========================================================================
# CHAGAS, SÍFILIS Y VIH — CONGÉNITO Y EMBARAZADAS
# Clasificación de casos e indicadores. Se corre de arriba hacia abajo.
# =========================================================================



# 0. Paquetes y archivos propios ------------------------------------------

pacman::p_load(rio, here, tidyverse, lubridate, skimr, janitor, naniar, gt)

source(here("configuracion_inicial", "configuracion.R"))   # diccionarios y columnas
source(here("funciones", "funcion_multiregistro.R"))       # reordenar_por_caso()
source(here("funciones", "funciones_clasificacion.R"))     # clasificar_...()



# 1. Importación ------------------------------------------------------------
# Importa todos los archivos de data/ (un objeto por archivo)

import_list(list.files(here("data"), full.names = TRUE), na.strings = c("", "NA")) |>
  list2env(envir = .GlobalEnv)



# 2. Exploración --------------------------------------------------------------

glimpse(ChCongenito_curso)
glimpse(ChEmbarazadas_curso)
glimpse(SifilisCongenito_curso)
glimpse(SifilisEmbarazadas_curso)
glimpse(VIHCongenito_curso)
glimpse(VIHEmbarazadas_curso)

skim(ChCongenito_curso)
gg_miss_var(ChCongenito_curso)



# 3. Limpieza -----------------------------------------------------------------
# Nombres de columnas, fechas y tildes rotas

limpiar_base <- function(base) {
  
  arreglos_tildes <- c("d¿as" = "días",
                       "a¿os" = "años")
  
  base |>
    clean_names() |>
    mutate(across(starts_with("fecha") & where(is.character), dmy)) |>
    mutate(grupo_etario_diagnostico =
             str_replace_all(grupo_etario_diagnostico, arreglos_tildes))
}

ChCongenito_curso        <- limpiar_base(ChCongenito_curso)
ChEmbarazadas_curso      <- limpiar_base(ChEmbarazadas_curso)
SifilisCongenito_curso   <- limpiar_base(SifilisCongenito_curso)
SifilisEmbarazadas_curso <- limpiar_base(SifilisEmbarazadas_curso)
VIHCongenito_curso       <- limpiar_base(VIHCongenito_curso)
VIHEmbarazadas_curso     <- limpiar_base(VIHEmbarazadas_curso)



# 4. De multirregistro a una fila por caso ----------------------------------

# 4.1 Chagas
ChCongenito_caso <- reordenar_por_caso(ChCongenito_curso,
                                       cols_caso          = cols_caso_ch_cg,
                                       col_prueba         = col_prueba_ch,
                                       diccionario_prueba = tecnicas_ch,
                                       patrones_resultado = patrones_resultado_ch,
                                       cols_resultado     = cols_resultado_ch,
                                       col_fecha_ref      = col_fecha_ref_ch,
                                       cols_muestra       = cols_muestra_ch)

ChEmbarazadas_caso <- reordenar_por_caso(ChEmbarazadas_curso,
                                         cols_caso          = cols_caso_ch_emb,
                                         col_prueba         = col_prueba_ch,
                                         diccionario_prueba = tecnicas_ch,
                                         patrones_resultado = patrones_resultado_ch,
                                         cols_resultado     = cols_resultado_ch,
                                         col_fecha_ref      = col_fecha_ref_ch,
                                         cols_muestra       = cols_muestra_ch)

# 4.2 Sífilis
SifilisCongenito_caso <- reordenar_por_caso(SifilisCongenito_curso,
                                            cols_caso          = cols_caso_sf_cg,
                                            col_prueba         = col_prueba_sf,
                                            diccionario_prueba = tipo_por_tecnica_sf,
                                            patrones_resultado = patrones_resultado_sf,
                                            cols_resultado     = cols_resultado_sf,
                                            col_fecha_ref      = col_fecha_ref_sf,
                                            cols_muestra       = cols_muestra_sf)

SifilisEmbarazadas_caso <- reordenar_por_caso(SifilisEmbarazadas_curso,
                                              cols_caso          = cols_caso_sf_emb,
                                              col_prueba         = col_prueba_sf,
                                              diccionario_prueba = tipo_por_tecnica_sf,
                                              patrones_resultado = patrones_resultado_sf,
                                              cols_resultado     = cols_resultado_sf,
                                              col_fecha_ref      = col_fecha_ref_sf,
                                              cols_muestra       = cols_muestra_sf)

# 4.3 VIH
VIHCongenito_caso <- reordenar_por_caso(VIHCongenito_curso,
                                        cols_caso          = cols_caso_vih_cg,
                                        col_prueba         = col_prueba_vih,
                                        diccionario_prueba = tecnicas_vih,
                                        patrones_resultado = patrones_resultado_vih,
                                        cols_resultado     = cols_resultado_vih,
                                        col_fecha_ref      = col_fecha_ref_vih,
                                        cols_muestra       = cols_muestra_vih)

VIHEmbarazadas_caso <- reordenar_por_caso(VIHEmbarazadas_curso,
                                          cols_caso          = cols_caso_vih_emb,
                                          col_prueba         = col_prueba_vih,
                                          diccionario_prueba = tecnicas_vih,
                                          patrones_resultado = patrones_resultado_vih,
                                          cols_resultado     = cols_resultado_vih,
                                          col_fecha_ref      = col_fecha_ref_vih,
                                          cols_muestra       = cols_muestra_vih)



# 5. Clasificación ------------------------------------------------------------

# 5.1 Chagas
clas_ch_cg <- clasificar_ch_cg(ChCongenito_caso,
                               grupos             = grupos_ch,
                               estadio_confirmado = estadio_confirmado_ch,
                               estadio_descartado = estadio_descartado_ch,
                               meses_corte        = meses_corte_ch,
                               col_nacimiento     = col_fecha_nacimiento_ch,
                               cols_salida        = cols_salida_ch)

clas_ch_emb <- clasificar_ch_emb(ChEmbarazadas_caso,
                                 grupos      = grupos_ch,
                                 cols_salida = cols_salida_ch)

# 5.2 Sífilis
clas_sf_cg  <- clasificar_sf(SifilisCongenito_caso,
                             tipos       = tipos_sf,
                             cols_salida = cols_salida_sf)

clas_sf_emb <- clasificar_sf(SifilisEmbarazadas_caso,
                             tipos       = tipos_sf,
                             cols_salida = cols_salida_sf)

# 5.3 VIH
clas_vih_cg  <- clasificar_vih(VIHCongenito_caso,   cols_salida = cols_salida_vih)
clas_vih_emb <- clasificar_vih(VIHEmbarazadas_caso, cols_salida = cols_salida_vih)



# 6. Tablas de clasificación --------------------------------------------------

# 6.1 Chagas -------------------------------------------------------------------

conteo_clas_ch_cg <- clas_ch_cg |>
  count(clasificacion, name = "n_cg") |>
  mutate(pct_cg = n_cg / sum(n_cg))

conteo_clas_ch_emb <- clas_ch_emb |>
  count(clasificacion, name = "n_emb") |>
  mutate(pct_emb = n_emb / sum(n_emb))

orden_clas_ch <- c("Confirmado", "Sospechoso", "Descartado",
                   "Sin laboratorio", "A revisar")

tabla_clas_ch <- full_join(conteo_clas_ch_cg, conteo_clas_ch_emb, by = "clasificacion") |>
  mutate(across(c(n_cg, pct_cg, n_emb, pct_emb), ~ replace_na(.x, 0))) |>
  arrange(match(clasificacion, orden_clas_ch))

tabla_clas_ch <- tabla_clas_ch |>
  bind_rows(tabla_clas_ch |>
              summarise(clasificacion = "Total",
                        across(c(n_cg, pct_cg, n_emb, pct_emb), sum)))

tabla_final_clas_ch <- tabla_clas_ch |>
  gt() |>
  tab_header(title    = "Clasificación final de los casos de Chagas",
             subtitle = "Casos notificados (una fila por id_evento_caso)") |>
  tab_spanner(label = "Chagas congénito",      columns = c(n_cg, pct_cg)) |>
  tab_spanner(label = "Chagas en embarazadas", columns = c(n_emb, pct_emb)) |>
  cols_label(clasificacion = "Clasificación",
             n_cg = "Casos", pct_cg = "%", n_emb = "Casos", pct_emb = "%") |>
  fmt_percent(columns = c(pct_cg, pct_emb), decimals = 1) |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = clasificacion == "Total")) |>
  tab_source_note("Confirmado: método directo positivo, o 2 o más grupos de serología positivos (en congénito, desde los 10 meses).") |>
  tab_source_note("Sospechoso: solo congénito; menor de 10 meses sin método directo positivo.") |>
  tab_source_note("⚠️ Congénito: sin fecha de nacimiento, la edad se aproxima con la fecha de apertura.")

tabla_final_clas_ch


# 6.2 Sífilis ------------------------------------------------------------------

conteo_clas_sf_cg <- clas_sf_cg |>
  count(clasificacion, name = "n_cg") |>
  mutate(pct_cg = n_cg / sum(n_cg))

conteo_clas_sf_emb <- clas_sf_emb |>
  count(clasificacion, name = "n_emb") |>
  mutate(pct_emb = n_emb / sum(n_emb))

orden_clas_sf <- c("Confirmado", "Probable", "Sin pruebas reactivas",
                   "Sin laboratorio", "A revisar")

tabla_clas_sf <- full_join(conteo_clas_sf_cg, conteo_clas_sf_emb, by = "clasificacion") |>
  mutate(across(c(n_cg, pct_cg, n_emb, pct_emb), ~ replace_na(.x, 0))) |>
  arrange(match(clasificacion, orden_clas_sf))

tabla_clas_sf <- tabla_clas_sf |>
  bind_rows(tabla_clas_sf |>
              summarise(clasificacion = "Total",
                        across(c(n_cg, pct_cg, n_emb, pct_emb), sum)))

tabla_final_clas_sf <- tabla_clas_sf |>
  gt() |>
  tab_header(title    = "Clasificación final de los casos de sífilis",
             subtitle = "Casos notificados (una fila por id_evento_caso)") |>
  tab_spanner(label = "Sífilis congénita",      columns = c(n_cg, pct_cg)) |>
  tab_spanner(label = "Sífilis en embarazadas", columns = c(n_emb, pct_emb)) |>
  cols_label(clasificacion = "Clasificación",
             n_cg = "Casos", pct_cg = "%", n_emb = "Casos", pct_emb = "%") |>
  fmt_percent(columns = c(pct_cg, pct_emb), decimals = 1) |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = clasificacion == "Total")) |>
  tab_source_note("Confirmado: prueba treponémica y no treponémica reactivas. Probable: solo un tipo reactivo.") |>
  tab_source_note("⚠️ Sífilis congénita: criterio provisorio, igual al de embarazadas.")

tabla_final_clas_sf


# 6.3 VIH ----------------------------------------------------------------------

conteo_clas_vih_cg <- clas_vih_cg |>
  count(clasificacion, name = "n_cg") |>
  mutate(pct_cg = n_cg / sum(n_cg))

conteo_clas_vih_emb <- clas_vih_emb |>
  count(clasificacion, name = "n_emb") |>
  mutate(pct_emb = n_emb / sum(n_emb))

orden_clas_vih <- c("Positivo", "Indeterminado", "Negativo",
                    "Sin resultado", "Sin laboratorio")

tabla_clas_vih <- full_join(conteo_clas_vih_cg, conteo_clas_vih_emb, by = "clasificacion") |>
  mutate(across(c(n_cg, pct_cg, n_emb, pct_emb), ~ replace_na(.x, 0))) |>
  arrange(match(clasificacion, orden_clas_vih))

tabla_clas_vih <- tabla_clas_vih |>
  bind_rows(tabla_clas_vih |>
              summarise(clasificacion = "Total",
                        across(c(n_cg, pct_cg, n_emb, pct_emb), sum)))

tabla_final_clas_vih <- tabla_clas_vih |>
  gt() |>
  tab_header(title    = "Clasificación final de los casos de VIH",
             subtitle = "Casos notificados (una fila por id_evento_caso)") |>
  tab_spanner(label = "VIH congénito",      columns = c(n_cg, pct_cg)) |>
  tab_spanner(label = "VIH en embarazadas", columns = c(n_emb, pct_emb)) |>
  cols_label(clasificacion = "Clasificación",
             n_cg = "Casos", pct_cg = "%", n_emb = "Casos", pct_emb = "%") |>
  fmt_percent(columns = c(pct_cg, pct_emb), decimals = 1) |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = clasificacion == "Total")) |>
  tab_source_note("Positivo: al menos un resultado positivo en cualquier técnica. Sin laboratorio: va a clasificación manual.") |>
  tab_source_note("⚠️ Criterio simplificado: no distingue tamizaje de confirmación ni la edad del niño.")

tabla_final_clas_vih



# 7. Indicadores --------------------------------------------------------------

# Parámetros ✏️
anio_analisis      <- 2025
provincia_analisis <- "Mendoza"
nacidos_vivos_2025 <- 10256        # nacidos vivos del año (estadísticas vitales)

categorias_ch_emb  <- c("Confirmado")               # serología reactiva (Chagas)
categorias_sf_emb  <- c("Confirmado", "Probable")   # sífilis detectada


# 7.1 VIH ----------------------------------------------------------------------

# Tasa de transmisión maternoinfantil (TMI)
#   Num: nuevas infecciones por VIH por TMI en el año
#   Den: nacidos de mujeres con VIH con diagnóstico cerrado
tmi_vih <- clas_vih_cg |>
  mutate(anio = year(fecha_ref)) |>
  filter(anio == anio_analisis,
         clasificacion %in% c("Positivo", "Negativo")) |>   # diagnóstico cerrado
  summarise(numerador   = sum(clasificacion == "Positivo"),
            denominador = n(),
            tmi         = numerador / denominador * 100)

tmi_vih


# Realización de la prueba del VIH en la APN en embarazadas
#   Num: embarazadas con prueba del VIH realizada
#   Den: embarazadas que dieron a luz en el año (nacidos vivos)
# ⚠️ La base solo tiene casos notificados: el numerador no incluye a todas las testeadas
cobertura_vih <- clas_vih_emb |>
  mutate(anio = year(fecha_ref)) |>
  filter(anio == anio_analisis) |>
  summarise(numerador   = sum(n_pruebas > 0),
            denominador = nacidos_vivos_2025,
            cobertura   = numerador / denominador * 100)

cobertura_vih


# Prevalencia materna del VIH (provincial)
#   Num: embarazadas con VIH detectadas
#   Den: embarazadas con prueba del VIH realizada
# ⚠️ La base solo tiene casos notificados: falta el denominador de otra fuente
prevalencia_vih <- clas_vih_emb |>
  mutate(anio = year(fecha_ref)) |>
  filter(anio == anio_analisis,
         n_pruebas > 0) |>
  summarise(numerador   = sum(clasificacion == "Positivo"),
            denominador = n(),
            prevalencia = numerador / denominador * 100)

prevalencia_vih


# 7.2 Sífilis ------------------------------------------------------------------

# Prevalencia materna de la sífilis (por departamento)
#   Num: embarazadas con sífilis detectadas
#   Den: embarazadas con prueba de sífilis realizada
# ⚠️ La base solo tiene casos notificados: falta el denominador de otra fuente
prevalencia_sf_depto <- clas_sf_emb |>
  mutate(anio = year(fecha_ref)) |>
  filter(anio == anio_analisis,
         n_pruebas > 0,
         provincia_residencia == provincia_analisis) |>
  group_by(departamento_residencia) |>
  summarise(numerador   = sum(clasificacion %in% categorias_sf_emb),
            denominador = n(),
            prevalencia = numerador / denominador * 100)

prevalencia_sf_depto


# 7.3 Chagas -------------------------------------------------------------------

# Prevalencia materna de infección por T. cruzi (por departamento)
#   Num: embarazadas con serología reactiva
#   Den: embarazadas con serología realizada
prevalencia_ch_depto <- clas_ch_emb |>
  mutate(anio = year(fecha_ref)) |>
  filter(anio == anio_analisis,
         !is.na(sero1) | !is.na(sero2) | !is.na(sero3)) |>   # con alguna serología
  group_by(departamento_residencia) |>
  summarise(numerador   = sum(clasificacion %in% categorias_ch_emb),
            denominador = n(),
            prevalencia = numerador / denominador * 100)

prevalencia_ch_depto


# Tasa de Chagas congénito — transmisión vertical (por departamento)
#   Num: casos de Chagas congénito confirmados
#   Den: nacidos vivos de madres T. cruzi+ (niños notificados)
tasa_ch_cg_depto <- clas_ch_cg |>
  mutate(anio = year(fecha_ref)) |>
  filter(anio == anio_analisis) |>
  group_by(departamento_residencia) |>
  summarise(numerador   = sum(clasificacion == "Confirmado"),
            denominador = n(),
            tasa        = numerador / denominador * 100)

tasa_ch_cg_depto