# =========================================================================
# CHAGAS CONGÉNITO Y CHAGAS EN EMBARAZADAS — ANÁLISIS
# Este es el script que se corre, de arriba hacia abajo.
# =========================================================================
#


# -------------------------------------------------------------------------
# 0. Librerías y archivos propios ------------------------------------------
# -------------------------------------------------------------------------

pacman::p_load(
  rio,          # importar datos
  here,         # rutas relativas al proyecto
  tidyverse,    # manejo de datos (dplyr, tidyr, stringr...) y gráficos
  lubridate,    # fechas
  skimr,        # resumen completo de una base
  janitor,      # limpiar nombres de columnas
  naniar,       # visualizar datos faltantes
  gt            # tablas con formato
)

# source() corre un archivo .R entero. Estos tres solo DEFINEN cosas
# (diccionarios y funciones): después de correrlos aparecen en el
# Environment, pero ningún dato cambió todavía.
source(here("configuracion_inicial", "configuracion.R"))  
source(here("funciones", "funcion_multiregistro.R"))   
source(here("funciones", "funciones_clasificacion.R")) 


# -------------------------------------------------------------------------
# 1. Importación -----------------------------------------------------------
# -------------------------------------------------------------------------

import_list(list.files(here("data"), full.names = TRUE), na.strings = c("", "NA")) |>
  list2env(envir = .GlobalEnv)



# -------------------------------------------------------------------------
# 2. Exploración inicial ---------------------------------------------------
# -------------------------------------------------------------------------

glimpse(ChCongenito_curso)
glimpse(ChEmbarazadas_curso)

skim(ChCongenito_curso)
skim(ChEmbarazadas_curso)

gg_miss_var(ChCongenito_curso)
gg_miss_var(ChEmbarazadas_curso)



# -------------------------------------------------------------------------
# 3. Limpieza --------------------------------------------------------------
# -------------------------------------------------------------------------

limpiar_base <- function(base) {
  
  # Palabras rotas al importar: izquierda como aparece, derecha como queda
  arreglos_tildes <- c("d¿as" = "días",
                       "a¿os" = "años")
  
  base |>
    clean_names() |>                                                       # 1. nombres
    mutate(across(starts_with("fecha") & where(is.character), dmy)) |>     # 2. fechas
    mutate(grupo_etario_diagnostico =                                      # 3. tildes
             str_replace_all(grupo_etario_diagnostico, arreglos_tildes))
}

ChCongenito_curso   <- limpiar_base(ChCongenito_curso)
ChEmbarazadas_curso <- limpiar_base(ChEmbarazadas_curso)
SifilisCongenito_curso <-  limpiar_base(SifilisCongenito_curso)
SifilisEmbarazadas_curso <- limpiar_base(SifilisEmbarazadas_curso)
VIHEmbarazadas_curso <-  limpiar_base(VIHEmbarazadas_curso)
VIHCongenito_curso <-  limpiar_base(VIHCongenito_curso)

# -------------------------------------------------------------------------
# 5. De multirregistro a una fila por caso ---------------------------------
# -------------------------------------------------------------------------
# La función (R/funcion_multirregistro.R) prepara la base y la reordena:
# saca duplicados, nombra las pruebas con el diccionario, arma
# resultado_simple y devuelve una fila por caso. Todo lo que recibe está en
# la config. Si hay algo para revisar, lo avisa en la consola.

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

SifilisEmbarazadas_caso <- reordenar_por_caso(SifilisEmbarazadas_curso,
                                              cols_caso          = cols_caso_sf_emb,
                                              col_prueba         = col_prueba_sf,
                                              diccionario_prueba = tipo_por_tecnica_sf,
                                              patrones_resultado = patrones_resultado_sf,
                                              cols_resultado     = cols_resultado_sf,
                                              col_fecha_ref      = col_fecha_ref_sf,
                                              cols_muestra       = cols_muestra_sf)

SifilisCongenito_caso <- reordenar_por_caso(SifilisCongenito_curso,
                                            cols_caso          = cols_caso_sf_cg,
                                            col_prueba         = col_prueba_sf,
                                            diccionario_prueba = tipo_por_tecnica_sf,
                                            patrones_resultado = patrones_resultado_sf,
                                            cols_resultado     = cols_resultado_sf,
                                            col_fecha_ref      = col_fecha_ref_sf,
                                            cols_muestra       = cols_muestra_sf)

VIHEmbarazadas_caso <- reordenar_por_caso(VIHEmbarazadas_curso,
                                          cols_caso          = cols_caso_vih_emb,
                                          col_prueba         = col_prueba_vih,
                                          diccionario_prueba = tecnicas_vih,
                                          patrones_resultado = patrones_resultado_vih,
                                          cols_resultado     = cols_resultado_vih,
                                          col_fecha_ref      = col_fecha_ref_vih,
                                          cols_muestra       = cols_muestra_vih)

VIHCongenito_caso <- reordenar_por_caso(VIHCongenito_curso,
                                        cols_caso          = cols_caso_vih_cg,
                                        col_prueba         = col_prueba_vih,
                                        diccionario_prueba = tecnicas_vih,
                                        patrones_resultado = patrones_resultado_vih,
                                        cols_resultado     = cols_resultado_vih,
                                        col_fecha_ref      = col_fecha_ref_vih,
                                        cols_muestra       = cols_muestra_vih)

# -------------------------------------------------------------------------
# 6. Clasificación ---------------------------------------------------------
# -------------------------------------------------------------------------
# Las reglas están en R/funciones_clasificacion.R (clasificar_ch_cg() y clasificar_ch_emb()).
# El resultado va a una tabla NUEVA: la tabla por caso no se toca.

clas_ch_cg <- clasificar_ch_cg(ChCongenito_caso,
                               grupos             = grupos_ch,
                               estadio_confirmado = estadio_confirmado_ch,
                               estadio_descartado = estadio_descartado_ch,
                               meses_corte        = meses_corte_ch,
                               col_nacimiento     = col_fecha_nacimiento_ch,
                               cols_salida = cols_salida_ch)

clas_ch_emb <- clasificar_ch_emb(ChEmbarazadas_caso, 
                                 grupos = grupos_ch,
                                 cols_salida = cols_salida_ch)



 #  SIFILIS-----------------------------

clas_sf_cg  <- clasificar_sf(SifilisCongenito_caso,
                             tipos = tipos_sf,
                             cols_salida = cols_salida_sf)

clas_sf_emb <- clasificar_sf(SifilisEmbarazadas_caso,
                             tipos = tipos_sf,
                             cols_salida = cols_salida_sf)



#  VIH-----------------------------


clas_vih_cg  <- clasificar_vih(VIHCongenito_caso, 
                               cols_salida = cols_salida_vih)

clas_vih_emb <- clasificar_vih(VIHEmbarazadas_caso,
                               cols_salida = cols_salida_vih)


# -------------------------------------------------------------------------
# 7. Tabla final  CHAGAS-----------------------------------------------------------
# -------------------------------------------------------------------------

# 7.1 Conteo de casos por clasificación -------------------------------------
# Cada base con sus columnas (n_cg / pct_cg y n_emb / pct_emb) para después
# ponerlas lado a lado.
conteo_clas_ch_cg <- clas_ch_cg |>
  count(clasificacion, name = "n_cg") |>
  mutate(pct_cg = n_cg / sum(n_cg))

conteo_clas_ch_emb <- clas_ch_emb |>
  count(clasificacion, name = "n_emb") |>
  mutate(pct_emb = n_emb / sum(n_emb))


# 7.2 Las dos bases lado a lado ------------------------------------------------
# Orden en que se muestran las categorías. Si agregás una en la
# clasificación, sumala acá.
orden_clas_ch <- c("Confirmado", "Sospechoso", "Descartado",
                   "Sin laboratorio", "A revisar")

# full_join() conserva todas las categorías aunque estén en una sola base
# (ahí queda NA, que pasamos a 0). arrange(match()) ordena según orden_clas_ch.
tabla_clas_ch <- full_join(conteo_clas_ch_cg, conteo_clas_ch_emb, by = "clasificacion") |>
  mutate(across(c(n_cg, pct_cg, n_emb, pct_emb), ~ replace_na(.x, 0))) |>
  arrange(match(clasificacion, orden_clas_ch))

# Fila de total
tabla_clas_ch <- tabla_clas_ch |>
  bind_rows(tabla_clas_ch |>
              summarise(clasificacion = "Total",
                        across(c(n_cg, pct_cg, n_emb, pct_emb), sum)))

tabla_clas_ch


# 7.3 Con formato gt -------------------------------------------------------------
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



# -------------------------------------------------------------------------
# 7. Tabla final  SIFILIS-----------------------------------------------------------
# -------------------------------------------------------------------------

# 7.1 Conteo de casos por clasificación -------------------------------------
conteo_clas_sf_cg <- clas_sf_cg |>
  count(clasificacion, name = "n_cg") |>
  mutate(pct_cg = n_cg / sum(n_cg))

conteo_clas_sf_emb <- clas_sf_emb |>
  count(clasificacion, name = "n_emb") |>
  mutate(pct_emb = n_emb / sum(n_emb))


# 7.2 Las dos bases lado a lado ------------------------------------------------
orden_clas_sf <- c("Confirmado", "Probable", "Sin pruebas reactivas",
                   "Sin laboratorio", "A revisar")

tabla_clas_sf <- full_join(conteo_clas_sf_cg, conteo_clas_sf_emb, by = "clasificacion") |>
  mutate(across(c(n_cg, pct_cg, n_emb, pct_emb), ~ replace_na(.x, 0))) |>
  arrange(match(clasificacion, orden_clas_sf))

# Fila de total
tabla_clas_sf <- tabla_clas_sf |>
  bind_rows(tabla_clas_sf |>
              summarise(clasificacion = "Total",
                        across(c(n_cg, pct_cg, n_emb, pct_emb), sum)))

tabla_clas_sf


# 7.3 Con formato gt -------------------------------------------------------------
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



# -------------------------------------------------------------------------
# 7. Tabla final VIH-----------------------------------------------------------
# -------------------------------------------------------------------------

# 7.1 Conteo de casos por clasificación -------------------------------------
conteo_clas_vih_cg <- clas_vih_cg |>
  count(clasificacion, name = "n_cg") |>
  mutate(pct_cg = n_cg / sum(n_cg))

conteo_clas_vih_emb <- clas_vih_emb |>
  count(clasificacion, name = "n_emb") |>
  mutate(pct_emb = n_emb / sum(n_emb))


# 7.2 Las dos bases lado a lado ------------------------------------------------
orden_clas_vih <- c("Positivo", "Indeterminado", "Negativo",
                    "Sin resultado", "Sin laboratorio")

tabla_clas_vih <- full_join(conteo_clas_vih_cg, conteo_clas_vih_emb, by = "clasificacion") |>
  mutate(across(c(n_cg, pct_cg, n_emb, pct_emb), ~ replace_na(.x, 0))) |>
  arrange(match(clasificacion, orden_clas_vih))

# Fila de total
tabla_clas_vih <- tabla_clas_vih |>
  bind_rows(tabla_clas_vih |>
              summarise(clasificacion = "Total",
                        across(c(n_cg, pct_cg, n_emb, pct_emb), sum)))

tabla_clas_vih


# 7.3 Con formato gt -------------------------------------------------------------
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



##############################################
# INDICADORES VIH
##############################################


# Tasa de transmisión maternoinfantil (TMI) del VIH
# N.° anual de nuevas infecciones por VIH por TMI
# N.° anual de nacidos de mujeres con VIH con diagnóstico epidemiológico cerrado


anio_analisis <- 2025

tmi_vih <- clas_vih_cg |> 
  mutate(anio = year(fecha_ref)) |> 
  filter(anio == anio_analisis,
         clasificacion %in% c("Positivos", "Negativos")) |> 
  summarise(
    numerador = sum(clasificacion == "Positivo"),
    denominador = n(),
    tmi = numerador / denominador * 100)














