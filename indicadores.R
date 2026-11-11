# =========================================================================
# INDICADORES — VIH, SÍFILIS Y CHAGAS
# Se corre después de la clasificación de casos.
# Lo único que se edita es el bloque PARÁMETROS. Cada evento está
# completo en su sección: casos del año, indicadores y tablas.
# =========================================================================

pacman::p_load(rio, here, tidyverse, lubridate, skimr, janitor, naniar, gt, readxl)

source(here("configuracion_inicial", "configuracion.R"))   # diccionarios y columnas
source(here("funciones", "funcion_multiregistro.R"))       # reordenar_por_caso()
source(here("funciones", "funciones_clasificacion.R"))     # clasificar_...()
source(here("procesamiento_general.R"))     



# =========================================================================
# PARÁMETROS 
# =========================================================================

# Año y provincia del análisis --------------------------------------------
anio_analisis      <- 2025
provincia_analisis <- "Mendoza"


# Nacidos vivos por departamento (columna Total: todos los lugares de atención)
#  Archivo, hoja y rango: el rango tiene que ser el del año de análisis
#    (no cambia solo con anio_analisis).
# Se sacan las filas que no son departamentos (ignorado, otras provincias,
# otros países y el total).
nv_depto <- read_excel(
  here("data", "Estadistica Na_vivo institucionalizados-2023-2025.xlsx"),
  sheet = "Análisis completo",
  range = "A119:G141"
) |>
  select(departamento_residencia = `Residencia de la madre`,
         nacidos_vivos           = Total) |>
  filter(!departamento_residencia %in% c("Mendoza (depto. ignorado)",
                                         "Otras provincias",
                                         "Otros países",
                                         "Total"))


# VIH ----------------------------------------------------------------------
# Clasificación manual que confirma un caso en embarazadas
positivos_manual_vih <- c("Caso confirmado de VIH")

# Sífilis ------------------------------------------------------------------
# Clasificaciones que cuentan como sífilis detectada en embarazadas
categorias_sf_emb <- c("Confirmado", "Probable")

# Clasificaciones manuales que confirman un caso (congénito y embarazadas)
confirmados_manual_sf <- c(
  "Caso confirmado por criterio epidemiológico",
  "Caso confirmado por criterio clínico",
  "Caso de Sífilis congénita confirmada por laboratorio"
)


# Chagas -------------------------------------------------------------------
# Clasificaciones que cuentan como serología reactiva en embarazadas
categorias_ch_emb <- c("Confirmado")





# =========================================================================
# 1. VIH
# =========================================================================

# 1.0 Casos del año y la provincia -------------------------------------------
vih_cg <- clas_vih_cg |> filter(year(fecha_ref) == anio_analisis,
                                provincia_residencia == provincia_analisis,
                                !clasificacion_manual_del_caso %in% "Caso invalidado por epidemiología")
vih_emb <- clas_vih_emb |> filter(year(fecha_ref) == anio_analisis,
                                  provincia_residencia == provincia_analisis)


# 1.1 Tasa de transmisión maternoinfantil (TMI) — provincial -----------------
#   Num: nuevas infecciones por VIH por TMI en el año
#   Den: nacidos de mujeres con VIH con diagnóstico cerrado
tmi_vih <- vih_cg |>
  filter(clasificacion %in% c("Positivo", "Negativo")) |>   # diagnóstico cerrado
  summarise(casos                  = sum(clasificacion == "Positivo"),
            nacidos_madre_positiva = n(),
            tmi_pct                = round(casos / nacidos_madre_positiva * 100, 1))

tabla_1_vih <- tmi_vih |>
  gt(locale = "es") |>
  tab_header(title    = "Tasa de transmisión maternoinfantil del VIH",
             subtitle = paste(provincia_analisis, anio_analisis)) |>
  cols_label(casos                  = "Niños con VIH",
             nacidos_madre_positiva = "Nacidos de madres con VIH",
             tmi_pct                = "TMI (%)") |>
  fmt_number(columns = tmi_pct, decimals = 1) |>
  tab_source_note("Solo niños con diagnóstico cerrado (positivo o negativo).")

tabla_1_vih

# 1.2 Realización de la prueba del VIH en la APN — provincial ----------------
#   Num: embarazadas con prueba del VIH realizada
#   Den: nacidos vivos de la provincia (suma de nv_depto)
# ⚠️ La base solo tiene casos notificados: el numerador no incluye a todas las testeadas
cobertura_vih <- vih_emb |>
  summarise(testeadas     = sum(n_pruebas > 0),
            nacidos_vivos = sum(nv_depto$nacidos_vivos),
            cobertura_pct = round(testeadas / nacidos_vivos * 100, 1))


tabla_2_vih <- cobertura_vih |>
  gt(locale = "es") |>
  tab_header(title    = "Realización de la prueba del VIH en embarazadas",
             subtitle = paste(provincia_analisis, anio_analisis)) |>
  cols_label(testeadas     = "Embarazadas con prueba",
             nacidos_vivos = "Nacidos vivos",
             cobertura_pct = "Cobertura (%)") |>
  fmt_integer(columns = nacidos_vivos) |>
  fmt_number(columns = cobertura_pct, decimals = 1) |>
  tab_source_note("Denominador aproximado: nacidos vivos en lugar de embarazadas en APN.")

tabla_2_vih


# 1.3 Prevalencia materna del VIH — provincial -------------------------------
#   Num: embarazadas con VIH detectadas (por laboratorio o clasificación manual)
#   Den: embarazadas con prueba del VIH realizada / son nacidos vivos
# ⚠️ La base solo tiene casos notificados: falta el denominador de otra fuente

prevalencia_vih <- vih_emb |>
  summarise(
    casos           = sum(
      clasificacion %in% "Positivo" |
        clasificacion_manual_del_caso %in% positivos_manual_vih
    ),
    nacidos_vivos   = sum(nv_depto$nacidos_vivos),
    prevalencia_pct = round(casos / nacidos_vivos * 100, 2)
  )

tabla_3_vih <- prevalencia_vih |>
  gt(locale = "es") |>
  tab_header(title    = "Prevalencia materna del VIH",
             subtitle = paste(provincia_analisis, anio_analisis)) |>
  cols_label(casos           = "Embarazadas con VIH",
             nacidos_vivos   = "Nacidos vivos",
             prevalencia_pct = "Prevalencia (%)") |>
  fmt_integer(columns = nacidos_vivos) |>
  fmt_number(columns = prevalencia_pct, decimals = 2) |>
  tab_source_note(
    "Caso: positivo por laboratorio o por clasificación manual. Denominador aproximado: nacidos vivos en lugar de embarazadas con prueba."
  )

tabla_3_vih

# =========================================================================
# 2. SÍFILIS
# =========================================================================

# 2.0 Casos del año y la provincia -------------------------------------------
# Los probables y los "sin pruebas reactivas" pasan a confirmados si la
# clasificación manual del caso los confirma.

sf_cg <- clas_sf_cg |>
  filter(year(fecha_ref) == anio_analisis,
         provincia_residencia == provincia_analisis) |>
  mutate(clasificacion_final = case_when(
    clasificacion %in% c("Probable", "Sin pruebas reactivas") &
      clasificacion_manual_del_caso %in% confirmados_manual_sf ~ "Confirmado",
    .default = clasificacion
  ))

sf_emb <- clas_sf_emb |>
  filter(year(fecha_ref) == anio_analisis,
         provincia_residencia == provincia_analisis) |>
  mutate(clasificacion_final = case_when(
    clasificacion %in% c("Probable", "Sin pruebas reactivas") &
      clasificacion_manual_del_caso %in% confirmados_manual_sf ~ "Confirmado",
    .default = clasificacion
  ))


# 2.1 Tasa de sífilis congénita (por departamento) ---------------------------
#   Num: casos de sífilis congénita, incluidos los mortinatos asociados
#   Den: nacidos vivos
#   Unidad: por 1.000 nacidos vivos
casos_sf_cg_depto <- sf_cg |>
  group_by(departamento_residencia) |>
  summarise(casos = sum(clasificacion_final %in% "Confirmado"))

tasa_sf <- nv_depto |>
  left_join(casos_sf_cg_depto, by = "departamento_residencia") |>
  mutate(casos      = replace_na(casos, 0),
         tasa_x1000 = round(casos / nacidos_vivos * 1000, 2)) |>
  select(departamento_residencia, casos, nacidos_vivos, tasa_x1000)

# Fila de total provincial: la tasa se recalcula con los totales
tasa_sf <- tasa_sf |>
  bind_rows(tasa_sf |>
              summarise(departamento_residencia = "Total provincial",
                        casos         = sum(casos),
                        nacidos_vivos = sum(nacidos_vivos),
                        tasa_x1000    = round(casos / nacidos_vivos * 1000, 2)))

tabla_1_sf <- tasa_sf |>
  gt(locale = "es") |>
  tab_header(title    = "Tasa de sífilis congénita por departamento",
             subtitle = paste(provincia_analisis, anio_analisis)) |>
  cols_label(departamento_residencia = "Departamento",
             casos                   = "Casos",
             nacidos_vivos           = "Nacidos vivos",
             tasa_x1000              = "Tasa (por 1.000 NV)") |>
  fmt_integer(columns = nacidos_vivos) |>
  fmt_number(columns = tasa_x1000, decimals = 2) |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = departamento_residencia == "Total provincial"))

tabla_1_sf



# 2.2 Realización de la prueba de sífilis en la APN (por departamento) -------
#   Num: embarazadas con prueba de sífilis realizada
#   Den: nacidos vivos
# ⚠️ La base solo tiene casos notificados: el numerador no incluye a todas las testeadas

testeadas_sf_depto <- sf_emb |>
  group_by(departamento_residencia) |>
  summarise(testeadas = sum(n_pruebas > 0))

cobertura_prueba_sf_depto <- nv_depto |>
  left_join(testeadas_sf_depto, by = "departamento_residencia") |>
  mutate(testeadas     = replace_na(testeadas, 0),
         cobertura_pct = round(testeadas / nacidos_vivos * 100, 1)) |>
  select(departamento_residencia, testeadas, nacidos_vivos, cobertura_pct)

# Fila de total provincial: la cobertura se recalcula con los totales
cobertura_prueba_sf_depto <- cobertura_prueba_sf_depto |>
  bind_rows(cobertura_prueba_sf_depto |>
              summarise(departamento_residencia = "Total provincial",
                        testeadas     = sum(testeadas),
                        nacidos_vivos = sum(nacidos_vivos),
                        cobertura_pct = round(testeadas / nacidos_vivos * 100, 1)))

tabla_2_sf <- cobertura_prueba_sf_depto |>
  gt(locale = "es") |>
  tab_header(title    = "Realización de la prueba de sífilis en embarazadas por departamento",
             subtitle = paste(provincia_analisis, anio_analisis)) |>
  cols_label(departamento_residencia = "Departamento",
             testeadas               = "Embarazadas con prueba",
             nacidos_vivos           = "Nacidos vivos",
             cobertura_pct           = "Cobertura (%)") |>
  fmt_integer(columns = nacidos_vivos) |>
  fmt_number(columns = cobertura_pct, decimals = 1) |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = departamento_residencia == "Total provincial")) |>
  tab_source_note("Denominador aproximado: nacidos vivos en lugar de embarazadas en APN.")

tabla_2_sf

# 2.3 Prevalencia materna de la sífilis (por departamento) -------------------
#   Num: embarazadas con sífilis detectada (por laboratorio o clasificación manual)
#   Den: nacidos vivos
# ⚠️ Denominador aproximado: el indicador pide embarazadas con prueba realizada
casos_sf_emb_depto <- sf_emb |>
  group_by(departamento_residencia) |>
  summarise(casos = sum(clasificacion_final %in% categorias_sf_emb))

prevalencia_sf_depto <- nv_depto |>
  left_join(casos_sf_emb_depto, by = "departamento_residencia") |>
  mutate(casos           = replace_na(casos, 0),
         prevalencia_pct = round(casos / nacidos_vivos * 100, 2)) |>
  select(departamento_residencia, casos, nacidos_vivos, prevalencia_pct)

# Fila de total provincial: la prevalencia se recalcula con los totales
prevalencia_sf_depto <- prevalencia_sf_depto |>
  bind_rows(prevalencia_sf_depto |>
              summarise(departamento_residencia = "Total provincial",
                        casos           = sum(casos),
                        nacidos_vivos   = sum(nacidos_vivos),
                        prevalencia_pct = round(casos / nacidos_vivos * 100, 2)))

tabla_3_sf <- prevalencia_sf_depto |>
  gt(locale = "es") |>
  tab_header(title    = "Prevalencia materna de la sífilis por departamento",
             subtitle = paste(provincia_analisis, anio_analisis)) |>
  cols_label(departamento_residencia = "Departamento",
             casos                   = "Embarazadas con sífilis",
             nacidos_vivos           = "Nacidos vivos",
             prevalencia_pct         = "Prevalencia (%)") |>
  fmt_integer(columns = nacidos_vivos) |>
  fmt_number(columns = prevalencia_pct, decimals = 2) |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = departamento_residencia == "Total provincial")) |>
  tab_source_note("Denominador aproximado: nacidos vivos en lugar de embarazadas con prueba.")

tabla_3_sf



# =========================================================================
# 3. CHAGAS
# =========================================================================

# 3.0 Casos del año ----------------------------------------------------------
# ⚠️ Sin filtro por provincia: las tablas de Chagas no tienen
#    provincia_residencia. 
ch_cg  <- clas_ch_cg  |> filter(year(fecha_ref) == anio_analisis)
ch_emb <- clas_ch_emb |> filter(year(fecha_ref) == anio_analisis)


# 3.1 Cobertura de tamizaje de Chagas en embarazadas (por departamento) ------
#   Num: embarazadas con serología para T. cruzi realizada
#   Den: nacidos vivos

# ⚠️ Denominador aproximado: el indicador pide embarazadas en APN
testeadas_ch_depto <- ch_emb |>
  group_by(departamento_residencia) |>
  summarise(testeadas = sum(!is.na(sero1) | !is.na(sero2) | !is.na(sero3)))

cobertura_ch_depto <- nv_depto |>
  left_join(testeadas_ch_depto, by = "departamento_residencia") |>
  mutate(testeadas     = replace_na(testeadas, 0),
         cobertura_pct = round(testeadas / nacidos_vivos * 100, 1)) |>
  select(departamento_residencia, testeadas, nacidos_vivos, cobertura_pct)

# Fila de total provincial: la cobertura se recalcula con los totales
cobertura_ch_depto <- cobertura_ch_depto |>
  bind_rows(cobertura_ch_depto |>
              summarise(departamento_residencia = "Total provincial",
                        testeadas     = sum(testeadas),
                        nacidos_vivos = sum(nacidos_vivos),
                        cobertura_pct = round(testeadas / nacidos_vivos * 100, 1)))

tabla_1_ch <- cobertura_ch_depto |>
  gt(locale = "es") |>
  tab_header(title    = "Cobertura de tamizaje de Chagas en embarazadas por departamento",
             subtitle = paste(provincia_analisis, anio_analisis)) |>
  cols_label(departamento_residencia = "Departamento",
             testeadas               = "Embarazadas con serología",
             nacidos_vivos           = "Nacidos vivos",
             cobertura_pct           = "Cobertura (%)") |>
  fmt_integer(columns = nacidos_vivos) |>
  fmt_number(columns = cobertura_pct, decimals = 1) |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = departamento_residencia == "Total provincial")) |>
  tab_source_note("Denominador aproximado: nacidos vivos en lugar de embarazadas en APN.")

tabla_1_ch


# 3.2 Prevalencia materna de infección por T. cruzi (por departamento) -------
#   Num: embarazadas con serología reactiva
#   Den: nacidos vivos
# ⚠️ Denominador aproximado: el indicador pide embarazadas con serología realizada

casos_ch_emb_depto <- ch_emb |>
  group_by(departamento_residencia) |>
  summarise(casos = sum(clasificacion %in% categorias_ch_emb))

prevalencia_ch_depto <- nv_depto |>
  left_join(casos_ch_emb_depto, by = "departamento_residencia") |>
  mutate(casos           = replace_na(casos, 0),
         prevalencia_pct = round(casos / nacidos_vivos * 100, 2)) |>
  select(departamento_residencia, casos, nacidos_vivos, prevalencia_pct)

# Fila de total provincial: la prevalencia se recalcula con los totales
prevalencia_ch_depto <- prevalencia_ch_depto |>
  bind_rows(prevalencia_ch_depto |>
              summarise(departamento_residencia = "Total provincial",
                        casos           = sum(casos),
                        nacidos_vivos   = sum(nacidos_vivos),
                        prevalencia_pct = round(casos / nacidos_vivos * 100, 2)))

tabla_2_ch <- prevalencia_ch_depto |>
  gt(locale = "es") |>
  tab_header(title    = "Prevalencia materna de infección por T. cruzi por departamento",
             subtitle = paste(provincia_analisis, anio_analisis)) |>
  cols_label(departamento_residencia = "Departamento",
             casos                   = "Embarazadas con serología reactiva",
             nacidos_vivos           = "Nacidos vivos",
             prevalencia_pct         = "Prevalencia (%)") |>
  fmt_integer(columns = nacidos_vivos) |>
  fmt_number(columns = prevalencia_pct, decimals = 2) |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = departamento_residencia == "Total provincial")) |>
  tab_source_note("Denominador aproximado: nacidos vivos en lugar de embarazadas con serología.")

tabla_2_ch


# 3.3 Tasa de Chagas congénito — transmisión vertical (por departamento) -----
#   Num: casos de Chagas congénito confirmados
#   Den: nacidos de madres T. cruzi+ con diagnóstico cerrado
#        (confirmados + descartados)

# ⚠️ Los sospechosos (menores de 10 meses sin método directo positivo) y
#    los sin laboratorio quedan afuera: todavía no tienen diagnóstico.

casos_ch_cg_depto <- ch_cg |>
  filter(clasificacion %in% c("Confirmado", "Descartado")) |>   # diagnóstico cerrado
  group_by(departamento_residencia) |>
  summarise(casos                  = sum(clasificacion == "Confirmado"),
            nacidos_madre_positiva = n())

# Si un departamento no tiene niños con diagnóstico cerrado, la tasa queda
# vacía (NA) en lugar de 0/0.
tasa_ch_cg_depto <- nv_depto |>
  select(departamento_residencia) |>
  left_join(casos_ch_cg_depto, by = "departamento_residencia") |>
  mutate(casos                  = replace_na(casos, 0),
         nacidos_madre_positiva = replace_na(nacidos_madre_positiva, 0),
         tasa_pct               = if_else(nacidos_madre_positiva > 0,
                                          round(casos / nacidos_madre_positiva * 100, 1),
                                          NA_real_))

# Fila de total provincial: la tasa se recalcula con los totales
tasa_ch_cg_depto <- tasa_ch_cg_depto |>
  bind_rows(tasa_ch_cg_depto |>
              summarise(departamento_residencia = "Total provincial",
                        casos                  = sum(casos),
                        nacidos_madre_positiva = sum(nacidos_madre_positiva),
                        tasa_pct               = round(casos / nacidos_madre_positiva * 100, 1)))

tabla_3_ch <- tasa_ch_cg_depto |>
  gt(locale = "es") |>
  tab_header(title    = "Tasa de transmisión vertical de Chagas por departamento",
             subtitle = paste(provincia_analisis, anio_analisis)) |>
  cols_label(departamento_residencia = "Departamento",
             casos                   = "Casos confirmados",
             nacidos_madre_positiva  = "Nacidos de madres T. cruzi+",
             tasa_pct                = "Tasa (%)") |>
  fmt_number(columns = tasa_pct, decimals = 1) |>
  sub_missing(missing_text = "—") |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = departamento_residencia == "Total provincial")) |>
  tab_source_note("Solo niños con diagnóstico cerrado (confirmado o descartado). —: sin niños con diagnóstico cerrado.")

tabla_3_ch







