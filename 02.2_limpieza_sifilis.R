# =========================================================================
# SÍFILIS CONGÉNITA Y SÍFILIS EN EMBARAZADAS
# Limpieza, calidad y paso de multirregistro a una fila por id_evento_caso
# =========================================================================
#
# ÍNDICE
#   0. Librerías
#   1. Importación de los datos
#   2. Exploración inicial
#   3. Limpieza (nombres de columnas, fechas, errores de codificación)
#   4. Completitud de las variables (tabla semáforo)
#   5. Preparar la base multirregistro
#   6. PASO 1 - FUNCIÓN: una fila por caso, con las pruebas en columnas
#   7. PASO 1 - Aplicar la función
#   8. PASO 2 - Indicadores treponémicos y no treponémicos
#   9. Unir los dos pasos y verificar
#  10. Clasificación (ejemplo)
#
# LA IDEA
#   - Trabajamos las dos bases EN PARALELO: cada paso se hace primero para
#     congénito y después, con el mismo código, para embarazadas.
#   - Los objetos llevan un sufijo que dice de qué base son:
#       _cg  -> sífilis congénita
#       _emb -> sífilis en embarazadas
#   - Lo que vale para las dos (diccionarios, umbrales, la función) se
#     define UNA sola vez. Si hay que cambiar un criterio, se cambia ahí.
#   - "pruebas_cg" y "pruebas_emb" (sección 5) son las tablas de detalle:
#     una fila por prueba.
#   - Paso 1 (función) las reordena en una fila por caso, con cada prueba en
#     columnas (m1_fecha, m1_VDRL_resultado...). No toma decisiones.
#   - Paso 2 calcula, también por caso, si hubo alguna treponémica o no
#     treponémica reactiva y en qué fecha. Acá están los criterios de análisis.
#   - Al final se unen por id_evento_caso en una sola tabla por base:
#     SifilisCongenito_caso y SifilisEmbarazadas_caso.
#
# VOCABULARIO QUE USAMOS EN ESTE SCRIPT
#   - Caso          : cada id_evento_caso (una notificación de una persona para
#                     un evento). No es lo mismo que "persona" (nro_doc) ni que
#                     "caso confirmado".
#   - Muestra       : el material que se toma al paciente en una fecha.
#   - Técnica       : el método de laboratorio (VDRL, USR, TP-PA, EIA...).
#   - Determinación : lo que mide la técnica.
#   - Prueba        : una técnica aplicada a una muestra, con su resultado.
#                     En la base original, CADA FILA ES UNA PRUEBA.
# =========================================================================



# -------------------------------------------------------------------------
# 0. Librerías -------------------------------------------------------------
# -------------------------------------------------------------------------

pacman::p_load(
  rio,          # importar datos
  here,         # rutas relativas al proyecto
  tidyverse,    # manejo de datos y visualización
  lubridate,    # fechas
  skimr,        # resumen completo de una base
  janitor,      # limpiar nombres, tablas de frecuencia, duplicados
  naniar,       # visualizar datos faltantes
  gt            # tablas con formato
)



# -------------------------------------------------------------------------
# 1. Importación de los datos ----------------------------------------------
# -------------------------------------------------------------------------

# Listamos los archivos de la carpeta "data" cuyo nombre contiene "Sifilis".
#   pattern = "Sifilis" -> solo esos archivos
#   full.names = TRUE   -> con la ruta completa, para poder abrirlos
archivos_sifilis <- list.files(here("data"), pattern = "Sifilis", full.names = TRUE)

# Importamos todos a la vez. Cada archivo queda en el Environment como un
# objeto con el nombre del archivo (sin la extensión):
#   SifilisCongenito_curso y SifilisEmbarazadas_curso
# Precaución: los nombres de archivo no deben tener espacios ni empezar con
# un número, porque se usan como nombres de objeto.
import_list(archivos_sifilis, na.strings = c("", "NA")) |>
  list2env(envir = .GlobalEnv)



# -------------------------------------------------------------------------
# 2. Exploración inicial ---------------------------------------------------
# -------------------------------------------------------------------------

# Cantidad de faltantes por variable
gg_miss_var(SifilisCongenito_curso)
gg_miss_var(SifilisEmbarazadas_curso)

# Resumen completo: tipo de cada variable, faltantes, valores
skim(SifilisCongenito_curso)
skim(SifilisEmbarazadas_curso)



# -------------------------------------------------------------------------
# 3. Limpieza --------------------------------------------------------------
# -------------------------------------------------------------------------

# 3.1 Nombres de columnas -------------------------------------------------

# Los nombres con espacios obligan a escribirlos entre ` `, lo que facilita
# errores. clean_names() los pasa a minúscula, sin tildes y con "_".
# Por ejemplo: "Resultado" -> "resultado", "Determinación" -> "determinacion".

names(SifilisCongenito_curso)

# Diferencia entre IMPRIMIR y GUARDAR:
# esto solo muestra el resultado en la consola, no cambia el objeto...
SifilisCongenito_curso |>
  clean_names() |>
  names()

names(SifilisCongenito_curso)   # ...los nombres siguen igual

# ...para que el cambio quede, hay que asignarlo con <-
SifilisCongenito_curso   <- SifilisCongenito_curso   |> clean_names()
SifilisEmbarazadas_curso <- SifilisEmbarazadas_curso |> clean_names()

names(SifilisCongenito_curso)   # ahora sí cambiaron
names(SifilisEmbarazadas_curso)

# Desde acá, TODOS los nombres van en minúscula y sin tildes.
unique(SifilisCongenito_curso$resultado)
unique(SifilisCongenito_curso$determinacion)
unique(SifilisCongenito_curso$tecnica)

unique(SifilisEmbarazadas_curso$resultado)
unique(SifilisEmbarazadas_curso$determinacion)
unique(SifilisEmbarazadas_curso$tecnica)


# 3.2 Fechas --------------------------------------------------------------

# ¿En qué formato están?
SifilisCongenito_curso |>
  select(starts_with("fecha")) |>
  sapply(class)

SifilisEmbarazadas_curso |>
  select(starts_with("fecha")) |>
  sapply(class)

# Convertimos a fecha solo las que son texto (dd/mm/aaaa).
# where(is.character) evita pasarle dmy() a una columna que ya es fecha,
# porque eso la dejaría toda en NA.
SifilisCongenito_curso <- SifilisCongenito_curso |>
  mutate(across(starts_with("fecha") & where(is.character), dmy))

SifilisEmbarazadas_curso <- SifilisEmbarazadas_curso |>
  mutate(across(starts_with("fecha") & where(is.character), dmy))

# Verificamos que ahora sean de tipo Date
SifilisCongenito_curso |>
  select(starts_with("fecha")) |>
  sapply(class)

SifilisEmbarazadas_curso |>
  select(starts_with("fecha")) |>
  sapply(class)


# 3.3 Errores de codificación de caracteres -------------------------------

# Al importar, algunas letras con tilde quedaron como "¿"
SifilisCongenito_curso <- SifilisCongenito_curso |>
  mutate(grupo_etario_diagnostico = grupo_etario_diagnostico |>
           str_replace_all("d¿as", "días") |>
           str_replace_all("a¿os", "años"))

SifilisEmbarazadas_curso <- SifilisEmbarazadas_curso |>
  mutate(grupo_etario_diagnostico = grupo_etario_diagnostico |>
           str_replace_all("d¿as", "días") |>
           str_replace_all("a¿os", "años"))

# Verificar: no tendría que quedar ningún "¿"
unique(SifilisCongenito_curso$grupo_etario_diagnostico)
unique(SifilisEmbarazadas_curso$grupo_etario_diagnostico)



# -------------------------------------------------------------------------
# 4. Completitud de las variables (tabla semáforo) -------------------------
# -------------------------------------------------------------------------

# OJO: estas bases son multirregistro (varias filas por caso). La completitud
# se calcula sobre FILAS. Para las variables del caso (edad, sexo...) conviene
# calcularla también sobre la tabla de una fila por caso (sección 9), porque
# acá los casos con más pruebas pesan más.

# Umbrales del semáforo (ajustalos a tu criterio). Valen para las dos bases.
umbral_verde    <- 0.95   # >= 95 %  -> verde
umbral_amarillo <- 0.80   # 80-95 %  -> amarillo; < 80 % -> rojo


# 4.1 CONGÉNITO: completitud por variable (NA, "" y espacios cuentan como faltante)
completitud_cg <- map_dfr(names(SifilisCongenito_curso), function(v) {
  x     <- SifilisCongenito_curso[[v]]
  x_chr <- str_trim(as.character(x))
  
  n_total  <- length(x)
  n_na     <- sum(is.na(x))
  n_vacios <- sum(!is.na(x_chr) & x_chr == "")
  n_compl  <- n_total - n_na - n_vacios
  
  tibble(
    variable    = v,
    tipo        = class(x)[1],
    n_total     = n_total,
    n_NA        = n_na,
    n_vacios    = n_vacios,
    n_completos = n_compl,
    pct         = n_compl / n_total
  )
}) |>
  mutate(
    estado = case_when(
      pct >= umbral_verde    ~ "🟢 Completo",
      pct >= umbral_amarillo ~ "🟡 Parcial",
      TRUE                   ~ "🔴 Crítico"
    )
  ) |>
  arrange(pct)   # las variables más incompletas arriba

# 4.2 CONGÉNITO: tabla semáforo
tabla_semaforo_cg <- completitud_cg |>
  gt() |>
  tab_header(
    title    = "Completitud del registro por variable",
    subtitle = paste0("Notificación de Sífilis Congénita (n = ",
                      nrow(SifilisCongenito_curso), " registros)")
  ) |>
  cols_label(
    variable    = "Variable",
    tipo        = "Tipo",
    n_total     = "N total",
    n_NA        = "NA",
    n_vacios    = "Vacíos (\"\")",
    n_completos = "Completos",
    pct         = "% completo",
    estado      = "Estado"
  ) |>
  fmt_percent(columns = pct, decimals = 1) |>
  tab_style(
    style     = list(cell_fill(color = "#C6EFCE"), cell_text(color = "#006100")),
    locations = cells_body(columns = c(pct, estado), rows = pct >= umbral_verde)
  ) |>
  tab_style(
    style     = list(cell_fill(color = "#FFEB9C"), cell_text(color = "#9C5700")),
    locations = cells_body(columns = c(pct, estado),
                           rows = pct >= umbral_amarillo & pct < umbral_verde)
  ) |>
  tab_style(
    style     = list(cell_fill(color = "#FFC7CE"), cell_text(color = "#9C0006")),
    locations = cells_body(columns = c(pct, estado), rows = pct < umbral_amarillo)
  ) |>
  tab_source_note(
    paste0("Criterio: verde ≥ ", umbral_verde * 100, "%, amarillo ≥ ",
           umbral_amarillo * 100, "%, rojo < ", umbral_amarillo * 100,
           "%. Se consideran faltantes NA, celdas vacías y solo espacios.")
  )

tabla_semaforo_cg   # se muestra en el panel Viewer de RStudio


# 4.3 EMBARAZADAS: completitud por variable
# Es el mismo código que en 4.1, cambiando la base y el nombre del resultado.
completitud_emb <- map_dfr(names(SifilisEmbarazadas_curso), function(v) {
  x     <- SifilisEmbarazadas_curso[[v]]
  x_chr <- str_trim(as.character(x))
  
  n_total  <- length(x)
  n_na     <- sum(is.na(x))
  n_vacios <- sum(!is.na(x_chr) & x_chr == "")
  n_compl  <- n_total - n_na - n_vacios
  
  tibble(
    variable    = v,
    tipo        = class(x)[1],
    n_total     = n_total,
    n_NA        = n_na,
    n_vacios    = n_vacios,
    n_completos = n_compl,
    pct         = n_compl / n_total
  )
}) |>
  mutate(
    estado = case_when(
      pct >= umbral_verde    ~ "🟢 Completo",
      pct >= umbral_amarillo ~ "🟡 Parcial",
      TRUE                   ~ "🔴 Crítico"
    )
  ) |>
  arrange(pct)

# 4.4 EMBARAZADAS: tabla semáforo (mismo formato que 4.2)
tabla_semaforo_emb <- completitud_emb |>
  gt() |>
  tab_header(
    title    = "Completitud del registro por variable",
    subtitle = paste0("Notificación de Sífilis en Embarazadas (n = ",
                      nrow(SifilisEmbarazadas_curso), " registros)")
  ) |>
  cols_label(
    variable    = "Variable",
    tipo        = "Tipo",
    n_total     = "N total",
    n_NA        = "NA",
    n_vacios    = "Vacíos (\"\")",
    n_completos = "Completos",
    pct         = "% completo",
    estado      = "Estado"
  ) |>
  fmt_percent(columns = pct, decimals = 1) |>
  tab_style(
    style     = list(cell_fill(color = "#C6EFCE"), cell_text(color = "#006100")),
    locations = cells_body(columns = c(pct, estado), rows = pct >= umbral_verde)
  ) |>
  tab_style(
    style     = list(cell_fill(color = "#FFEB9C"), cell_text(color = "#9C5700")),
    locations = cells_body(columns = c(pct, estado),
                           rows = pct >= umbral_amarillo & pct < umbral_verde)
  ) |>
  tab_style(
    style     = list(cell_fill(color = "#FFC7CE"), cell_text(color = "#9C0006")),
    locations = cells_body(columns = c(pct, estado), rows = pct < umbral_amarillo)
  ) |>
  tab_source_note(
    paste0("Criterio: verde ≥ ", umbral_verde * 100, "%, amarillo ≥ ",
           umbral_amarillo * 100, "%, rojo < ", umbral_amarillo * 100,
           "%. Se consideran faltantes NA, celdas vacías y solo espacios.")
  )

tabla_semaforo_emb


# 4.5 Exportar (opcional)
# gtsave(tabla_semaforo_cg,  "semaforo_completitud_sifilis_cg.html")
# gtsave(tabla_semaforo_emb, "semaforo_completitud_sifilis_emb.html")
# gtsave(tabla_semaforo_cg,  "semaforo_completitud_sifilis_cg.png")   # requiere webshot2
# writexl::write_xlsx(list(congenito = completitud_cg, embarazadas = completitud_emb),
#                     "completitud_sifilis.xlsx")                     # una hoja por base



# -------------------------------------------------------------------------
# 5. Preparar la base multirregistro ---------------------------------------
# -------------------------------------------------------------------------

# ¿Por qué "multirregistro"?
# Un mismo caso aparece en varias filas: cada fila es una prueba (una técnica
# aplicada a una muestra). Si contáramos filas, estaríamos contando pruebas,
# no casos.
#
# En esta sección NO cambiamos la estructura (sigue siendo una fila por
# prueba) y NO tomamos decisiones de vigilancia. Solo dejamos la base prolija.


# 5.1 Copia intacta de cada base, para poder comparar siempre contra ella --
base_original_cg  <- SifilisCongenito_curso
base_original_emb <- SifilisEmbarazadas_curso

nrow(base_original_cg)                       # filas (pruebas)
n_distinct(base_original_cg$id_evento_caso)  # casos

nrow(base_original_emb)
n_distinct(base_original_emb$id_evento_caso)


# 5.2 Duplicados exactos --------------------------------------------------
# Filas idénticas en TODAS las columnas: son copias, no información nueva.
sum(duplicated(base_original_cg))
sum(duplicated(base_original_emb))

pruebas_cg  <- base_original_cg  |> distinct()
pruebas_emb <- base_original_emb |> distinct()


# 5.3 Nombres cortos de técnica -------------------------------------------
# "Inmunocromatografía" o "TP-PA" darían nombres de columna incómodos
# (el guion obliga a usar ` `). Creamos una columna nueva con un nombre
# corto y dejamos la original sin tocar.
# El diccionario vale para las dos bases: si aparece una técnica nueva,
# se agrega acá.
nombres_tecnica <- c(
  "VDRL"                 = "VDRL",
  "USR"                  = "USR",
  "TP-PA"                = "TPPA",
  "Quimioluminiscencia"  = "QL",
  "EIA"                  = "EIA",
  "Electroquimioluminiscencia" = "ECLIA",
  "Inmunocromatografía"  = "IC"
)

# nombres_tecnica[tecnica] busca el nombre corto de cada técnica.
# Si una técnica no está en la lista, coalesce() deja el nombre original.
pruebas_cg <- pruebas_cg |>
  mutate(tecnica_corta = coalesce(unname(nombres_tecnica[as.character(tecnica)]),
                                  tecnica))

pruebas_emb <- pruebas_emb |>
  mutate(tecnica_corta = coalesce(unname(nombres_tecnica[as.character(tecnica)]),
                                  tecnica))

# Verificar la equivalencia: si en tecnica_corta ves un nombre largo, esa
# técnica no está en el diccionario (o está escrita distinto).
pruebas_cg  |> count(tecnica, tecnica_corta)
pruebas_emb |> count(tecnica, tecnica_corta)

# Técnica y determinación: la determinación se conserva en la tabla final,
# al lado del resultado de cada técnica. Acá vemos cómo se combinan.
pruebas_cg  |> count(tecnica, determinacion)
pruebas_emb |> count(tecnica, determinacion)


# 5.4 Resultado simplificado ----------------------------------------------
# Unificamos en Reactivo / No reactivo. Las diluciones ("Reactivo 8 dils")
# pasan a "Reactivo". Creamos una columna nueva y dejamos "resultado" sin tocar.
pruebas_cg <- pruebas_cg |>
  mutate(resultado_simple = case_when(
    str_detect(resultado, "^Reactivo")          ~ "Reactivo",      # incluye todas las diluciones
    resultado %in% c("No reactivo", "Negativo") ~ "No reactivo",
    resultado == "No procesada"                 ~ "No procesada",  # ⚠️ a decidir
    is.na(resultado)                            ~ NA_character_,
    TRUE                                        ~ "REVISAR"        # valores nuevos
  ))

# En embarazadas usamos el mismo criterio. Si aparecen valores que no están
# en la lista, van a quedar como "REVISAR": decidí a qué categoría van y
# agregalos acá.
pruebas_emb <- pruebas_emb |>
  mutate(resultado_simple = case_when(
    str_detect(resultado, "^Reactivo")          ~ "Reactivo",      # incluye todas las diluciones
    resultado %in% c("No reactivo", "Negativo") ~ "No reactivo",
    resultado == "No procesada"                 ~ "No procesada",  # ⚠️ a decidir
    is.na(resultado)                            ~ NA_character_,
    TRUE                                        ~ "REVISAR"        # valores nuevos
  ))

# Verificar la equivalencia
pruebas_cg  |> count(resultado, resultado_simple)
pruebas_emb |> count(resultado, resultado_simple)


# 5.5 Tipo de prueba: treponémica / no treponémica -------------------------
# Es la distinción que después vamos a necesitar para clasificar.
# La asignamos según la DETERMINACIÓN (lo que mide la prueba):
#   - No treponémica: anticuerpos inespecíficos (reaginas)
#   - Treponémica: anticuerpos contra T. pallidum, o la bacteria / su ADN
# Si aparece una determinación que no está en la lista, tipo_prueba queda NA
# (no se descarta): se cuenta en sin_tipo_n y hay que revisarla.
# ⚠️ Los nombres tienen que coincidir EXACTO con los de la base
#    (tildes y mayúsculas incluidas): compará con unique(pruebas_cg$determinacion).
# El diccionario vale para las dos bases.
tipo_por_determinacion <- c(
  "Anticuerpos anti-Treponema pallidum"             = "Treponemica",
  "Anticuerpos IgG anti-Treponema pallidum"         = "Treponemica",
  "Anticuerpos IgG y/o IgM anti-Treponema pallidum" = "Treponemica",
  "Anticuerpos IgM anti-Treponema pallidum"         = "Treponemica",
  "Detección de Ac totales"                         = "Treponemica",
  "Detección de ADN de Treponema pallidum"          = "Treponemica",
  "Detección de genoma viral"                       = "Treponemica",
  "Detección de Treponema pallidum"                 = "Treponemica",
  "Anticuerpos Inespecíficos Reaginas IgG y/o IgM"  = "No treponemica"
)

pruebas_cg <- pruebas_cg |>
  mutate(tipo_prueba = unname(tipo_por_determinacion[determinacion]))

pruebas_emb <- pruebas_emb |>
  mutate(tipo_prueba = unname(tipo_por_determinacion[determinacion]))

# Verificar: cada determinación con su tipo (no debería quedar NA salvo
# donde la determinación está vacía)
pruebas_cg  |> count(determinacion, tipo_prueba)
pruebas_emb |> count(determinacion, tipo_prueba)

# Control cruzado con la técnica: VDRL y USR tendrían que ser
# "No treponemica"; TPPA, QL, EIA e IC, "Treponemica"
pruebas_cg  |> count(tecnica_corta, tipo_prueba)
pruebas_emb |> count(tecnica_corta, tipo_prueba)


# 5.6 Dilución ------------------------------------------------------------
# Las no treponémicas informan un título ("Reactivo 8 dils"). Lo guardamos
# como número para no perderlo al simplificar el resultado.
# "\\d+(?= dils)" = el número que está justo antes de " dils".
pruebas_cg <- pruebas_cg |>
  mutate(dilucion = as.numeric(str_extract(resultado, "\\d+(?= dils)")))

pruebas_emb <- pruebas_emb |>
  mutate(dilucion = as.numeric(str_extract(resultado, "\\d+(?= dils)")))

pruebas_cg  |> count(resultado, dilucion)
pruebas_emb |> count(resultado, dilucion)


# 5.7 Variables del caso --------------------------------------------------
# Son las que tienen un solo valor por caso (se repiten igual en todas sus
# filas). Las de laboratorio (fecha_de_toma_de_muestra, tecnica,
# determinacion, resultado, semana_epi_muestra) NO van acá.
# Se le pasan a la función (sección 7).
cols_caso_cg <- c(
  # Persona
  "nro_doc", "sexo_legal", "grupo_etario_diagnostico",
  "provincia_residencia", "departamento_residencia",
  # Notificación
  "evento", "fecha_apertura", "semana_epi_apertura", "fecha_consulta",
  "fecha_de_inicio_de_sintomas", "establecimiento_de_carga",
  "clasificacion_manual_del_caso",
  # Evolución
  "internado", "fecha_internacion",
  "cuidados_intensivos", "fecha_cuidado_intensivo",
  "fallecido", "fecha_fallecimiento", "causa_fallecimiento_asociada"
)

# ⚠️ EMBARAZADAS: arrancamos con la misma lista que congénito. Si el control
# de abajo muestra alguna variable que cambia dentro de un caso, sacala
# de esta lista (sin tocar la de congénito).
cols_caso_emb <- c(
  # Persona
  "nro_doc", "sexo_legal", "grupo_etario_diagnostico",
  "provincia_residencia", "departamento_residencia",
  # Notificación
  "evento", "fecha_apertura", "semana_epi_apertura", "fecha_consulta",
  "fecha_de_inicio_de_sintomas", "establecimiento_de_carga",
  "clasificacion_manual_del_caso",
  # Evolución
  "internado", "fecha_internacion",
  "cuidados_intensivos", "fecha_cuidado_intensivo",
  "fallecido", "fecha_fallecimiento", "causa_fallecimiento_asociada"
)

# ¿Hay alguna que NO exista en la base? Tiene que dar character(0)
setdiff(cols_caso_cg,  names(pruebas_cg))
setdiff(cols_caso_emb, names(pruebas_emb))

# ¿Hay alguna que cambie dentro de un mismo caso?
#   1) Por caso, contamos cuántos valores distintos tiene cada variable.
#   2) Nos quedamos con el máximo de cada variable.
#   3) Lo pasamos a formato largo y filtramos las que dan más de 1.
# Tiene que dar 0 filas. Si aparece alguna, no es una variable del caso:
# sacala de la lista. (n_distinct cuenta NA como un valor más.)
pruebas_cg |>
  group_by(id_evento_caso) |>
  summarise(across(all_of(cols_caso_cg), n_distinct)) |>
  summarise(across(-id_evento_caso, max)) |>
  pivot_longer(everything(), names_to = "variable", values_to = "max_valores_por_caso") |>
  filter(max_valores_por_caso > 1)

pruebas_emb |>
  group_by(id_evento_caso) |>
  summarise(across(all_of(cols_caso_emb), n_distinct)) |>
  summarise(across(-id_evento_caso, max)) |>
  pivot_longer(everything(), names_to = "variable", values_to = "max_valores_por_caso") |>
  filter(max_valores_por_caso > 1)


# 5.8 Controles -----------------------------------------------------------
nrow(base_original_cg)                  # filas originales
nrow(pruebas_cg)                        # filas después de sacar duplicados
n_distinct(pruebas_cg$id_evento_caso)   # casos: tiene que dar lo mismo que en 5.1

nrow(base_original_emb)
nrow(pruebas_emb)
n_distinct(pruebas_emb$id_evento_caso)



# -------------------------------------------------------------------------
# 6. PASO 1 - FUNCIÓN: una fila por caso, con las pruebas en columnas ---
# -------------------------------------------------------------------------
#
# ¿POR QUÉ ESTE PASO ES UNA FUNCIÓN Y EL RESTO NO?
#   Es el único paso que es exactamente igual para cualquier evento y que
#   no hay que editar: solo cambia de lugar los datos. Lo que sí se edita
#   (diccionarios, criterios de análisis) queda afuera, a la vista.
#
# QUÉ HACE
#   Toma la base multirregistro (una fila por prueba) y devuelve una tabla
#   con UNA FILA POR id_evento_caso. No elige ni descarta resultados: solo
#   los cambia de lugar.
#
# CÓMO LO HACE
#   Cada columna de la base pertenece a uno de tres niveles:
#     - CASO    -> un solo valor por caso (edad, sexo, clasificación...)
#     - MUESTRA -> lo tomado en una fecha (en esta base solo hay fecha:
#                  no hay columna de tipo de muestra ni de establecimiento)
#     - PRUEBA  -> cada técnica aplicada a una muestra, con su resultado
#                  y su determinación
#   La función arma una tabla para cada nivel y después las une por caso.
#   Las muestras se numeran por orden de fecha (m1, m2, m3...) y cada una
#   forma un bloque de columnas con sus datos y sus técnicas.
#
# EJEMPLO
#   Entrada (3 filas del caso 1001):
#     id    fecha       tecnica  determinacion  resultado
#     1001  10/01/2025  VDRL     (det. A)       Reactivo
#     1001  10/01/2025  TP-PA    (det. B)       Reactivo
#     1001  05/04/2025  VDRL     (det. A)       No reactivo
#
#   Salida (1 fila):
#     id    m1_fecha  m1_TPPA_determinacion  m1_TPPA_resultado
#           m1_VDRL_determinacion  m1_VDRL_resultado
#           m2_fecha  m2_VDRL_determinacion  m2_VDRL_resultado
#
# ARGUMENTOS
#   base          : base multirregistro preparada (con tecnica_corta)
#   cols_caso     : nombres de las variables del caso
#   col_resultado : qué columna de resultado usar:
#                   "resultado_simple" (Reactivo / No reactivo / No procesada) o
#                   "resultado" (valores originales, con las diluciones)
#
# DEVUELVE una lista con:
#   $data         : la tabla con una fila por caso
#   $ids_revision : casos con la misma técnica repetida en una misma muestra
#                   (en esos casos los valores quedan unidos con ";")
# -------------------------------------------------------------------------

reordenar_por_caso <- function(base, cols_caso, col_resultado = "resultado_simple") {
  
  # ---- Control de nombres -------------------------------------------------
  # Si falta alguna columna, la función frena y dice cuál.
  necesarias <- c("id_evento_caso", "fecha_de_toma_de_muestra",
                  "tecnica", "tecnica_corta", "determinacion",
                  col_resultado, cols_caso)
  faltan <- setdiff(necesarias, names(base))
  if (length(faltan) > 0) {
    stop("Faltan estas columnas en la base: ", paste(faltan, collapse = ", "),
         "\nRevisá names(base).")
  }
  
  
  # ---- Función auxiliar ----------------------------------------------------
  # Une los valores distintos de un grupo con ";" para no perder ninguno.
  # Ejemplo: c("Reactivo", "Reactivo", NA)   -> "Reactivo"
  #          c("Reactivo", "No reactivo")    -> "Reactivo;No reactivo"
  #          c(NA, NA)                       -> NA
  juntar <- function(x) {
    x <- unique(na.omit(x))
    if (length(x) == 0) NA_character_ else paste(x, collapse = ";")
  }
  
  
  # ---- PASO 1. Numerar las muestras de cada caso --------------------------
  # Una muestra = una fecha de toma. (En sífilis no hay columna de tipo de
  # muestra, así que dos materiales del mismo día quedan en la misma muestra.)
  # Ordenamos por fecha y numeramos dentro de cada caso: 1, 2, 3...
  # consecutive_id() da el mismo número a las filas con la misma fecha.
  base <- base |>
    arrange(id_evento_caso, fecha_de_toma_de_muestra) |>
    group_by(id_evento_caso) |>
    mutate(n_muestra = consecutive_id(fecha_de_toma_de_muestra)) |>
    ungroup()
  
  
  # ---- PASO 2. Tabla de casos (nivel CASO) ---------------------------------
  # Nos quedamos con las variables del caso y sacamos las repeticiones.
  # Si cada variable tiene un solo valor por caso, queda una fila por caso.
  casos <- base |>
    select(id_evento_caso, all_of(cols_caso)) |>
    distinct()
  
  # Control: si quedaron más filas que casos, alguna variable de cols_caso
  # cambia dentro de un mismo caso. La función frena en vez de elegir un
  # valor. (El control de la sección 5.7 muestra cuál es.)
  if (nrow(casos) != n_distinct(base$id_evento_caso)) {
    stop("Alguna variable de cols_caso cambia dentro de un mismo caso. Revisala.")
  }
  
  # Aviso: columnas que no pasan a la tabla final porque no son del caso ni
  # se usan como datos de muestra o prueba.
  cols_laboratorio <- c("fecha_de_toma_de_muestra", "tecnica",
                        "tecnica_corta", "determinacion", col_resultado,
                        "n_muestra")
  no_incluidas <- setdiff(names(base), c("id_evento_caso", cols_caso, cols_laboratorio))
  if (length(no_incluidas) > 0) {
    message("Columnas que no pasan a la tabla final: ",
            paste(no_incluidas, collapse = ", "))
  }
  
  
  # ---- PASO 3. Tabla de muestras (nivel MUESTRA) ---------------------------
  # Una fila por caso y muestra, con su fecha.
  # Sacamos las filas sin fecha (casos sin estudios), para no crear bloques
  # vacíos.
  muestras <- base |>
    filter(!is.na(fecha_de_toma_de_muestra)) |>
    group_by(id_evento_caso, n_muestra) |>
    summarise(fecha = first(fecha_de_toma_de_muestra),
              .groups = "drop")
  
  
  # ---- PASO 4. Tabla de resultados (nivel PRUEBA) --------------------------
  # Una fila por caso, muestra y técnica, con su resultado y su determinación.
  # - Sacamos las filas sin técnica ni resultado (no hay prueba que guardar).
  # - Si hay resultado pero falta la técnica, la llamamos "SinTecnica".
  # - Si hay técnica pero falta el resultado, ponemos "Sin resultado", para
  #   distinguir "se hizo y no hay resultado" de "no se hizo" (celda vacía).
  # - n_filas cuenta cuántas filas había: si es más de 1, la misma técnica
  #   se repitió en la misma muestra y juntar() une los valores con ";".
  resultados <- base |>
    filter(!(is.na(tecnica_corta) & is.na(.data[[col_resultado]]))) |>
    mutate(tecnica_corta = coalesce(tecnica_corta, "SinTecnica")) |>
    group_by(id_evento_caso, n_muestra, tecnica_corta) |>
    summarise(n_filas       = n(),
              resultado     = replace_na(juntar(.data[[col_resultado]]), "Sin resultado"),
              determinacion = juntar(determinacion),
              .groups = "drop")
  
  # Casos donde la misma técnica aparece más de una vez en la misma muestra
  ids_revision <- resultados |>
    filter(n_filas > 1) |>
    pull(id_evento_caso) |>
    unique()
  
  
  # ---- PASO 5. Pasar muestras y resultados a lo ancho ---------------------
  # Muestras: cada muestra pasa a ser una columna de fecha
  #   m1_fecha, m2_fecha, ...
  muestras_ancho <- muestras |>
    pivot_wider(names_from  = n_muestra,
                values_from = fecha,
                names_glue  = "m{n_muestra}_fecha")
  
  # Resultados: cada técnica de cada muestra pasa a ser DOS columnas,
  # una con la determinación y otra con el resultado:
  #   m1_VDRL_determinacion, m1_VDRL_resultado, m1_TPPA_determinacion, ...
  resultados_ancho <- resultados |>
    select(-n_filas) |>
    pivot_wider(names_from  = c(n_muestra, tecnica_corta),
                values_from = c(determinacion, resultado),
                names_glue  = "m{n_muestra}_{tecnica_corta}_{.value}")
  
  # Conteos por caso: cuántas muestras y cuántas pruebas tiene cada uno.
  # Los casos sin estudios quedan con 0.
  conteos <- casos |>
    select(id_evento_caso) |>
    left_join(count(muestras, id_evento_caso, name = "n_muestras"),
              by = "id_evento_caso") |>
    left_join(count(resultados, id_evento_caso, wt = n_filas, name = "n_pruebas"),
              by = "id_evento_caso") |>
    mutate(across(c(n_muestras, n_pruebas), ~ replace_na(.x, 0)))
  
  
  # ---- PASO 6. Unir todo por caso -----------------------------------------
  # Partimos de la tabla de casos y le pegamos lo demás con left_join, así
  # ningún caso se pierde aunque no tenga estudios.
  final <- casos |>
    left_join(conteos,          by = "id_evento_caso") |>
    left_join(muestras_ancho,   by = "id_evento_caso") |>
    left_join(resultados_ancho, by = "id_evento_caso")
  
  
  # ---- PASO 7. Ordenar las columnas muestra por muestra -------------------
  # Queremos ver juntas todas las columnas de m1, después las de m2, etc.:
  #   m1_fecha, m1_TPPA_determinacion, m1_TPPA_resultado,
  #   m1_VDRL_determinacion, m1_VDRL_resultado, m2_fecha, ...
  # sort() deja juntas la determinación y el resultado de cada técnica.
  orden <- c()
  for (k in sort(unique(c(muestras$n_muestra, resultados$n_muestra)))) {
    m <- paste0("m", k, "_")
    orden <- c(orden,
               paste0(m, "fecha"),
               sort(grep(paste0("^", m), names(resultados_ancho), value = TRUE)))
  }
  
  # everything() al final garantiza que el select() no deje afuera ninguna
  # columna de la tabla unida, aunque no esté en "orden".
  final <- final |>
    select(id_evento_caso, all_of(cols_caso), n_muestras, n_pruebas,
           any_of(orden), everything())
  
  
  # ---- Informe ------------------------------------------------------------
  message("Filas de entrada: ", nrow(base), "\n",
          "Casos en la tabla final: ", nrow(final), "\n",
          "Máximo de muestras en un caso: ", max(final$n_muestras), "\n",
          "Casos con una técnica repetida en la misma muestra (unidos con ';'): ",
          length(ids_revision))
  
  final
}



# -------------------------------------------------------------------------
# 7. PASO 1 - Aplicar la función -------------------------------------------
# -------------------------------------------------------------------------

sifilis_caso_cg  <- reordenar_por_caso(pruebas_cg,  cols_caso = cols_caso_cg,
                                   col_resultado = "resultado")

sifilis_caso_emb <- reordenar_por_caso(pruebas_emb, cols_caso = cols_caso_emb,
                                   col_resultado = "resultado")

# Casos con la misma técnica repetida en la misma muestra (misma fecha).
# En la tabla por caso, esos valores quedaron unidos con ";".
revision_cg <- pruebas_cg |>
  filter(!(is.na(tecnica_corta) & is.na(resultado))) |>
  count(id_evento_caso, fecha_de_toma_de_muestra, tecnica_corta, name = "veces") |>
  filter(veces > 1)

revision_emb <- pruebas_emb |>
  filter(!(is.na(tecnica_corta) & is.na(resultado))) |>
  count(id_evento_caso, fecha_de_toma_de_muestra, tecnica_corta, name = "veces") |>
  filter(veces > 1)


# -------------------------------------------------------------------------
# 8. PASO 2 - Indicadores treponémicos y no treponémicos --------------------
# -------------------------------------------------------------------------
#
# QUÉ HACEMOS
#   Calculamos, para cada caso, un resumen de sus pruebas por tipo. Lo
#   calculamos sobre la tabla multirregistro (pruebas_cg / pruebas_emb),
#   donde el tipo y el resultado están en una sola columna. Sobre las
#   columnas m1_..., m2_... habría que recorrer todas las técnicas de todas
#   las muestras.
#
# QUÉ COLUMNAS SALEN (una fila por caso)
#   trep_n                : cuántas pruebas treponémicas tiene (0 = ninguna)
#   trep_reactiva         : ¿alguna treponémica fue reactiva? (TRUE / FALSE)
#   trep_fecha_reactiva   : fecha de toma de muestra de la primera
#                           treponémica reactiva
#   notrep_n              : cuántas pruebas no treponémicas tiene
#   notrep_reactiva       : ¿alguna no treponémica fue reactiva?
#   notrep_fecha_reactiva : fecha de toma de muestra de la primera
#                           no treponémica reactiva
#   notrep_dilucion_max   : el título más alto de las no treponémicas
#   sin_tipo_n            : pruebas con resultado pero sin tipo (determinación
#                           vacía o que no está en el diccionario: revisar)
#
# CRITERIOS (si hay que cambiar alguno, se cambia acá, en las dos bases)
#   - El tipo sale de tipo_prueba (5.5, según la determinación).
#   - "Reactiva" = resultado_simple == "Reactivo" (5.4), o sea
#     cualquier "Reactivo", con o sin diluciones.
#   - Es "alguna vez reactiva": si una VDRL fue reactiva y un control
#     posterior no, cuenta como reactiva. La secuencia completa está en las
#     columnas del paso 1.
#   - La fecha que se usa es la de toma de muestra.
#
# CÓMO SE LEE EL CÓDIGO
#   1) mutate(): tres columnas TRUE/FALSE por prueba: ¿es treponémica?,
#      ¿es no treponémica?, ¿fue reactiva?
#      %in% en vez de == para que los NA den FALSE y no NA.
#   2) group_by() + summarise(): una fila por caso.
#      - sum() de TRUE/FALSE cuenta los TRUE; any() dice si hay al menos uno.
#      - x[condición] se queda solo con los valores que cumplen la condición.
#        Ej.: fecha_de_toma_de_muestra[es_trep & es_reactiva] = las fechas
#        de las treponémicas reactivas de ese caso.
#      - Primera fecha: sort() ordena de menor a mayor (y saca los NA) y
#        first() toma la primera. Si el caso no tiene ninguna, da NA.
#        (min() en ese caso daría Inf y un warning.)
#      - Dilución máxima: igual, pero con last() (el último = el mayor).
#   Los TRUE/FALSE del paso 1 se crean dentro de la cadena con |>, así no
#   se agregan a pruebas_cg ni a pruebas_emb.
# -------------------------------------------------------------------------

# 8.1 CONGÉNITO
indicadores_cg <- pruebas_cg |>
  mutate(es_trep     = tipo_prueba %in% "Treponemica",
         es_notrep   = tipo_prueba %in% "No treponemica",
         es_reactiva = resultado_simple %in% "Reactivo") |>
  group_by(id_evento_caso) |>
  summarise(
    # Treponémicas
    trep_n              = sum(es_trep),
    trep_reactiva       = any(es_trep & es_reactiva),
    trep_fecha_reactiva = first(sort(fecha_de_toma_de_muestra[es_trep & es_reactiva])),
    
    # No treponémicas
    notrep_n              = sum(es_notrep),
    notrep_reactiva       = any(es_notrep & es_reactiva),
    notrep_fecha_reactiva = first(sort(fecha_de_toma_de_muestra[es_notrep & es_reactiva])),
    notrep_dilucion_max   = last(sort(dilucion[es_notrep])),
    
    # Pruebas sin tipo
    sin_tipo_n = sum(is.na(tipo_prueba) & !is.na(resultado))
  )


# 8.2 EMBARAZADAS (mismo código que 8.1, cambiando la base)
indicadores_emb <- pruebas_emb |>
  mutate(es_trep     = tipo_prueba %in% "Treponemica",
         es_notrep   = tipo_prueba %in% "No treponemica",
         es_reactiva = resultado_simple %in% "Reactivo") |>
  group_by(id_evento_caso) |>
  summarise(
    # Treponémicas
    trep_n              = sum(es_trep),
    trep_reactiva       = any(es_trep & es_reactiva),
    trep_fecha_reactiva = first(sort(fecha_de_toma_de_muestra[es_trep & es_reactiva])),
    
    # No treponémicas
    notrep_n              = sum(es_notrep),
    notrep_reactiva       = any(es_notrep & es_reactiva),
    notrep_fecha_reactiva = first(sort(fecha_de_toma_de_muestra[es_notrep & es_reactiva])),
    notrep_dilucion_max   = last(sort(dilucion[es_notrep])),
    
    # Pruebas sin tipo
    sin_tipo_n = sum(is.na(tipo_prueba) & !is.na(resultado))
  )



# -------------------------------------------------------------------------
# 9. Unir los dos pasos y verificar ----------------------------------------
# -------------------------------------------------------------------------

# 9.1 Unir paso 1 y paso 2 en una sola tabla por base ---------------------
# relocate() pone los indicadores adelante, después de n_pruebas, y deja las
# columnas de cada muestra (m1_..., m2_...) al final.
SifilisCongenito_caso <- res_cg$data |>
  left_join(indicadores_cg, by = "id_evento_caso") |>
  relocate(starts_with("trep_"), starts_with("notrep_"), sin_tipo_n,
           .after = n_pruebas)

SifilisEmbarazadas_caso <- res_emb$data |>
  left_join(indicadores_emb, by = "id_evento_caso") |>
  relocate(starts_with("trep_"), starts_with("notrep_"), sin_tipo_n,
           .after = n_pruebas)


# 9.2 Verificaciones CONGÉNITO (todas tienen que dar TRUE) ----------------

# Una fila por caso
nrow(SifilisCongenito_caso) == n_distinct(pruebas_cg$id_evento_caso)

# No se perdió ninguna prueba en el paso 1
sum(SifilisCongenito_caso$n_pruebas) ==
  nrow(filter(pruebas_cg, !(is.na(tecnica) & is.na(resultado))))

# Las pruebas por tipo del paso 2 coinciden con la base multirregistro
sum(SifilisCongenito_caso$trep_n)   == sum(pruebas_cg$tipo_prueba %in% "Treponemica")
sum(SifilisCongenito_caso$notrep_n) == sum(pruebas_cg$tipo_prueba %in% "No treponemica")

# Pruebas sin tipo: si hay, revisar el diccionario de la sección 5.5
sum(SifilisCongenito_caso$sin_tipo_n)


# 9.3 Verificaciones EMBARAZADAS (todas tienen que dar TRUE) --------------

nrow(SifilisEmbarazadas_caso) == n_distinct(pruebas_emb$id_evento_caso)

sum(SifilisEmbarazadas_caso$n_pruebas) ==
  nrow(filter(pruebas_emb, !(is.na(tecnica) & is.na(resultado))))

sum(SifilisEmbarazadas_caso$trep_n)   == sum(pruebas_emb$tipo_prueba %in% "Treponemica")
sum(SifilisEmbarazadas_caso$notrep_n) == sum(pruebas_emb$tipo_prueba %in% "No treponemica")

sum(SifilisEmbarazadas_caso$sin_tipo_n)


# 9.4 La tabla para empezar a clasificar ----------------------------------
SifilisCongenito_caso   |> count(trep_reactiva, notrep_reactiva)
SifilisEmbarazadas_caso |> count(trep_reactiva, notrep_reactiva)


# 9.5 Mirar algunos casos -------------------------------------------------
SifilisCongenito_caso |> filter(n_pruebas == 0) |> View()                  # sin estudios
SifilisCongenito_caso |> filter(trep_reactiva, notrep_reactiva) |> View()  # ambas reactivas
SifilisCongenito_caso |> filter(sin_tipo_n > 0) |> View()                  # pruebas sin tipo

SifilisEmbarazadas_caso |> filter(n_pruebas == 0) |> View()
SifilisEmbarazadas_caso |> filter(trep_reactiva, notrep_reactiva) |> View()
SifilisEmbarazadas_caso |> filter(sin_tipo_n > 0) |> View()

# Volver al detalle de un caso puntual en la tabla multirregistro:
# pruebas_cg  |> filter(id_evento_caso == 1001) |> View()
# pruebas_emb |> filter(id_evento_caso == 1001) |> View()


# 9.6 Guardar las tablas (opcional) ---------------------------------------
# write_csv(SifilisCongenito_caso,   here("output", "SifilisCongenito_una_fila_por_caso.csv"))
# write_csv(SifilisEmbarazadas_caso, here("output", "SifilisEmbarazadas_una_fila_por_caso.csv"))



# -------------------------------------------------------------------------
# 10. Clasificación (EJEMPLO: el criterio lo definís vos) -------------------
# -------------------------------------------------------------------------
# Con la tabla por caso, clasificar es un case_when sobre dos columnas.
# Este ejemplo usa el criterio del script de sífilis en embarazo:
#   confirmado = treponémica Y no treponémica reactivas; probable = una sola.
# En congénito la definición de caso es otra: ajustá las condiciones en
# cada base por separado.
#
# Guardamos la clasificación en una tabla aparte (clas_emb), así la tabla
# por caso queda con el dato crudo.
#
# fecha_diagnostico: la primera fecha de toma de muestra con alguna prueba
# reactiva. pmin(..., na.rm = TRUE) toma la menor de las dos, ignorando NA.

# clas_emb <- SifilisEmbarazadas_caso |>
#   mutate(
#     clasificacion_lab = case_when(
#       trep_reactiva & notrep_reactiva ~ "Confirmado",
#       trep_reactiva | notrep_reactiva ~ "Probable",
#       n_pruebas == 0                  ~ "Sin estudios",
#       TRUE                            ~ "Sin reactivas"
#     ),
#     fecha_diagnostico = pmin(trep_fecha_reactiva, notrep_fecha_reactiva, na.rm = TRUE),
#     anio_diagnostico  = year(fecha_diagnostico)
#   )
#
# clas_emb |> count(anio_diagnostico, clasificacion_lab)