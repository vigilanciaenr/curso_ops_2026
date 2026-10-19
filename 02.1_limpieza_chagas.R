# =========================================================================
# CHAGAS CONGÉNITO Y CHAGAS EN EMBARAZADAS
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
#   6. FUNCIÓN: de multirregistro a una fila por caso
#   7. Uso y verificación de la función
#
# En cada sección se trabaja primero con la base de CONGÉNITO y después con
# la de EMBARAZADAS. Para distinguir los objetos usamos los sufijos:
#   _cg  -> Chagas congénito
#   _emb -> Chagas en embarazadas
#
# VOCABULARIO QUE USAMOS EN ESTE SCRIPT
#   - Caso    : cada id_evento_caso (una notificación de una persona para un
#               evento). No es lo mismo que "persona" (nro_doc) ni que
#               "caso confirmado".
#   - Muestra : el material que se toma al paciente en una fecha (suero,
#               plasma, sangre entera).
#   - Técnica : el método de laboratorio (ELISA, HAI, PCR...).
#   - Prueba  : una técnica aplicada a una muestra, con su resultado.
#               En la base original, CADA FILA ES UNA PRUEBA.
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

# Listamos los archivos de la carpeta "data" cuyo nombre contiene "Ch".
#   pattern = "Ch"    -> solo los archivos que tienen "Ch" en el nombre
#   full.names = TRUE -> con la ruta completa, para poder abrirlos
archivos_chagas <- list.files(here("data"), pattern = "Ch", full.names = TRUE)

archivos_chagas   # control: tienen que aparecer los dos archivos

# Importamos todos a la vez. Cada archivo queda en el Environment como un
# objeto con el nombre del archivo (sin la extensión).
# Precaución: los nombres de archivo no deben tener espacios ni empezar con
# un número, porque se usan como nombres de objeto.
import_list(archivos_chagas, na.strings = c("", "NA")) |>
  list2env(envir = .GlobalEnv)



# -------------------------------------------------------------------------
# 2. Exploración inicial ---------------------------------------------------
# -------------------------------------------------------------------------

# Cantidad de faltantes por variable, en cada base
gg_miss_var(ChCongenito_curso)
gg_miss_var(ChEmbarazadas_curso)


# Resumen completo: tipo de cada variable, faltantes, valores
skim(ChCongenito_curso)
skim(ChEmbarazadas_curso)




# -------------------------------------------------------------------------
# 3. Limpieza --------------------------------------------------------------
# -------------------------------------------------------------------------

# 3.1 Nombres de columnas -------------------------------------------------

# Los nombres con espacios obligan a escribirlos entre ` `, lo que facilita
# errores. clean_names() los pasa a minúscula, sin tildes y con "_".

names(ChCongenito_curso)

# Diferencia entre IMPRIMIR y GUARDAR:
# esto solo muestra el resultado en la consola, no cambia el objeto...
ChCongenito_curso |>
  clean_names() |>
  names()

names(ChCongenito_curso)   # ...los nombres siguen igual

# ...para que el cambio quede, hay que asignarlo con <-
ChCongenito_curso <- ChCongenito_curso |>
  clean_names()

ChEmbarazadas_curso <- ChEmbarazadas_curso |>
  clean_names()

names(ChCongenito_curso)     # ahora sí cambiaron
names(ChEmbarazadas_curso)


# 3.2 Fechas --------------------------------------------------------------

# ¿En qué formato están?
ChCongenito_curso |>
  select(starts_with("fecha")) |>
  sapply(class)

ChEmbarazadas_curso |>
  select(starts_with("fecha")) |>
  sapply(class)

# Si son texto con formato dd/mm/aaaa, las convertimos a fecha.
# ⚠️ Correr este paso UNA sola vez: si lo corrés de nuevo sobre columnas que
# ya son Date, dmy() no las reconoce y las deja todas en NA. Si pasa,
# volvé a correr desde la sección 1.
ChCongenito_curso <- ChCongenito_curso |>
  mutate(across(starts_with("fecha"), dmy))


ChEmbarazadas_curso <- ChEmbarazadas_curso |>
  mutate(across(starts_with("fecha"), dmy))

# Verificamos que ahora sean de tipo Date
ChCongenito_curso |>
  select(starts_with("fecha")) |>
  sapply(class)

ChEmbarazadas_curso |>
  select(starts_with("fecha")) |>
  sapply(class)


# 3.3 Errores de codificación de caracteres -------------------------------

# Al importar, algunas letras con tilde quedaron como "¿"
ChCongenito_curso <- ChCongenito_curso |>
  mutate(grupo_etario_diagnostico = grupo_etario_diagnostico |>
           str_replace_all("d¿as", "días") |>
           str_replace_all("a¿os", "años"))


ChEmbarazadas_curso <- ChEmbarazadas_curso |>
  mutate(grupo_etario_diagnostico = grupo_etario_diagnostico |>
           str_replace_all("d¿as", "días") |>
           str_replace_all("a¿os", "años"))




# -------------------------------------------------------------------------
# 4. Completitud de las variables (tabla semáforo) -------------------------
# -------------------------------------------------------------------------

# OJO: estas bases son multirregistro (congénito: 391 filas, 167 casos). La
# completitud se calcula sobre FILAS. Para las variables del caso (edad,
# sexo...) conviene calcularla también sobre la tabla de una fila por caso
# (sección 7.5), porque acá los casos con más pruebas pesan más.

# Umbrales del semáforo (ajustalos a tu criterio). Valen para las dos bases.
umbral_verde    <- 0.95   # >= 95 %  -> verde
umbral_amarillo <- 0.80   # 80-95 %  -> amarillo; < 80 % -> rojo


# 4.1 CONGÉNITO: completitud por variable (NA, "" y espacios cuentan como faltante)
completitud <- map_dfr(names(ChCongenito_curso), function(v) {
  x     <- ChCongenito_curso[[v]]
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
tabla_semaforo <- completitud |>
  gt() |>
  tab_header(
    title    = "Completitud del registro por variable",
    subtitle = paste0("Notificación de Chagas Congénito (n = ",
                      nrow(ChCongenito_curso), " registros)")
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

tabla_semaforo   # se muestra en el panel Viewer de RStudio


# 4.3 EMBARAZADAS: completitud por variable
# Es el mismo código que en 4.1, cambiando la base y el nombre del resultado.
completitud_emb <- map_dfr(names(ChEmbarazadas_curso), function(v) {
  x     <- ChEmbarazadas_curso[[v]]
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
    subtitle = paste0("Notificación de Chagas en Embarazadas (n = ",
                      nrow(ChEmbarazadas_curso), " registros)")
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
# gtsave(tabla_semaforo, "semaforo_completitud_cg.html")
# gtsave(tabla_semaforo_emb, "semaforo_completitud_emb.html")
# gtsave(tabla_semaforo, "semaforo_completitud_cg.png")   # requiere webshot2
# writexl::write_xlsx(list(congenito = completitud, embarazadas = completitud_emb),
#                     "completitud.xlsx")                 # una hoja por base



# -------------------------------------------------------------------------
# 5. Preparar la base multirregistro ---------------------------------------
# -------------------------------------------------------------------------

# ¿Por qué "multirregistro"?
# Un mismo caso aparece en varias filas: cada fila es una prueba (una técnica
# aplicada a una muestra). En congénito hay 391 filas pero 167 casos. Si
# contáramos filas, estaríamos contando pruebas, no casos.
#
# En esta sección NO cambiamos la estructura (sigue siendo una fila por
# prueba) y NO tomamos decisiones de vigilancia. Solo dejamos la base prolija.

# 5.1 Copia intacta de la base, para poder comparar siempre contra ella
base_original_cg  <- ChCongenito_curso
base_original_emb <- ChEmbarazadas_curso


# 5.2 Duplicados exactos --------------------------------------------------
# Filas idénticas en TODAS las columnas: son copias, no información nueva.
n_duplicados_cg <- sum(duplicated(base_original_cg))
n_duplicados_cg    # en congénito dio 0

n_duplicados_emb <- sum(duplicated(base_original_emb))
n_duplicados_emb

pruebas_cg  <- base_original_cg  |> distinct()
pruebas_emb <- base_original_emb |> distinct()


# 5.3 Nombres cortos de técnica -------------------------------------------
# Los nombres largos ("Hemoaglutinación Indirecta (HAI)") darían nombres de
# columna imposibles de escribir. Creamos una columna nueva con un nombre
# corto y dejamos la original sin tocar.
# La misma lista sirve para las dos bases. Si en embarazadas aparece una
# técnica que no está, agregala acá.
nombres_tecnica <- c(
  "PCR"                              = "PCR",
  "ELISA"                            = "ELISA",
  "Quimioluminiscencia"              = "QL",
  "Hemoaglutinación Indirecta (HAI)" = "HAI",
  "Microhematocrito"                 = "MH",
  "Microstrout"                      = "Microstrout",
  "Micrométodo"                      = "Micrometodo",
  "Gota fresca"                      = "GotaFresca",
  "InmunoFluorescencia Indirecta (IFI)" = "IFI",
  "Electroquimioluminiscencia" = "ECLIA"
)

# nombres_tecnica[tecnica] busca el nombre corto de cada técnica.
# Si una técnica no está en la lista, coalesce() deja el nombre original.
pruebas_cg <- pruebas_cg |>
  mutate(tecnica_corta = coalesce(unname(nombres_tecnica[as.character(tecnica)]), tecnica))

pruebas_emb <- pruebas_emb |>
  mutate(tecnica_corta = coalesce(unname(nombres_tecnica[as.character(tecnica)]), tecnica))


# Verificar la equivalencia: si en tecnica_corta ves un nombre largo, esa
# técnica no está en la lista (o está escrita distinto, por ej. con "¿").
pruebas_cg  |> count(tecnica, tecnica_corta)
pruebas_emb |> count(tecnica, tecnica_corta)

# Nota: cada técnica corresponde a una sola determinación
# (ELISA/HAI/QL -> anticuerpos; MH/Microstrout/Micrométodo/Gota fresca ->
# observación directa; PCR -> ADN). Por eso la determinación se puede
# reconstruir a partir de la técnica. Verificalo en las dos bases.
pruebas_cg  |> count(tecnica, determinacion)
pruebas_emb |> count(tecnica, determinacion)


# 5.4 Resultado simplificado ----------------------------------------------
# Unificamos vocabularios distintos en Positivo / Negativo / Indeterminado.
# Creamos una columna nueva y dejamos "resultado" sin tocar.
pruebas_cg <- pruebas_cg |>
  mutate(resultado_simple = case_when(
    resultado %in% c("Positivo", "Detectable", "Reactivo")    ~ "Positivo",
    resultado %in% c("Negativo", "No detectable", "No reactivo") ~ "Negativo",
    resultado == "Ausencia"                       ~ "Negativo",       # ⚠️ a confirmar
    resultado == "Indeterminado"                  ~ "Indeterminado",  # ⚠️ a decidir
    is.na(resultado)                              ~ NA_character_,
    TRUE                                          ~ "REVISAR"         # valores nuevos
  ))

# En embarazadas usamos el mismo criterio. Si aparecen valores que no están
# en la lista (por ej. "Reactivo" / "No reactivo"), van a quedar como
# "REVISAR": decidí a qué categoría van y agregalos acá.
pruebas_emb <- pruebas_emb |>
  mutate(resultado_simple = case_when(
    resultado %in% c("Positivo", "Detectable", "Reactivo")    ~ "Positivo",
    resultado %in% c("Negativo", "No detectable", "No reactivo") ~ "Negativo",
    resultado == "Ausencia"                       ~ "Negativo",       # ⚠️ a confirmar
    resultado %in% c("Indeterminado", "En estudio")                  ~ "Indeterminado",  # ⚠️ a decidir
    is.na(resultado)                              ~ NA_character_,
    TRUE                                          ~ "REVISAR"         # valores nuevos
  ))

# Verificar la recodificación, técnica por técnica
pruebas_cg  |> count(tecnica_corta, resultado, resultado_simple)
pruebas_emb |> count(tecnica_corta, resultado, resultado_simple)


# 5.5 Variables del caso --------------------------------------------------
# Son las que tienen un solo valor por caso (se repiten igual en todas sus
# filas). Se le pasan a la función (sección 6).

# ¿Cómo saber cuáles son? Para cada caso contamos cuántos valores distintos
# tiene cada columna (n_distinct) y nos quedamos con el máximo.
# Si el máximo es 1, la columna nunca cambia dentro de un caso: es del caso.
# (n_distinct cuenta NA como un valor más: "dato" y NA en un mismo caso da 2.)
pruebas_cg |>
  group_by(id_evento_caso) |>
  summarise(across(everything(), n_distinct)) |>
  summarise(across(-id_evento_caso, max)) |>
  pivot_longer(everything(), names_to = "variable", values_to = "max_valores_por_caso") |>
  arrange(max_valores_por_caso) |> 
  View()

pruebas_emb |>
  group_by(id_evento_caso) |>
  summarise(across(everything(), n_distinct)) |>
  summarise(across(-id_evento_caso, max)) |>
  pivot_longer(everything(), names_to = "variable", values_to = "max_valores_por_caso") |>
  arrange(max_valores_por_caso) |> 
  View()

cols_caso_cg <- c("edad_diagnostico", "departamento_residencia", "fecha_apertura",
                  "evento", "establecimiento_de_carga", "fecha_consulta",
                  "clasificacion_manual_del_caso", "tratamiento", "sexo_legal",
                  "estadio_clinico", "dni_del_responsable_a_cargo", "nro_doc",
                  "grupo_etario_diagnostico")

# ⚠️ EMBARAZADAS: arrancamos con la misma lista que congénito, pero las
# columnas pueden no ser las mismas (por ejemplo, dni_del_responsable_a_cargo
# es propia del congénito). Ajustala con la tabla de arriba: tienen que
# estar las columnas con máximo 1 que NO sean de laboratorio.
cols_caso_emb <- c("edad_diagnostico", "departamento_residencia", "fecha_apertura",
                   "evento", "establecimiento_de_carga", "fecha_consulta",
                   "clasificacion_manual_del_caso", "tratamiento", "sexo_legal",
                   "estadio_clinico", "dni_del_responsable_a_cargo", "nro_doc",
                   "grupo_etario_diagnostico")

# Control: columnas de la lista que NO existen en la base (tiene que dar vacío)
setdiff(cols_caso_cg,  names(pruebas_cg))
setdiff(cols_caso_emb, names(pruebas_emb))


# 5.6 Controles -----------------------------------------------------------
nrow(base_original_cg)                 # filas originales (391)
nrow(pruebas_cg)                       # filas después de sacar duplicados
n_distinct(pruebas_cg$id_evento_caso)  # casos: tiene que seguir dando 167

nrow(base_original_emb)                # filas originales
nrow(pruebas_emb)                      # filas después de sacar duplicados
n_distinct(pruebas_emb$id_evento_caso) # casos: anotá este número para la sección 7



# -------------------------------------------------------------------------
# 6. FUNCIÓN: de multirregistro a una fila por caso ------------------------
# -------------------------------------------------------------------------
#
# QUÉ HACE
#   Toma la base multirregistro (una fila por prueba) y devuelve una tabla
#   con UNA FILA POR id_evento_caso. No elige ni descarta resultados: solo
#   los cambia de lugar. Sirve igual para congénito y para embarazadas.
#
# CÓMO LO HACE
#   Cada columna de la base pertenece a uno de tres niveles:
#     - CASO    -> un solo valor por caso (edad, sexo, clasificación...)
#     - MUESTRA -> material tomado en una fecha (fecha, tipo, establecimiento)
#     - PRUEBA  -> cada técnica aplicada a una muestra, con su resultado
#   La función arma una tabla para cada nivel y después las une por caso.
#   Las muestras se numeran por orden de fecha (m1, m2, m3...) y cada una
#   forma un bloque de columnas con sus datos y sus técnicas.
#
# EJEMPLO
#   Entrada (3 filas del caso 1001):
#     id    fecha       muestra  tecnica  resultado
#     1001  10/01/2025  Suero    ELISA    Positivo
#     1001  10/01/2025  Suero    HAI      Positivo
#     1001  05/12/2025  Suero    ELISA    Negativo
#
#   Salida (1 fila):
#     id    m1_fecha    m1_muestra  m1_ELISA  m1_HAI    m2_fecha    m2_muestra  m2_ELISA
#     1001  10/01/2025  Suero       Positivo  Positivo  05/12/2025  Suero       Negativo
#
# ARGUMENTOS
#   base          : base multirregistro preparada (con tecnica_corta)
#   cols_caso     : nombres de las variables del caso
#   col_resultado : qué columna de resultado usar:
#                   "resultado_simple" (Positivo/Negativo/Indeterminado) o
#                   "resultado" (valores originales)
#
# DEVUELVE una lista con:
#   $data         : la tabla con una fila por caso
#   $ids_revision : casos con la misma técnica repetida en una misma muestra
#                   (en esos casos los valores quedan unidos con ";")
# -------------------------------------------------------------------------

reordenar_por_caso <- function(base, cols_caso, col_resultado = "resultado_simple") {
  
  # ---- Función auxiliar ----------------------------------------------------
  # Une los valores distintos de un grupo con ";" para no perder ninguno.
  # Ejemplo: c("Positivo", "Positivo", NA) -> "Positivo"
  #          c("Positivo", "Negativo")     -> "Positivo;Negativo"
  #          c(NA, NA)                     -> NA
  juntar <- function(x) {
    x <- unique(na.omit(x))
    if (length(x) == 0) NA_character_ else paste(x, collapse = ";")
  }
  
  
  # ---- PASO 1. Numerar las muestras de cada caso --------------------------
  # Una muestra = una fecha de toma + un tipo de muestra.
  # (El mismo día se puede tomar suero para ELISA y sangre entera para PCR:
  #  son dos muestras distintas.)
  # Ordenamos por fecha y numeramos dentro de cada caso: 1, 2, 3...
  # consecutive_id() da el mismo número a las filas con la misma combinación
  # de fecha y tipo de muestra.
  base <- base |>
    arrange(id_evento_caso, fecha_de_toma_de_muestra, muestra) |>
    group_by(id_evento_caso) |>
    mutate(n_muestra = consecutive_id(fecha_de_toma_de_muestra, muestra)) |>
    ungroup()
  
  
  # ---- PASO 2. Tabla de casos (nivel CASO) ---------------------------------
  # Nos quedamos con las variables del caso y sacamos las repeticiones.
  # Si cada variable tiene un solo valor por caso, queda una fila por caso.
  casos <- base |>
    select(id_evento_caso, all_of(cols_caso)) |>
    distinct()
  
  # Control: si quedaron más filas que casos, alguna variable de cols_caso
  # cambia dentro de un mismo caso. La función frena en vez de elegir un
  # valor.
  if (nrow(casos) != n_distinct(base$id_evento_caso)) {
    stop("Alguna variable de cols_caso cambia dentro de un mismo caso. Revisala.")
  }
  
  # Aviso: columnas que no pasan a la tabla final porque no son del caso ni
  # se usan como datos de muestra o prueba. En congénito son determinacion,
  # semana_epi_muestra y la columna de resultado que no se eligió; las dos
  # primeras se reconstruyen a partir de la técnica y de la fecha.
  cols_laboratorio <- c("fecha_de_toma_de_muestra", "muestra",
                        "establecimiento_diagnostico", "tecnica",
                        "tecnica_corta", col_resultado, "n_muestra")
  no_incluidas <- setdiff(names(base), c("id_evento_caso", cols_caso, cols_laboratorio))
  if (length(no_incluidas) > 0) {
    message("Columnas que no pasan a la tabla final: ",
            paste(no_incluidas, collapse = ", "))
  }
  
  
  # ---- PASO 3. Tabla de muestras (nivel MUESTRA) ---------------------------
  # Una fila por caso y muestra, con su fecha, tipo y establecimiento.
  # Sacamos las filas sin fecha ni tipo de muestra (casos sin estudios), para
  # no crear bloques vacíos.
  muestras <- base |>
    filter(!(is.na(fecha_de_toma_de_muestra) & is.na(muestra))) |>
    group_by(id_evento_caso, n_muestra) |>
    summarise(fecha           = first(fecha_de_toma_de_muestra),
              muestra         = first(muestra),
              establecimiento = juntar(establecimiento_diagnostico),
              .groups = "drop")
  
  
  # ---- PASO 4. Tabla de resultados (nivel PRUEBA) --------------------------
  # Una fila por caso, muestra y técnica, con su resultado.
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
    summarise(n_filas   = n(),
              resultado = replace_na(juntar(.data[[col_resultado]]), "Sin resultado"),
              .groups = "drop")
  
  # Casos donde la misma técnica aparece más de una vez en la misma muestra
  ids_revision <- resultados |>
    filter(n_filas > 1) |>
    pull(id_evento_caso) |>
    unique()
  
  
  # ---- PASO 5. Pasar muestras y resultados a lo ancho ---------------------
  # Muestras: cada muestra pasa a ser un bloque de columnas
  #   m1_fecha, m1_muestra, m1_establecimiento, m2_fecha, ...
  muestras_ancho <- muestras |>
    pivot_wider(names_from  = n_muestra,
                values_from = c(fecha, muestra, establecimiento),
                names_glue  = "m{n_muestra}_{.value}")
  
  # Resultados: cada técnica de cada muestra pasa a ser una columna
  #   m1_ELISA, m1_HAI, m2_PCR, ...
  resultados_ancho <- resultados |>
    select(-n_filas) |>
    pivot_wider(names_from  = c(n_muestra, tecnica_corta),
                values_from = resultado,
                names_glue  = "m{n_muestra}_{tecnica_corta}")
  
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
  # Partimos de la tabla de casos (una fila por caso) y le pegamos lo demás
  # con left_join, así ningún caso se pierde aunque no tenga estudios.
  final <- casos |>
    left_join(conteos,          by = "id_evento_caso") |>
    left_join(muestras_ancho,   by = "id_evento_caso") |>
    left_join(resultados_ancho, by = "id_evento_caso")
  
  
  # ---- PASO 7. Ordenar las columnas muestra por muestra -------------------
  # Queremos ver juntas todas las columnas de m1, después las de m2, etc.:
  #   m1_fecha, m1_muestra, m1_establecimiento, m1_ELISA, m1_HAI, m2_fecha...
  orden <- c()
  for (k in sort(unique(c(muestras$n_muestra, resultados$n_muestra)))) {
    m <- paste0("m", k, "_")
    orden <- c(orden,
               paste0(m, c("fecha", "muestra", "establecimiento")),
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
  
  list(data = final, ids_revision = ids_revision)
}



# -------------------------------------------------------------------------
# 7. Uso y verificación de la función --------------------------------------
# -------------------------------------------------------------------------

# 7.1 Aplicar la función
res_cg  <- reordenar_por_caso(pruebas_cg,  cols_caso = cols_caso_cg)
res_emb <- reordenar_por_caso(pruebas_emb, cols_caso = cols_caso_emb)

# Para usar los resultados originales en vez de los simplificados:
# res_cg <- reordenar_por_caso(pruebas_cg, cols_caso = cols_caso_cg, col_resultado = "resultado")

ChCongenito_caso   <- res_cg$data
ChEmbarazadas_caso <- res_emb$data

res_cg$ids_revision    # casos para revisar a mano (en congénito, ninguno)
res_emb$ids_revision


# 7.2 Verificaciones

# Una fila por caso
nrow(ChCongenito_caso)     # tiene que dar 167
nrow(ChEmbarazadas_caso)   # tiene que dar lo mismo que n_distinct() en 5.6

# No se perdió ninguna prueba: las celdas de técnica llenas tienen que ser
# tantas como las filas con técnica en la base multirregistro.
# (La expresión regular toma las columnas m1_..., m2_... que NO son
#  fecha, muestra ni establecimiento, o sea, las de técnica.)
# ⚠️ Los números pueden diferir SIN que se haya perdido nada en dos casos:
#   - si ids_revision no está vacío (dos filas de la misma técnica y muestra
#     quedan en UNA celda, unidas con ";"), o
#   - si hay filas con resultado pero sin técnica (quedan en "SinTecnica",
#     que no se cuentan en !is.na(tecnica)).
cols_tecnica_cg <- grep("^m\\d+_(?!fecha$|muestra$|establecimiento$)",
                        names(ChCongenito_caso), value = TRUE, perl = TRUE)
sum(!is.na(ChCongenito_caso[cols_tecnica_cg]))
sum(!is.na(pruebas_cg$tecnica))
# estos dos números tienen que ser iguales

cols_tecnica_emb <- grep("^m\\d+_(?!fecha$|muestra$|establecimiento$)",
                         names(ChEmbarazadas_caso), value = TRUE, perl = TRUE)
sum(!is.na(ChEmbarazadas_caso[cols_tecnica_emb]))
sum(!is.na(pruebas_emb$tecnica))
# estos dos números tienen que ser iguales


# 7.3 Mirar algunos casos
ChCongenito_caso |> filter(n_muestras == 0) |> View()                    # sin estudios
ChCongenito_caso |> filter(n_muestras == max(n_muestras)) |> View()      # los de más muestras

ChEmbarazadas_caso |> filter(n_muestras == 0) |> View()
ChEmbarazadas_caso |> filter(n_muestras == max(n_muestras)) |> View()

names(ChCongenito_caso)
names(ChEmbarazadas_caso)


# 7.4 Guardar las tablas (opcional)
# write_csv(ChCongenito_caso,   here("output", "ChCongenito_una_fila_por_caso.csv"))
# write_csv(ChEmbarazadas_caso, here("output", "ChEmbarazadas_una_fila_por_caso.csv"))


# 7.5 Completitud de las variables del caso, contando CASOS (no filas) ----
# Es lo que anunciaba la sección 4: ahora cada caso pesa lo mismo.
# mean(!is.na(x)) es la proporción de valores no faltantes.
# (Al importar pusimos na.strings = c("", "NA"), así que las celdas vacías
#  ya son NA.)
ChCongenito_caso |>
  summarise(across(all_of(cols_caso_cg), ~ mean(!is.na(.x)))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "pct_completo") |>
  arrange(pct_completo)

ChEmbarazadas_caso |>
  summarise(across(all_of(cols_caso_emb), ~ mean(!is.na(.x)))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "pct_completo") |>
  arrange(pct_completo)



# -------------------------------------------------------------------------
# 8. Clasificación de casos (embarazadas) ----------------------------------
# -------------------------------------------------------------------------
#
# Partimos de la tabla ancha (una fila por caso) y guardamos la
# clasificación en una tabla NUEVA (clas_emb). ChEmbarazadas_caso no se
# modifica: queda con los datos crudos para revisar cualquier caso.
#
# CRITERIO
#   - Confirmado : algún método directo positivo, o
#                  dos o más grupos de serología distintos positivos
#   - Descartado : dos o más grupos de serología distintos negativos
#   - Sin laboratorio : el caso no tiene ninguna prueba
#   - A revisar  : todo lo demás (una sola serología, sin resultado, etc.)
#
# Se cuentan GRUPOS de serología, no técnicas: ELISA + QL positivos son el
# mismo grupo (serología 2) y cuentan como UNA serología positiva.


# 8.1 Grupos de técnicas --------------------------------------------------
# Usan los nombres cortos de la sección 5.3 (los que quedaron en las columnas
# de la tabla ancha: m1_ELISA, m2_HAI...). Si cambia el criterio o aparece
# una técnica nueva, se edita SOLO acá.
grupo_directo <- c("PCR", "MH", "Microstrout", "Micrometodo", "GotaFresca")
grupo_sero1   <- c("HAI")
grupo_sero2   <- c("ELISA", "QL", "ECLIA")
grupo_sero3   <- c("IFI")


# 8.2 Control: ¿alguna técnica quedó sin grupo? ---------------------------
# sub("^m\\d+_", "", ...) borra el prefijo m1_, m2_... y deja la técnica.
# setdiff() muestra las técnicas de la tabla que no están en ningún grupo.
# Tiene que dar vacío: si aparece algo, esos resultados NO se cuentan.
todas_las_tecnicas <- c(grupo_directo, grupo_sero1, grupo_sero2, grupo_sero3)
setdiff(unique(sub("^m\\d+_", "", cols_tecnica_emb)), todas_las_tecnicas)

# Qué columnas toma cada grupo (para mirar)
ChCongenito_caso |> select(ends_with(paste0("_", grupo_directo))) |> names()
ChEmbarazadas_caso |> select(ends_with(paste0("_", grupo_sero1)))   |> names()
ChEmbarazadas_caso |> select(ends_with(paste0("_", grupo_sero2)))   |> names()
ChEmbarazadas_caso |> select(ends_with(paste0("_", grupo_sero3)))   |> names()


# 8.3 Clasificación ---------------------------------------------------------
# PASO 1. Una columna por grupo con su resultado en el caso.
#   paste0("_", grupo_sero2) -> c("_ELISA", "_QL", "_ECLIA")
#   ends_with(...)           -> todas las columnas de esas técnicas, en
#                               todas las muestras (m1_ELISA, m2_QL...)
#   if_any(...)              -> ¿ALGUNA de esas columnas cumple la condición?
#   !is.na(.x) &             -> para que las celdas vacías den FALSE y no NA
#   str_detect()             -> en vez de ==, por las celdas unidas con ";"
#                               (por ej. "Negativo;Positivo")
#   El orden importa: si el grupo tiene un positivo, queda "Positivo"
#   aunque también tenga un negativo.
#   Si un grupo no tiene columnas en la base (por ej. no hay IFI), if_any()
#   da FALSE y el grupo queda NA.
#
# PASO 2. Contar cuántos grupos de serología dieron positivo y negativo.
#   (sero1 %in% "Positivo") da TRUE/FALSE; al sumar, TRUE vale 1.
#   Usamos %in% y no == porque con NA, == da NA y la suma entera da NA.
#
# PASO 3. Clasificar. El orden del case_when() es la jerarquía: se queda
#   con la PRIMERA condición que se cumple.

clas_emb <- ChEmbarazadas_caso |>
  mutate(
    # PASO 1 -------------------------------------------------------------
    directo = case_when(
      if_any(ends_with(paste0("_", grupo_directo)), ~ !is.na(.x) & str_detect(.x, "Positivo")) ~ "Positivo",
      if_any(ends_with(paste0("_", grupo_directo)), ~ !is.na(.x) & str_detect(.x, "Negativo")) ~ "Negativo",
      TRUE ~ NA_character_
    ),
    sero1 = case_when(
      if_any(ends_with(paste0("_", grupo_sero1)), ~ !is.na(.x) & str_detect(.x, "Positivo")) ~ "Positivo",
      if_any(ends_with(paste0("_", grupo_sero1)), ~ !is.na(.x) & str_detect(.x, "Negativo")) ~ "Negativo",
      TRUE ~ NA_character_
    ),
    sero2 = case_when(
      if_any(ends_with(paste0("_", grupo_sero2)), ~ !is.na(.x) & str_detect(.x, "Positivo")) ~ "Positivo",
      if_any(ends_with(paste0("_", grupo_sero2)), ~ !is.na(.x) & str_detect(.x, "Negativo")) ~ "Negativo",
      TRUE ~ NA_character_
    ),
    sero3 = case_when(
      if_any(ends_with(paste0("_", grupo_sero3)), ~ !is.na(.x) & str_detect(.x, "Positivo")) ~ "Positivo",
      if_any(ends_with(paste0("_", grupo_sero3)), ~ !is.na(.x) & str_detect(.x, "Negativo")) ~ "Negativo",
      TRUE ~ NA_character_
    ),
    
    # PASO 2 -------------------------------------------------------------
    n_sero_pos = (sero1 %in% "Positivo") + (sero2 %in% "Positivo") + (sero3 %in% "Positivo"),
    n_sero_neg = (sero1 %in% "Negativo") + (sero2 %in% "Negativo") + (sero3 %in% "Negativo"),
    
    # PASO 3 -------------------------------------------------------------
    clasificacion = case_when(
      directo %in% "Positivo" ~ "Confirmado",
      n_sero_pos >= 2         ~ "Confirmado",
      n_sero_neg >= 2         ~ "Descartado",
      n_pruebas == 0          ~ "Sin laboratorio",
      TRUE                    ~ "A revisar"
    )
  ) |>
  # Nos quedamos solo con el id y las columnas de la clasificación
  select(id_evento_caso, n_pruebas, directo, sero1, sero2, sero3,
         n_sero_pos, n_sero_neg, clasificacion)


# 8.4 Resultados y controles ----------------------------------------------

# Una fila por caso: tiene que dar lo mismo que nrow(ChEmbarazadas_caso)
nrow(clas_emb)

# Conteo final
clas_emb |> count(clasificacion)

# Qué combinaciones de grupos aparecen y cómo se clasificó cada una.
# Sirve para comprobar que la regla se aplicó como queríamos.
clas_emb |> count(directo, sero1, sero2, sero3, clasificacion)

# Mirar en detalle los casos "A revisar", con todos sus datos crudos:
# left_join() les pega la tabla ancha por id_evento_caso.
clas_emb |>
  filter(clasificacion == "A revisar") |>
  left_join(ChEmbarazadas_caso, by = c("id_evento_caso", "n_pruebas")) |>
  View()


# 8.5 Guardar (opcional)
# write_csv(clas_emb, here("output", "ChEmbarazadas_clasificacion.csv"))




# -------------------------------------------------------------------------
# 9. Clasificación de casos (congénito) ------------------------------------
# -------------------------------------------------------------------------
#
# Usa los mismos grupos de técnicas de la sección 8.1 y la misma forma de
# resumir cada grupo. Lo nuevo es la EDAD: en un bebé, la serología solo
# cuenta desde los 10 meses (antes puede detectar anticuerpos de la madre).
#
# EL PROBLEMA: la base no tiene fecha de nacimiento. edad_diagnostico está
# en años (0 para neonatos y posneonatos), así que no sirve para el corte.
#
# LA SOLUCIÓN: usar grupo_etario_diagnostico (edad al abrir el caso):
#   - 13 meses o más -> seguro tiene 10 meses o más
#   - Neonato (hasta 28 días) -> se notificó casi al nacer, así que la
#     fecha de apertura es casi la fecha de nacimiento (como mucho 1 mes de
#     diferencia). La edad aproximada en la última muestra es el tiempo
#     entre la apertura y esa muestra.
#   - Posneonato (29 a 365 días) -> no se sabe: puede tener 1 mes u 11.
#
# CRITERIO
#   - Confirmado : estadio clínico positivo, o directo positivo (a
#                  cualquier edad), o 10 meses o más con 2 o más grupos de
#                  serología positivos
#   - Descartado : estadio clínico negativo, o 10 meses o más con 2 o más
#                  grupos de serología negativos
#   - Sin laboratorio : el caso no tiene ninguna prueba
#   - Sospechoso : menor de 10 meses sin directo positivo (en seguimiento)
#   - A revisar  : todo lo demás (posneonatos sin directo positivo, una sola
#                  serología, etc.)

# 9.1 Fecha de la última muestra de cada caso ------------------------------
# Se calcula en la tabla larga, donde todas las fechas están en una columna.
# filter() saca las filas sin fecha para que max() no dé -Inf.
fecha_ultima_cg <- pruebas_cg |>
  filter(!is.na(fecha_de_toma_de_muestra)) |>
  group_by(id_evento_caso) |>
  summarise(fecha_ultima_muestra = max(fecha_de_toma_de_muestra))


# 9.2 Clasificación ---------------------------------------------------------
clas_cg <- ChCongenito_caso |>
  left_join(fecha_ultima_cg, by = "id_evento_caso") |>
  mutate(
    # PASO 0 -------------------------------------------------------------
    # Fecha en que se cumplen 10 meses desde la apertura. Si la última
    # muestra es de esa fecha o posterior, las serologías cuentan.
    fecha_10m = fecha_apertura %m+% months(10),
    mayor_10m = case_when(
      fecha_ultima_muestra >= fecha_10m ~ "Sí",
      fecha_ultima_muestra <  fecha_10m ~ "No",
      TRUE                              ~ "No se sabe"   # sin fecha de muestra
    ),
    
    # PASO 1 -------------------------------------------------------------
    directo = case_when(
      if_any(ends_with(paste0("_", grupo_directo)), ~ !is.na(.x) & str_detect(.x, "Positivo")) ~ "Positivo",
      if_any(ends_with(paste0("_", grupo_directo)), ~ !is.na(.x) & str_detect(.x, "Negativo")) ~ "Negativo",
      TRUE ~ NA_character_
    ),
    sero1 = case_when(
      if_any(ends_with(paste0("_", grupo_sero1)), ~ !is.na(.x) & str_detect(.x, "Positivo")) ~ "Positivo",
      if_any(ends_with(paste0("_", grupo_sero1)), ~ !is.na(.x) & str_detect(.x, "Negativo")) ~ "Negativo",
      TRUE ~ NA_character_
    ),
    sero2 = case_when(
      if_any(ends_with(paste0("_", grupo_sero2)), ~ !is.na(.x) & str_detect(.x, "Positivo")) ~ "Positivo",
      if_any(ends_with(paste0("_", grupo_sero2)), ~ !is.na(.x) & str_detect(.x, "Negativo")) ~ "Negativo",
      TRUE ~ NA_character_
    ),
    sero3 = case_when(
      if_any(ends_with(paste0("_", grupo_sero3)), ~ !is.na(.x) & str_detect(.x, "Positivo")) ~ "Positivo",
      if_any(ends_with(paste0("_", grupo_sero3)), ~ !is.na(.x) & str_detect(.x, "Negativo")) ~ "Negativo",
      TRUE ~ NA_character_
    ),
    
    # PASO 2 -------------------------------------------------------------
    n_sero_pos = (sero1 %in% "Positivo") + (sero2 %in% "Positivo") + (sero3 %in% "Positivo"),
    n_sero_neg = (sero1 %in% "Negativo") + (sero2 %in% "Negativo") + (sero3 %in% "Negativo"),
    
    # PASO 3 -------------------------------------------------------------
    # El orden es la jerarquía: se queda con la PRIMERA condición que se cumple.
    clasificacion = case_when(
      estadio_clinico %in% c("Diagnóstico positivo por parasitología constatado",
                             "Diagnóstico positivo por 2 técnicas serológicas")   ~ "Confirmado",
      estadio_clinico %in% "Serología negativa por 2 técnicas a partir de 10 m"   ~ "Descartado",
      directo %in% "Positivo"                                                     ~ "Confirmado",
      mayor_10m == "Sí" & n_sero_pos >= 2                                         ~ "Confirmado",
      mayor_10m == "Sí" & n_sero_neg >= 2                                         ~ "Descartado",
      n_pruebas == 0                                                              ~ "Sin laboratorio",
      mayor_10m == "No"                                                           ~ "Sospechoso",
      TRUE                                                                        ~ "A revisar"
    )
  ) |>
  select(id_evento_caso, grupo_etario_diagnostico, estadio_clinico, n_pruebas,
         fecha_apertura, fecha_10m, fecha_ultima_muestra, mayor_10m,
         directo, sero1, sero2, sero3, n_sero_pos, n_sero_neg,
         clasificacion, clasificacion_manual_del_caso)
# 9.4 Resultados y controles ----------------------------------------------

# Una fila por caso: tiene que dar 167
nrow(clas_cg)

# ¿Cómo quedó la edad, según el grupo etario?
# Los posneonatos tienen que estar todos en "No se sabe".
clas_cg |> count(grupo_etario_diagnostico, mayor_10m)

# Conteo final
clas_cg |> count(clasificacion)

# Qué combinaciones aparecen y cómo se clasificó cada una
clas_cg |> count(mayor_10m, directo, sero1, sero2, sero3, clasificacion)

# Comparar con la clasificación manual cargada en el sistema.
# Donde no coinciden (por ej. "Confirmado" vs "Caso sospechoso"), conviene
# mirar el caso: puede ser un error de carga o un límite de esta regla.
clas_cg |> count(clasificacion, clasificacion_manual_del_caso)

# Mirar en detalle los casos "A revisar", con todos sus datos crudos
clas_cg |>
  filter(clasificacion == "A revisar") |>
  select(id_evento_caso, mayor_10m, clasificacion) |>
  left_join(ChCongenito_caso, by = "id_evento_caso") |>
  View()


# 9.5 Guardar (opcional)
# write_csv(clas_cg, here("output", "ChCongenito_clasificacion.csv"))



# 9.6 Si la base tiene FECHA DE NACIMIENTO ---------------------------------
# Con fecha de nacimiento se calcula la edad real del bebé en la última
# muestra, sin depender del grupo etario ni de la fecha de apertura.
# Hay que cambiar TRES cosas (el resto del script queda igual):
#
# (1) Sección 5.5: agregar la fecha a las variables del caso.
#     Después de clean_names() la columna se llama fecha_nacimiento, y la
#     sección 3.2 ya la pasa a fecha porque empieza con "fecha".
#     Antes, verificá en la tabla de 5.5 que dé máximo 1.
#
#     cols_caso_cg <- c(cols_caso_cg, "fecha_nacimiento")
#
#     (y volvé a correr la función de la sección 7)
#
# (2) Sección 9.3, PASO 0: reemplazar meses_desde_apertura y mayor_10m por:
#
#     edad_meses = interval(fecha_nacimiento, fecha_ultima_muestra) %/% months(1),
#     mayor_10m = case_when(
#       edad_meses >= 10 ~ "Sí",
#       edad_meses <  10 ~ "No",
#       # Si a algún caso le falta la fecha de nacimiento, se usa el grupo
#       # etario como respaldo (por eso conviene dejar la 9.1):
#       grupo_etario_diagnostico %in% grupos_mayores_10m ~ "Sí",
#       TRUE ~ "No se sabe"
#     ),
#
# (3) Sección 9.3, select(): cambiar fecha_apertura y meses_desde_apertura
#     por fecha_nacimiento y edad_meses, para ver con qué edad se clasificó.
#
# Los PASOS 1 a 3 y la sección 9.4 no cambian: la clasificación solo usa
# mayor_10m, no importa cómo se calculó.
