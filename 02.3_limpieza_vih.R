# =========================================================================
# VIH (congénito y embarazadas): de multirregistro a una fila por caso
# =========================================================================
# Qué hace este script:
#   1. Importa las bases y las explora.
#   2. Prepara cada base: limpia nombres y fechas, acorta las técnicas y
#      simplifica el resultado (Positivo / Negativo / ...).
#   3. Pasa de multirregistro (una fila por prueba) a una fila por caso,
#        - las variables del caso se toman una sola vez
#        - cada muestra (fecha de toma) es un bloque m1_, m2_, m3_...
#        - dentro de cada muestra, cada técnica tiene su determinación, su
#          resultado original y su resultado simplificado:
#          m1_fecha | m1_ELISA_determinacion | m1_ELISA_resultado | m1_ELISA_resultado_simple | m1_RTPCR_... | m2_fecha ...
#   4. Verifica que no se haya perdido nada.
#   5. Clasifica cada caso: al menos un resultado positivo = caso positivo;
#      sin laboratorio = clasificación manual.



# -------------------------------------------------------------------------
# 0. Librerías -------------------------------------------------------------
# -------------------------------------------------------------------------

pacman::p_load(
  rio,          # importar datos
  here,         # rutas relativas al proyecto
  tidyverse,    # manejo de datos (dplyr, tidyr, stringr...) y visualización
  lubridate,    # fechas
  skimr,        # resumen completo de una base
  janitor,      # limpiar nombres, tablas de frecuencia, duplicados
  naniar,       # visualizar datos faltantes
  gt            # tablas con formato
)



# -------------------------------------------------------------------------
# 1. Importación de los datos ----------------------------------------------
# -------------------------------------------------------------------------

# Listamos los archivos de la carpeta "data" que tienen "VIH" en el nombre.
#   pattern = "VIH"   -> solo los que contienen "VIH" (distingue mayúsculas)
#   full.names = TRUE -> con la ruta completa, para poder abrirlos
archivos_vih <- list.files(here("data"), pattern = "VIH", full.names = TRUE)

# Importamos todos a la vez. Cada archivo queda en el Environment como un
# objeto con el nombre del archivo (sin la extensión).
# Las celdas vacías y las que dicen "NA" se leen como dato faltante.
# Precaución: los nombres de archivo no deben tener espacios ni empezar con
# un número, porque se usan como nombres de objeto.
import_list(archivos_vih, na.strings = c("", "NA")) |>
  list2env(envir = .GlobalEnv)



# -------------------------------------------------------------------------
# 2. Exploración inicial ---------------------------------------------------
# -------------------------------------------------------------------------

# 2.1 Faltantes por variable
gg_miss_var(VIHCongenito_curso)
gg_miss_var(VIHEmbarazadas_curso)

# 2.2 Resumen completo: tipo de cada variable, faltantes, valores
skim(VIHCongenito_curso)
skim(VIHEmbarazadas_curso)

# 2.3 Valores de laboratorio. Con esto se arman el diccionario de técnicas
# (sección 3) y las categorías de resultado_simple (sección 4.1):
# si aparece un valor nuevo, se agrega ahí.
VIHCongenito_curso   |> count(Técnica)
VIHEmbarazadas_curso |> count(Técnica)
# O es posible sin contar solo ver valores posibles:
unique(VIHCongenito_curso$Técnica)

VIHCongenito_curso   |> count(Resultado)
VIHEmbarazadas_curso |> count(Resultado)

VIHCongenito_curso   |> count(Determinación)
VIHEmbarazadas_curso |> count(Determinación)

# 2.4 Filas duplicadas exactas (las que después borra distinct())
# Si da más de 0, mirarlas con get_dupes() y decidir si son cargas repetidas.
nrow(VIHCongenito_curso)   - nrow(distinct(VIHCongenito_curso))
nrow(VIHEmbarazadas_curso) - nrow(distinct(VIHEmbarazadas_curso))
# VIHCongenito_curso |> get_dupes()



# -------------------------------------------------------------------------
# 3. Diccionarios y listas -------------------------------------------------
# -------------------------------------------------------------------------
# Todo lo que depende de los valores de la base está acá arriba, para que
# se pueda cambiar sin tocar las funciones.

# 3.1 Nombres cortos de las técnicas
# Son las técnicas que aparecen en las dos bases (congénito y embarazadas).
# Se usan en el nombre de las columnas: m1_ELISA_resultado, m1_RTPCR_resultado...
# El NA no va acá: las filas sin técnica (pero con resultado) van a la
# columna SinTecnica.
# Si en una base nueva aparece otra técnica, la función usa su nombre sin
# espacios, tildes ni símbolos y avisa cuál es.

nombres_tecnica <- c(
  "ELISA"               = "ELISA",
  "Quimioluminiscencia" = "QL",
  "Test rápido"         = "TR",
  "RT-PCR"              = "RTPCR"
)


# 3.2 Columnas del caso
# Son las que tienen un único valor por caso (nombres después de clean_names()).
# Las de laboratorio (determinacion, tecnica, resultado, fecha_de_toma_de_muestra)
# no van en esta lista porque cambian de una prueba a otra: la función las
# usa para armar los bloques m1_, m2_... (m1_fecha, m1_ELISA_resultado, etc.).

cols_caso <- c(
  "nro_doc", "sexo_legal", "grupo_etario_diagnostico",
  "provincia_residencia", "departamento_residencia",
  "evento", "fecha_apertura", "semana_epi_apertura",
  "fecha_consulta", "fecha_de_inicio_de_sintomas",
  "establecimiento_de_carga",
  "internado", "fecha_internacion",
  "cuidados_intensivos", "fecha_cuidado_intensivo",
  "fallecido", "fecha_fallecimiento", "causa_fallecimiento_asociada",
  "clasificacion_manual_del_caso"
)



# -------------------------------------------------------------------------
# 4. Funciones -------------------------------------------------------------
# -------------------------------------------------------------------------
# Hay tres funciones. Se definen acá y se usan en la sección 5.
#   4.1 preparar_pruebas_vih()  -> limpia una base (sigue siendo multirregistro)
#   4.2 revisar_cols_caso()     -> control antes de pasar a una fila por caso
#   4.3 reordenar_por_caso()    -> pasa a una fila por caso


# 4.1 Preparar una base ---------------------------------------------------
# Limpieza + dos columnas nuevas:
#   - tecnica_corta:    el nombre corto de la técnica (diccionario 3.1)
#   - resultado_simple: el resultado unificado en pocas categorías.
#                       Es el ÚNICO lugar del script donde se define qué
#                       cuenta como positivo, negativo o indeterminado.
# Sirve igual para congénito y para embarazadas.

preparar_pruebas_vih <- function(base) {
  
  pruebas <- base |>
    clean_names() |>                                              # nombres en minúscula y sin tildes
    mutate(across(starts_with("fecha") & where(is.character), dmy)) |>  # fechas (solo si son texto)
    mutate(grupo_etario_diagnostico = grupo_etario_diagnostico |>
             str_replace_all("d¿as", "días") |>
             str_replace_all("a¿os", "años")) |>
    distinct() |>                                                 # filas duplicadas exactas (ver 2.4)
    mutate(
      
      # Técnica corta
      # allow_dupes = TRUE: las filas con la misma técnica reciben el mismo nombre
      # (sin esto, make_clean_names() numera los repetidos: WesternBlot, WesternBlot2...)
      tecnica_corta = case_when(
        is.na(tecnica)                      ~ "SinTecnica",
        tecnica %in% names(nombres_tecnica) ~ unname(nombres_tecnica[tecnica]),
        TRUE                                ~ make_clean_names(tecnica, case = "upper_camel", allow_dupes = TRUE)
      ),
      
      # Resultado simplificado
      # Unifica los distintos vocabularios (Reactivo, Detectable, Positivo...)
      # en pocas categorías. La columna "resultado" original no se toca.
      # El orden importa: case_when() usa la primera condición que se cumple.
      resultado_simple = case_when(
        is.na(resultado)                                                ~ NA_character_,
        str_detect(resultado, "^(No reactivo|No detectable|Negativo)")  ~ "Negativo",
        str_detect(resultado, "^(Reactivo|Detectable|Positivo)")        ~ "Positivo",  # incluye "Reactivo 1/8", etc.
        str_detect(resultado, "^(Indeterminado|En estudio)")            ~ "Indeterminado",
        resultado == "No procesada"                                     ~ "No procesada",  # ⚠️ a decidir
        TRUE                                                            ~ "REVISAR"        # valores nuevos
      )
    )
  
  # Aviso: técnicas que no están en el diccionario
  sin_nombre <- setdiff(na.omit(unique(pruebas$tecnica)), names(nombres_tecnica))
  if (length(sin_nombre) > 0) {
    message("Técnicas que no están en nombres_tecnica (agregalas con un nombre corto): ",
            paste(sin_nombre, collapse = ", "))
  }
  
  # Aviso: resultados que no entraron en ninguna categoría
  a_revisar <- unique(pruebas$resultado[pruebas$resultado_simple %in% "REVISAR"])
  if (length(a_revisar) > 0) {
    message("Resultados sin categoría (quedaron como REVISAR): ",
            paste(a_revisar, collapse = ", "))
  }
  
  pruebas
}


# 4.2 Control: ¿alguna variable del caso cambia dentro de un mismo caso? --
# Devuelve las columnas de cols_caso que tienen más de un valor en algún caso
# (un NA y un valor cuentan como dos valores distintos).
# Si devuelve 0 filas, cols_caso está bien. Si no, esa columna no es del caso:
# sacala de cols_caso o revisá esos casos.

revisar_cols_caso <- function(pruebas, cols_caso) {
  pruebas |>
    group_by(id_evento_caso) |>
    summarise(across(all_of(cols_caso), n_distinct)) |>
    pivot_longer(-id_evento_caso, names_to = "columna", values_to = "n_valores") |>
    filter(n_valores > 1) |>
    count(columna, name = "casos_con_mas_de_un_valor")
}


# 4.3 De multirregistro a una fila por caso -------------------------------
# Argumentos:
#   pruebas   -> la base que sale de preparar_pruebas_vih()
#   cols_caso -> la lista de la sección 3.2
# En cada bloque m1_, m2_... van tres columnas por técnica:
#   _determinacion, _resultado (el original) y _resultado_simple

reordenar_por_caso <- function(pruebas, cols_caso) {
  
  # ---- Controles iniciales -------------------------------------------------
  cols_laboratorio <- c("fecha_de_toma_de_muestra", "tecnica", "tecnica_corta",
                        "determinacion", "resultado", "resultado_simple")
  
  faltan <- setdiff(c("id_evento_caso", cols_laboratorio, cols_caso), names(pruebas))
  if (length(faltan) > 0) {
    stop("Faltan estas columnas en la base: ", paste(faltan, collapse = ", "),
         ". ¿Pasaste la base por preparar_pruebas_vih()?")
  }
  
  
  # ---- Función auxiliar ----------------------------------------------------
  # Une los valores distintos de un grupo con ";" para no perder ninguno.
  # Ejemplo: c("Detectable", "Detectable", NA) -> "Detectable"
  #          c("Detectable", "No detectable")  -> "Detectable;No detectable"
  #          c(NA, NA)                         -> NA
  juntar <- function(x) {
    x <- unique(na.omit(as.character(x)))
    if (length(x) == 0) NA_character_ else paste(x, collapse = ";")
  }
  
  
  # ---- PASO 1. Tabla de casos (nivel CASO) ---------------------------------
  # Nos quedamos con las variables del caso y sacamos las repeticiones.
  casos <- pruebas |>
    select(id_evento_caso, all_of(cols_caso)) |>
    distinct()
  
  # Si quedan más filas que casos, alguna variable de cols_caso cambia dentro
  # de un mismo caso. La función frena en vez de elegir un valor.
  if (nrow(casos) != n_distinct(pruebas$id_evento_caso)) {
    stop("Alguna variable de cols_caso cambia dentro de un mismo caso. ",
         "Corré revisar_cols_caso() para ver cuál.")
  }
  
  # Aviso: columnas que no pasan a la tabla final
  no_incluidas <- setdiff(names(pruebas), c("id_evento_caso", cols_caso, cols_laboratorio))
  if (length(no_incluidas) > 0) {
    message("Columnas que no pasan a la tabla final: ", paste(no_incluidas, collapse = ", "))
  }
  
  
  # ---- PASO 2. Numerar las muestras de cada caso ---------------------------
  # Dejamos afuera las filas sin ningún dato de laboratorio (casos sin
  # estudios): esos casos quedan igual en la tabla final, con n_pruebas = 0.
  # Una muestra = una fecha de toma. Ordenamos por fecha y numeramos dentro
  # de cada caso: 1, 2, 3... consecutive_id() da el mismo número a las filas
  # con la misma fecha.
  con_prueba <- pruebas |>
    filter(!(is.na(tecnica) & is.na(determinacion) & is.na(resultado))) |>
    arrange(id_evento_caso, fecha_de_toma_de_muestra) |>
    group_by(id_evento_caso) |>
    mutate(n_muestra = consecutive_id(fecha_de_toma_de_muestra)) |>
    ungroup()
  
  # Aviso: pruebas sin fecha de toma (consecutive_id() trata los NA como una
  # misma fecha, así que dentro de cada caso quedan juntas en una muestra)
  sin_fecha <- sum(is.na(con_prueba$fecha_de_toma_de_muestra))
  if (sin_fecha > 0) {
    message("Pruebas sin fecha de toma: ", sin_fecha,
            ". Dentro de cada caso quedan agrupadas en una misma muestra.")
  }
  
  
  # ---- PASO 3. Tabla de muestras (nivel MUESTRA) ---------------------------
  # Una fila por caso y muestra, con su fecha.
  muestras <- con_prueba |>
    distinct(id_evento_caso, n_muestra, fecha = fecha_de_toma_de_muestra)
  
  
  # ---- PASO 4. Tabla de pruebas (nivel MUESTRA + TÉCNICA) ------------------
  # Una fila por caso, muestra y técnica. Si la misma técnica aparece dos
  # veces en la misma muestra, sus valores se unen con ";" y avisamos.
  pruebas_tec <- con_prueba |>
    group_by(id_evento_caso, n_muestra, tecnica_corta) |>
    summarise(n_filas          = n(),
              determinacion    = juntar(determinacion),
              resultado        = juntar(resultado),
              resultado_simple = juntar(resultado_simple),
              .groups = "drop")
  
  repetidas <- sum(pruebas_tec$n_filas > 1)
  if (repetidas > 0) {
    message("Muestras con una técnica repetida: ", repetidas,
            ". Sus valores quedaron unidos con ';' (por ejemplo \"Detectable;No detectable\").")
  }
  
  
  # ---- PASO 5. Pasar a columnas --------------------------------------------
  # Fechas: m1_fecha, m2_fecha...
  ancho_fechas <- muestras |>
    pivot_wider(id_cols     = id_evento_caso,
                names_from  = n_muestra,
                values_from = fecha,
                names_glue  = "m{n_muestra}_fecha")
  
  # Pruebas: m1_ELISA_determinacion, m1_ELISA_resultado, m1_ELISA_resultado_simple, m1_RTPCR_...
  # (ordenamos antes para que las columnas salgan en orden de muestra y técnica)
  ancho_pruebas <- pruebas_tec |>
    arrange(n_muestra, tecnica_corta) |>
    select(-n_filas) |>
    pivot_wider(id_cols     = id_evento_caso,
                names_from  = c(n_muestra, tecnica_corta),
                values_from = c(determinacion, resultado, resultado_simple),
                names_glue  = "m{n_muestra}_{tecnica_corta}_{.value}",
                names_vary  = "slowest")   # las tres columnas de cada técnica, una al lado de la otra
  
  
  # ---- PASO 6. Contar muestras y pruebas por caso --------------------------
  conteos <- con_prueba |>
    group_by(id_evento_caso) |>
    summarise(n_muestras = n_distinct(n_muestra),
              n_pruebas  = n(),
              .groups = "drop")
  
  
  # ---- PASO 7. Juntar todo -------------------------------------------------
  final <- casos |>
    left_join(conteos,       by = "id_evento_caso") |>
    mutate(n_muestras = coalesce(n_muestras, 0L),
           n_pruebas  = coalesce(n_pruebas, 0L)) |>
    left_join(ancho_fechas,  by = "id_evento_caso") |>
    left_join(ancho_pruebas, by = "id_evento_caso")
  
  # Ordenar las columnas: para cada muestra, primero la fecha y después sus técnicas
  orden <- c()
  for (m in seq_len(max(c(0, muestras$n_muestra)))) {
    orden <- c(orden,
               paste0("m", m, "_fecha"),
               str_subset(names(ancho_pruebas), paste0("^m", m, "_")))
  }
  
  final |>
    select(id_evento_caso, all_of(cols_caso), n_muestras, n_pruebas, all_of(orden))
}



# -------------------------------------------------------------------------
# 5. Aplicar a las dos bases -----------------------------------------------
# -------------------------------------------------------------------------

# 5.1 Preparar (sigue siendo multirregistro: una fila por prueba)
pruebas_cong <- preparar_pruebas_vih(VIHCongenito_curso)
pruebas_emb  <- preparar_pruebas_vih(VIHEmbarazadas_curso)

# 5.2 Revisar las columnas nuevas
# Cada valor original tiene que caer en la categoría correcta.
# Si aparece "REVISAR", agregá ese valor en el case_when() de 4.1.
pruebas_cong |> count(tecnica, tecnica_corta)
pruebas_emb  |> count(tecnica, tecnica_corta)

pruebas_cong |> count(resultado, resultado_simple)
pruebas_emb  |> count(resultado, resultado_simple)

# 5.3 Control de cols_caso (tiene que dar 0 filas)
revisar_cols_caso(pruebas_cong, cols_caso)
revisar_cols_caso(pruebas_emb,  cols_caso)

# 5.4 Una fila por caso
# Ojo: cada tabla con SU base de pruebas (cong con cong, emb con emb)
VIHCongenito_caso   <- reordenar_por_caso(pruebas_cong, cols_caso)
VIHEmbarazadas_caso <- reordenar_por_caso(pruebas_emb,  cols_caso)



# -------------------------------------------------------------------------
# 6. Verificaciones --------------------------------------------------------
# -------------------------------------------------------------------------
# Todas tienen que dar TRUE. Si alguna da FALSE, algo se rompió antes.

# 6.1 Una fila por caso
nrow(VIHCongenito_caso)   == n_distinct(pruebas_cong$id_evento_caso)   # TRUE
nrow(VIHEmbarazadas_caso) == n_distinct(pruebas_emb$id_evento_caso)    # TRUE

# 6.2 No se perdió ninguna prueba
sum(VIHCongenito_caso$n_pruebas) ==
  nrow(filter(pruebas_cong, !(is.na(tecnica) & is.na(determinacion) & is.na(resultado))))  # TRUE
sum(VIHEmbarazadas_caso$n_pruebas) ==
  nrow(filter(pruebas_emb,  !(is.na(tecnica) & is.na(determinacion) & is.na(resultado))))  # TRUE

# 6.3 Cuántos casos no tienen ningún dato de laboratorio
# (estos son los que después van a la clasificación manual)
VIHCongenito_caso   |> count(sin_laboratorio = n_pruebas == 0)
VIHEmbarazadas_caso |> count(sin_laboratorio = n_pruebas == 0)

# 6.4 Mirar algunos casos
VIHCongenito_caso |> filter(n_pruebas == 0) |> View()                  # sin estudios
VIHCongenito_caso |> filter(n_muestras == max(n_muestras)) |> View()   # los de más muestras

# Volver al detalle de un caso en la tabla multirregistro:
# pruebas_cong |> filter(id_evento_caso == 1001) |> View()

names(VIHCongenito_caso)



# -------------------------------------------------------------------------
# 7. Clasificación de los casos --------------------------------------------
# -------------------------------------------------------------------------
# Revisa las columnas _resultado_simple de cada caso (todas las muestras y
# técnicas). El orden de las reglas define qué pesa más:
#   1. con al menos un positivo, el caso es Positivo
#   2. sin ninguna prueba: Sin laboratorio (va a clasificación manual)
#   3. sin positivos, con algún indeterminado: Indeterminado
#   4. sin positivos ni indeterminados, con algún negativo: Negativo
#   5. con pruebas pero sin resultado clasificable (ej. solo "No procesada"): Sin resultado
# Se usa str_detect() y no == porque hay valores unidos, como "Negativo;Positivo".

VIHCongenito_clas <- VIHCongenito_caso |>
  mutate(clasificacion = case_when(
    if_any(ends_with("_resultado_simple"), ~ !is.na(.x) & str_detect(.x, "Positivo"))      ~ "Positivo",
    n_pruebas == 0                                                                          ~ "Sin laboratorio",
    if_any(ends_with("_resultado_simple"), ~ !is.na(.x) & str_detect(.x, "Indeterminado")) ~ "Indeterminado",
    if_any(ends_with("_resultado_simple"), ~ !is.na(.x) & str_detect(.x, "Negativo"))      ~ "Negativo",
    TRUE                                                                                    ~ "Sin resultado"
  ))

VIHEmbarazadas_clas <- VIHEmbarazadas_caso |>
  mutate(clasificacion = case_when(
    if_any(ends_with("_resultado_simple"), ~ !is.na(.x) & str_detect(.x, "Positivo"))      ~ "Positivo",
    n_pruebas == 0                                                                          ~ "Sin laboratorio",
    if_any(ends_with("_resultado_simple"), ~ !is.na(.x) & str_detect(.x, "Indeterminado")) ~ "Indeterminado",
    if_any(ends_with("_resultado_simple"), ~ !is.na(.x) & str_detect(.x, "Negativo"))      ~ "Negativo",
    TRUE                                                                                    ~ "Sin resultado"
  ))

# 7.1 Conteo de casos por clasificación
VIHCongenito_clas   |> count(clasificacion)
VIHEmbarazadas_clas |> count(clasificacion)

# 7.2 Control: los positivos tienen que coincidir con los de la tabla de pruebas
pruebas_cong |> filter(resultado_simple == "Positivo") |> distinct(id_evento_caso) |> nrow()
VIHCongenito_clas |> filter(clasificacion == "Positivo") |> nrow()

pruebas_emb |> filter(resultado_simple == "Positivo") |> distinct(id_evento_caso) |> nrow()
VIHEmbarazadas_clas |> filter(clasificacion == "Positivo") |> nrow()

# 7.3 Para mirar la tabla sin las columnas simplificadas (no las borra)
# VIHEmbarazadas_clas |> select(-ends_with("_resultado_simple")) |> View()



# -------------------------------------------------------------------------
# 8. Guardar (opcional) ----------------------------------------------------
# -------------------------------------------------------------------------

# write_csv(VIHCongenito_clas,   here("output", "VIHCongenito_una_fila_por_caso.csv"))
# write_csv(VIHEmbarazadas_clas, here("output", "VIHEmbarazadas_una_fila_por_caso.csv"))