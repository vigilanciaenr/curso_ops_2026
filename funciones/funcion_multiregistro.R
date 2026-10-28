# =========================================================================
# FUNCIÓN: DE MULTIRREGISTRO A UNA FILA POR CASO
# La misma para Chagas, sífilis y VIH. Este archivo NO se edita: lo que
# cambia de un evento a otro está en configuracion.R.
# =========================================================================
#
# CÓMO SE USA
#   Se carga con source(here("R", "funcion_multirregistro.R")) y en el
#   análisis se llama una vez por base:
#
#     ChCongenito_caso <- reordenar_por_caso(ChCongenito_curso, ...)
#
#   Recibe la base ya limpia (nombres de columnas y fechas, sección 3 del
#   análisis) y devuelve la tabla de UNA FILA POR CASO.
#
# QUÉ HACE, EN ORDEN
#   1. Prepara la base (sigue siendo una fila por prueba):
#        - saca las filas duplicadas exactas
#        - nombra cada prueba con el diccionario (ELISA, HAI... o
#          Treponemica / NoTreponemica en sífilis)
#        - arma resultado_simple con los patrones de resultado
#   2. Separa los datos del CASO (edad, sexo...) y deja una fila por caso
#   3. Numera las MUESTRAS de cada caso por fecha (m1, m2...)
#   4. Pasa cada PRUEBA a columnas: m1_ELISA_resultado, m1_ELISA_resultado_simple...
#   5. Une todo en una fila por caso
#
# ARGUMENTOS (todos salen de la config)
#   base               : la base limpia, una fila por prueba
#   cols_caso          : variables del CASO (un solo valor por caso)
#   col_prueba         : columna de la base que dice qué prueba es
#                          Chagas y VIH -> "tecnica"
#                          Sífilis      -> "determinacion"
#   diccionario_prueba : traduce col_prueba al nombre que va en las columnas
#                        (si un valor no está, conserva su nombre original)
#   patrones_resultado : cómo se arma resultado_simple. Se prueban en orden y
#                        lo que no entra en ninguno queda "REVISAR"
#   cols_resultado     : qué datos se guardan de cada prueba (resultado_simple
#                        la arma la función; las otras tienen que existir)
#   cols_muestra       : columnas que, junto con la fecha, definen una muestra.
#                        c() si la base no tiene ninguna (sífilis y VIH)
#   pruebas_fijas      : técnicas que SIEMPRE son una prueba, aunque col_prueba
#                        diga otra cosa. c() si no hace falta (solo sífilis la usa)
#
# QUÉ AVISA
#   La función no frena salvo que falte una columna o que una variable de
#   cols_caso cambie dentro de un caso. Si hay algo para revisar (resultados
#   sin categoría, pruebas fuera del diccionario, pruebas repetidas), lo
#   escribe en la consola y sigue.
# =========================================================================

reordenar_por_caso <- function(base, cols_caso, col_prueba, diccionario_prueba,
                               patrones_resultado, cols_resultado, col_fecha_ref,
                               cols_muestra = c(), pruebas_fijas = c()) {
  
  # =======================================================================
  # 0. CONTROLES QUE FRENAN
  # =======================================================================
  # Si falta alguna columna, la función frena y dice cuál.
  necesarias <- c("id_evento_caso", "fecha_de_toma_de_muestra", "resultado",
                  col_prueba, cols_caso, cols_muestra,
                  setdiff(cols_resultado, "resultado_simple"))
  if (length(pruebas_fijas) > 0) necesarias <- c(necesarias, "tecnica")
  faltan <- setdiff(necesarias, names(base))
  if (length(faltan) > 0) {
    stop("Faltan estas columnas en la base: ", paste(faltan, collapse = ", "),
         "\nRevisá configuracion.R.")
  }
  
  
  # =======================================================================
  # 1. PREPARAR LA BASE (sigue siendo una fila por prueba)
  # =======================================================================
  
  # 1.1 Duplicados exactos: filas idénticas en todas las columnas
  base <- base |> distinct()
  
  # 1.2 Nombre de la prueba con el diccionario
  #   diccionario_prueba[x] busca cada valor por su nombre y devuelve el nuevo
  #   unname() le saca los nombres al resultado
  #   coalesce() = "el primer valor que no sea NA": si el valor no está en
  #   el diccionario, queda el original
  base <- base |>
    mutate(prueba = as.character(.data[[col_prueba]]),
           prueba = coalesce(unname(diccionario_prueba[prueba]), prueba))
  
  
  # 1.3 Resultado simplificado con los patrones de la config.
  # Recorremos los patrones EN ORDEN: cada resultado se queda con la primera
  # categoría cuyo patrón cumple (por eso los negativos van primero).
  #   names(patrones_resultado) -> las categorías ("Negativo", "Positivo"...)
  base$resultado_simple <- NA_character_
  for (categoria in names(patrones_resultado)) {
    cumple <- is.na(base$resultado_simple) &
      str_detect(base$resultado, patrones_resultado[[categoria]])
    base$resultado_simple[cumple %in% TRUE] <- categoria
  }
  # Lo que tiene resultado pero no entró en ningún patrón
  base$resultado_simple[!is.na(base$resultado) & is.na(base$resultado_simple)] <- "REVISAR"
  
  
  # =======================================================================
  # 2. TABLA DE CASOS (una fila por caso)
  # =======================================================================
  casos <- base |>
    select(id_evento_caso, all_of(cols_caso)) |>
    distinct()
  
  # Si quedaron más filas que casos, alguna variable de cols_caso cambia
  # dentro de un mismo caso: la función frena y dice cuál.
  if (nrow(casos) != n_distinct(base$id_evento_caso)) {
    cambian <- base |>
      group_by(id_evento_caso) |>
      summarise(across(all_of(cols_caso), n_distinct)) |>
      select(-id_evento_caso) |>
      select(where(~ any(.x > 1))) |>
      names()
    stop("Estas variables de cols_caso cambian dentro de un mismo caso: ",
         paste(cambian, collapse = ", "), ". Sacalas de cols_caso en la config.")
  }
  
  # Fecha de referencia del caso: la más temprana de la columna elegida en la config
  #   sort() ordena las fechas y descarta las vacías
  #   first() toma la primera; si no quedó ninguna, devuelve NA
  fechas_caso <- base |>
    group_by(id_evento_caso) |>
    summarise(fecha_ref = first(sort(.data[[col_fecha_ref]])))
  
  # =======================================================================
  # 3. FILAS CON LABORATORIO Y NÚMERO DE MUESTRA
  # =======================================================================
  # Dejamos afuera las filas sin ningún dato de laboratorio (casos sin
  # estudios): esos casos quedan igual en la tabla final, con n_pruebas = 0.
  #   if_any(..., ~ !is.na(.x)) -> TRUE si ALGUNA de esas columnas tiene dato
  # Si hay resultado pero no se sabe qué prueba es, se llama "SinPrueba".
  #
  # Una muestra = una fecha + las columnas de cols_muestra.
  #   pick(all_of(...)) -> toma esas columnas juntas
  #   consecutive_id()  -> mismo número a las filas con la misma combinación
  con_prueba <- base |>
    filter(if_any(all_of(c("prueba", cols_resultado)), ~ !is.na(.x))) |>
    mutate(prueba = coalesce(prueba, "SinPrueba")) |>
    arrange(id_evento_caso, fecha_de_toma_de_muestra, pick(all_of(cols_muestra))) |>
    group_by(id_evento_caso) |>
    mutate(n_muestra = consecutive_id(
      pick(all_of(c("fecha_de_toma_de_muestra", cols_muestra))))) |>
    ungroup()
  
  
  # =======================================================================
  # 4. MUESTRAS Y PRUEBAS A LO ANCHO
  # =======================================================================
  
  # Une los valores distintos con ";" para no perder ninguno:
  #   c("Positivo", "Negativo") -> "Positivo;Negativo"
  juntar <- function(x) {
    x <- unique(na.omit(as.character(x)))
    if (length(x) == 0) NA_character_ else paste(x, collapse = ";")
  }
  
  # Muestras: una fila por caso y muestra -> m1_fecha, m1_muestra, m2_fecha...
  muestras <- con_prueba |>
    distinct(id_evento_caso, n_muestra, fecha = fecha_de_toma_de_muestra,
             pick(all_of(cols_muestra)))
  
  ancho_muestras <- muestras |>
    pivot_wider(id_cols     = id_evento_caso,
                names_from  = n_muestra,
                values_from = c(fecha, all_of(cols_muestra)),
                names_glue  = "m{n_muestra}_{.value}",
                names_vary  = "slowest")
  
  # Pruebas: una fila por caso, muestra y prueba.
  #   n_filas > 1 -> la misma prueba se repitió en la muestra (valores unidos con ";")
  #   "Sin dato"  -> la prueba está, pero ese dato vino vacío
  pruebas <- con_prueba |>
    group_by(id_evento_caso, n_muestra, prueba) |>
    summarise(n_filas = n(),
              across(all_of(cols_resultado), juntar),
              .groups = "drop") |>
    mutate(across(all_of(cols_resultado), ~ replace_na(.x, "Sin dato")))
  
  # -> m1_ELISA_resultado, m1_ELISA_resultado_simple, m1_HAI_...
  ancho_pruebas <- pruebas |>
    arrange(n_muestra, prueba) |>
    select(-n_filas) |>
    pivot_wider(id_cols     = id_evento_caso,
                names_from  = c(n_muestra, prueba),
                values_from = all_of(cols_resultado),
                names_glue  = "m{n_muestra}_{prueba}_{.value}",
                names_vary  = "slowest")
  
  # Cuántas muestras y pruebas tiene cada caso
  conteos <- con_prueba |>
    group_by(id_evento_caso) |>
    summarise(n_muestras = n_distinct(n_muestra), n_pruebas = n())
  
  
  # =======================================================================
  # 5. UNIR TODO POR CASO
  # =======================================================================
  # left_join() desde la tabla de casos: ningún caso se pierde aunque no
  # tenga estudios (quedan con 0 muestras y 0 pruebas).
  final <- casos |>
    left_join(conteos,        by = "id_evento_caso") |>
    mutate(across(c(n_muestras, n_pruebas), ~ replace_na(.x, 0L))) |>
    left_join(ancho_muestras, by = "id_evento_caso") |>
    left_join(ancho_pruebas,  by = "id_evento_caso") |> 
    left_join(fechas_caso,    by = "id_evento_caso") 
  
  # Ordenar las columnas muestra por muestra: m1_fecha, m1_..., m2_fecha...
  orden <- c()
  for (k in sort(unique(muestras$n_muestra))) {
    m <- paste0("m", k, "_")
    orden <- c(orden,
               paste0(m, c("fecha", cols_muestra)),
               grep(paste0("^", m), names(ancho_pruebas), value = TRUE))
  }
  final <- final |>
    select(id_evento_caso, all_of(cols_caso), fecha_ref, n_muestras, n_pruebas,
           any_of(orden), everything())
  
  
  # =======================================================================
  # 6. AVISOS (no frenan; solo informan)
  # =======================================================================
  # Resultados que no entraron en ningún patrón -> sumarlos a la config
  revisar <- unique(base$resultado[base$resultado_simple %in% "REVISAR"])
  if (length(revisar) > 0) {
    message("⚠️ Resultados sin categoría (quedaron 'REVISAR'): ",
            paste(revisar, collapse = ", "))
  }
  # Pruebas que no están en el diccionario -> conservan su nombre original
  fuera <- setdiff(unique(na.omit(as.character(base[[col_prueba]]))),
                   names(diccionario_prueba))
  if (length(fuera) > 0) {
    message("⚠️ No están en el diccionario (quedan con su nombre original): ",
            paste(fuera, collapse = ", "))
  }
  # Misma prueba repetida en una muestra
  repetidas <- sum(pruebas$n_filas > 1)
  if (repetidas > 0) {
    message("⚠️ Pruebas repetidas en una misma muestra: ", repetidas,
            " (sus valores quedaron unidos con ';')")
  }
  
  message("Listo: ", nrow(final), " casos (", nrow(base), " filas de entrada).")
  
  final
}