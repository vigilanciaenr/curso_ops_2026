# =========================================================================
# FUNCIONES DE CLASIFICACIÓN
# Una por evento (y en Chagas, una por base): cada uno tiene su propia
# definición de caso. Este archivo NO se edita: los criterios que se pueden
# cambiar (grupos de técnicas, meses de corte...) están en configuracion.R.
# =========================================================================
#
# CÓMO SE USA
#   Se carga desde el script de análisis con
#     source(here("funciones", "funciones_clasificacion.R"))
#   Solo DEFINE funciones; no toca ningún dato.
#
# QUÉ HAY ACÁ
#   Ayudantes (los usan las funciones de clasificación):
#     hay_valor()          -> ¿alguna prueba del caso dice "Positivo"? (u otro valor)
#     resultado_grupo()    -> resultado de un GRUPO de pruebas para cada caso
#   Clasificación:
#     clasificar_ch_emb()  -> Chagas en embarazadas
#     clasificar_ch_cg()   -> Chagas congénito (suma la edad del bebé)
#     clasificar_sf()      -> Sífilis (congénita y embarazadas)
#     clasificar_vih()     -> VIH (congénito y embarazadas)
#
# TODAS LAS FUNCIONES DE CLASIFICACIÓN
#   - Reciben la tabla de una fila por caso (la que devuelve
#     reordenar_por_caso()), así lo que se cuenta son CASOS.
#   - Siguen los mismos tres pasos:
#       PASO 1. RESUMEN        -> para cada caso, qué dieron sus pruebas
#       PASO 2. CLASIFICACIÓN  -> un case_when() que decide la categoría
#       PASO 3. SALIDA         -> una tabla NUEVA con las columnas de la
#                                 clasificación (la tabla por caso no se toca)
#   - En el case_when() el ORDEN de las líneas es la regla de prioridad:
#     cada caso se queda con la PRIMERA condición que cumple. Cambiar el
#     orden cambia el resultado.
#   - Todas devuelven: id_evento_caso, las columnas del caso que se eligen
#     en la config (cols_salida_...), n_pruebas, las columnas que arma la
#     función y clasificacion.
#     Las columnas de cols_salida_... tienen que existir en la tabla por
#     caso: las de cols_caso_..., más fecha_ref (la arma reordenar_por_caso()).
# =========================================================================



# =========================================================================
# AYUDANTES
# =========================================================================

# -------------------------------------------------------------------------
# hay_valor() --------------------------------------------------------------
# -------------------------------------------------------------------------
# Para cada caso: ¿alguna de estas celdas contiene `valor`? -> TRUE / FALSE
#
#   celdas : columnas de resultado de la tabla por caso
#   valor  : el texto que se busca ("Positivo", "Negativo"...)
#
# Cómo funciona:
#   str_detect(.x, valor)   -> en cada celda, ¿aparece el valor? Se usa
#                              str_detect() y no == por las celdas unidas
#                              con ";" ("Negativo;Positivo")
#   rowSums(..., na.rm = TRUE) -> cuenta cuántos TRUE hay en cada fila
#                              (TRUE vale 1; las celdas vacías no cuentan)
#   > 0                     -> "al menos uno"

hay_valor <- function(celdas, valor) {
  
  # Si no hay ninguna columna para mirar, la respuesta es FALSE para todos
  if (ncol(celdas) == 0) return(rep(FALSE, nrow(celdas)))
  
  rowSums(mutate(celdas, across(everything(), ~ str_detect(.x, valor))),
          na.rm = TRUE) > 0
}


# -------------------------------------------------------------------------
# resultado_grupo() --------------------------------------------------------
# -------------------------------------------------------------------------
# Para cada caso, el resultado de un GRUPO de pruebas, mirando todas sus
# muestras (m1, m2...):
#
#   QUÉ DECIDE
#   - "Positivo" si alguna prueba del grupo dio positivo (un positivo gana,
#                aunque haya negativos)
#   - "Negativo" si ninguna dio positivo y alguna dio negativo
#   - NA         si el caso no tiene ninguna prueba del grupo
#
#   base_caso : tabla por caso
#   pruebas   : nombres de las pruebas del grupo, como quedaron en las
#               columnas (c("ELISA", "QL") en Chagas, "Treponemica" en sífilis)
#
# Cómo encuentra las columnas:
#   ends_with("_ELISA_resultado_simple") toma m1_ELISA_resultado_simple,
#   m2_ELISA_resultado_simple... (ignore.case = FALSE: respeta mayúsculas)
#
# Ejemplo:  resultado_grupo(ChEmbarazadas_caso, c("ELISA", "QL", "ECLIA"))

resultado_grupo <- function(base_caso, pruebas) {
  
  celdas <- base_caso |>
    select(ends_with(paste0("_", pruebas, "_resultado_simple"), ignore.case = FALSE))
  
  case_when(
    hay_valor(celdas, "Positivo") ~ "Positivo",   # primero: un positivo gana
    hay_valor(celdas, "Negativo") ~ "Negativo",
    TRUE                          ~ NA_character_ # sin pruebas del grupo
  )
}



# =========================================================================
# CHAGAS
# =========================================================================
# Las pruebas se agrupan en (ver grupos_ch en la config):
#   directo : métodos que ven el parásito (PCR, microhematocrito...)
#   sero1, sero2, sero3 : grupos de serología. ELISA + QL positivos son el
#                         MISMO grupo y cuentan como UNA serología positiva.
#
# Para contar grupos positivos:
#   (sero1 %in% "Positivo") da TRUE/FALSE; al sumar, TRUE vale 1.
#   Se usa %in% y no == porque con NA, == da NA y la suma entera daría NA.


# -------------------------------------------------------------------------
# clasificar_ch_emb() ------------------------------------------------------
# -------------------------------------------------------------------------
# Chagas en embarazadas.
#
# Ejemplo:  clasificar_ch_emb(ChEmbarazadas_caso, grupos = grupos_ch,
#                             cols_salida = cols_salida_ch_emb)

clasificar_ch_emb <- function(base_caso, grupos, cols_salida) {
  
  base_caso |>
    mutate(
      
      # PASO 1. RESUMEN ----------------------------------------------------
      # Resultado de cada grupo, en todas las muestras del caso
      directo = resultado_grupo(base_caso, grupos$directo),
      sero1   = resultado_grupo(base_caso, grupos$sero1),
      sero2   = resultado_grupo(base_caso, grupos$sero2),
      sero3   = resultado_grupo(base_caso, grupos$sero3),
      
      # Cuántos grupos de serología DISTINTOS dieron positivo y negativo
      n_sero_pos = (sero1 %in% "Positivo") + (sero2 %in% "Positivo") + (sero3 %in% "Positivo"),
      n_sero_neg = (sero1 %in% "Negativo") + (sero2 %in% "Negativo") + (sero3 %in% "Negativo"),
      
      # PASO 2. CLASIFICACIÓN (el orden es la prioridad) -------------------
      clasificacion = case_when(
        # Un método directo positivo alcanza: se vio el parásito
        directo %in% "Positivo" ~ "Confirmado",
        # Dos grupos de serología distintos positivos confirman
        # (va antes que "Descartado": si hay 2 positivos y 2 negativos, confirma)
        n_sero_pos >= 2         ~ "Confirmado",
        # Dos grupos de serología distintos negativos descartan
        n_sero_neg >= 2         ~ "Descartado",
        # El caso no tiene ninguna prueba cargada
        n_pruebas == 0          ~ "Sin laboratorio",
        # Todo lo demás: una sola serología, resultados sin categoría...
        TRUE                    ~ "A revisar"
      )
    ) |>
    
    # PASO 3. SALIDA -------------------------------------------------------
  # id_evento_caso + las columnas elegidas en la config + lo que arma
  # esta función (estas últimas no se editan: son el resultado)
  select(id_evento_caso, all_of(cols_salida), n_pruebas,
         directo, sero1, sero2, sero3, n_sero_pos, n_sero_neg,
         clasificacion)
}


# -------------------------------------------------------------------------
# clasificar_ch_cg() -------------------------------------------------------
# -------------------------------------------------------------------------
# Chagas congénito. Igual que embarazadas, más la EDAD del bebé: la
# serología solo cuenta desde `meses_corte` meses, porque antes puede
# detectar anticuerpos de la madre. El método directo cuenta a cualquier edad.
#
# CÓMO SE DECIDE LA EDAD
#   Se cuentan `meses_corte` meses desde una fecha de referencia y se mira
#   si la ÚLTIMA muestra del caso es de esa fecha o posterior:
#   - si la base tiene fecha de nacimiento, la referencia es el nacimiento
#     (edad real);
#   - si no la tiene, o a ese caso le falta, la referencia es la fecha de
#     apertura. Es una APROXIMACIÓN: funciona bien en neonatos, que se
#     notifican casi al nacer; en bebés más grandes subestima la edad y
#     pueden quedar "Sospechoso" casos cuya serología sí cuenta.
#
# ARGUMENTOS (todos salen de la config)
#   base_caso          : tabla por caso (ChCongenito_caso)
#   grupos             : grupos_ch
#   estadio_confirmado : estadio_confirmado_ch
#   estadio_descartado : estadio_descartado_ch
#   meses_corte        : meses_corte_ch
#   col_nacimiento     : col_fecha_nacimiento_ch. Vacío, c(), si la base no
#                        tiene fecha de nacimiento.
#   cols_salida        : cols_salida_ch_cg
#
# Ejemplo:  clasificar_ch_cg(ChCongenito_caso, grupos = grupos_ch, ...)

clasificar_ch_cg <- function(base_caso, grupos,
                             estadio_confirmado, estadio_descartado,
                             meses_corte, col_nacimiento = c(),
                             cols_salida) {
  
  # PASO 1a. FECHAS QUE SE NECESITAN PARA LA EDAD --------------------------
  
  # Fecha de la última muestra de cada caso: la más reciente de sus columnas
  # m1_fecha, m2_fecha...
  #   matches("^m\\d+_fecha$") -> las columnas m1_fecha, m2_fecha...
  #                               (\\d+ = uno o más dígitos)
  #   pmax(..., na.rm = TRUE)  -> en cada fila, la fecha más grande
  #   do.call(pmax, ...)       -> le pasa a pmax() todas esas columnas juntas
  fechas <- base_caso |> select(matches("^m\\d+_fecha$"))
  if (ncol(fechas) == 0) {
    fecha_ultima_muestra <- as.Date(rep(NA, nrow(base_caso)))   # nadie tiene muestras
  } else {
    fecha_ultima_muestra <- do.call(pmax, c(fechas, na.rm = TRUE))
  }
  
  # Fecha de nacimiento de cada caso. Este bloque solo la BUSCA:
  #   - si col_nacimiento está vacío, c() (la base no la tiene), crea una
  #     columna de fechas vacías (NA) para todos los casos;
  #   - si tiene un nombre, toma esa columna de la base.
  # Todavía no se usa la apertura: eso pasa abajo, en fecha_referencia,
  # para los casos que quedaron sin nacimiento.
  if (length(col_nacimiento) == 0) {
    nacimiento <- as.Date(rep(NA, nrow(base_caso)))
  } else {
    nacimiento <- base_caso[[col_nacimiento]]
  }
  
  base_caso |>
    mutate(
      
      # PASO 1b. EDAD ------------------------------------------------------
      fecha_ultima_muestra = fecha_ultima_muestra,
      
      # Fecha de referencia: ACÁ se decide entre nacimiento y apertura.
      # coalesce() = "el primer valor que no sea NA": usa el nacimiento y,
      # si está vacío (NA), usa la fecha de apertura.
      fecha_referencia = coalesce(nacimiento, fecha_apertura),
      
      # Fecha en que el bebé cumple `meses_corte` meses.
      # %m+% suma meses sin pasarse de mes (31/01 + 1 mes = 28/02).
      fecha_corte = fecha_referencia %m+% months(meses_corte),
      
      # ¿La última muestra es posterior al corte?
      #   "Sí"         -> la serología cuenta
      #   "No"         -> la serología no cuenta (todavía es chico)
      #   "No se sabe" -> no hay fecha de muestra
      mayor_corte = case_when(
        fecha_ultima_muestra >= fecha_corte ~ "Sí",
        fecha_ultima_muestra <  fecha_corte ~ "No",
        TRUE                                ~ "No se sabe"
      ),
      
      # PASO 1c. RESUMEN DE LAS PRUEBAS (igual que en embarazadas) ----------
      directo = resultado_grupo(base_caso, grupos$directo),
      sero1   = resultado_grupo(base_caso, grupos$sero1),
      sero2   = resultado_grupo(base_caso, grupos$sero2),
      sero3   = resultado_grupo(base_caso, grupos$sero3),
      n_sero_pos = (sero1 %in% "Positivo") + (sero2 %in% "Positivo") + (sero3 %in% "Positivo"),
      n_sero_neg = (sero1 %in% "Negativo") + (sero2 %in% "Negativo") + (sero3 %in% "Negativo"),
      
      # PASO 2. CLASIFICACIÓN (el orden es la prioridad) -------------------
      clasificacion = case_when(
        # El estadio clínico cargado por el equipo de salud manda sobre el
        # laboratorio: va primero
        estadio_clinico %in% estadio_confirmado ~ "Confirmado",
        estadio_clinico %in% estadio_descartado ~ "Descartado",
        # Un método directo positivo confirma a cualquier edad
        directo %in% "Positivo"                 ~ "Confirmado",
        # Desde el corte, la serología cuenta: 2 grupos positivos confirman...
        mayor_corte == "Sí" & n_sero_pos >= 2   ~ "Confirmado",
        # ...y 2 grupos negativos descartan
        mayor_corte == "Sí" & n_sero_neg >= 2   ~ "Descartado",
        # El caso no tiene ninguna prueba cargada
        n_pruebas == 0                          ~ "Sin laboratorio",
        # Antes del corte, sin directo positivo: queda en seguimiento
        mayor_corte == "No"                     ~ "Sospechoso",
        # Todo lo demás: una sola serología, sin fecha de muestra...
        TRUE                                    ~ "A revisar"
      )
    ) |>
    
    # PASO 3. SALIDA -------------------------------------------------------
  # id_evento_caso + las columnas elegidas en la config + lo que arma
  # esta función (estas últimas no se editan: son el resultado)
  select(id_evento_caso, all_of(cols_salida), n_pruebas,
         estadio_clinico,
         fecha_referencia, fecha_corte, fecha_ultima_muestra, mayor_corte,
         directo, sero1, sero2, sero3, n_sero_pos, n_sero_neg,
         clasificacion)
}



# =========================================================================
# SÍFILIS
# =========================================================================

# -------------------------------------------------------------------------
# clasificar_sf() ----------------------------------------------------------
# -------------------------------------------------------------------------
# Se usa igual para congénita y embarazadas.
# Las pruebas se agrupan en dos tipos (ver tipos_sf en la config):
#   trep   : treponémicas (TP-PA, quimioluminiscencia...)
#   notrep : no treponémicas (VDRL, USR, RPR)
#
# ⚠️ CONGÉNITA: criterio provisorio. En el recién nacido los anticuerpos
# pueden ser de la madre (se compara el título del bebé con el materno).
# Cuando la definición esté, conviene una función clasificar_sf_cg() aparte.
#
# Ejemplo:  clasificar_sf(SifilisEmbarazadas_caso, tipos = tipos_sf,
#                         cols_salida = cols_salida_sf)

clasificar_sf <- function(base_caso, tipos, cols_salida) {
  
  base_caso |>
    mutate(
      
      # PASO 1. RESUMEN ----------------------------------------------------
      # Resultado de cada tipo, en todas las muestras del caso
      trep   = resultado_grupo(base_caso, tipos$trep),
      notrep = resultado_grupo(base_caso, tipos$notrep),
      
      # Cuántos de los dos tipos dieron positivo (0, 1 o 2)
      n_tipos_positivos = (trep %in% "Positivo") + (notrep %in% "Positivo"),
      
      # PASO 2. CLASIFICACIÓN (el orden es la prioridad) -------------------
      clasificacion = case_when(
        # Los dos tipos positivos
        n_tipos_positivos == 2                        ~ "Confirmado",
        # Uno solo de los dos tipos positivo
        n_tipos_positivos == 1                        ~ "Probable",
        # El caso no tiene ninguna prueba cargada
        n_pruebas == 0                                ~ "Sin laboratorio",
        # Tiene pruebas negativas y ninguna positiva
        trep %in% "Negativo" | notrep %in% "Negativo" ~ "Sin pruebas reactivas",
        # Tiene pruebas, pero ningún resultado que se pueda leer
        # (No procesada, Sin dato, técnica fuera del diccionario...)
        TRUE                                          ~ "A revisar"
      )
    ) |>
    
    # PASO 3. SALIDA -------------------------------------------------------
  # id_evento_caso + las columnas elegidas en la config + lo que arma
  # esta función (estas últimas no se editan: son el resultado)
  select(id_evento_caso, all_of(cols_salida), n_pruebas,
         trep, notrep, n_tipos_positivos,
         clasificacion)
}



# =========================================================================
# VIH
# =========================================================================

# -------------------------------------------------------------------------
# clasificar_vih() ---------------------------------------------------------
# -------------------------------------------------------------------------
# Se usa igual para congénito y embarazadas.
# Criterio SIMPLIFICADO: no agrupa por técnica, mira TODAS las pruebas del
# caso juntas.
#
# ⚠️ No distingue tamizaje de confirmación ni excluye la serología en
# menores de 18 meses (anticuerpos maternos).
#
# Ejemplo:  clasificar_vih(VIHCongenito_caso, cols_salida = cols_salida_vih)

clasificar_vih <- function(base_caso, cols_salida) {
  
  # Todas las columnas de resultado simplificado, de todas las muestras
  celdas <- base_caso |> select(ends_with("_resultado_simple"))
  
  base_caso |>
    mutate(
      
      # PASO 1. RESUMEN ----------------------------------------------------
      # ¿Alguna prueba del caso dio cada resultado? (TRUE / FALSE)
      hay_positivo      = hay_valor(celdas, "Positivo"),
      hay_indeterminado = hay_valor(celdas, "Indeterminado"),
      hay_negativo      = hay_valor(celdas, "Negativo"),
      
      # PASO 2. CLASIFICACIÓN (el orden es la prioridad) -------------------
      clasificacion = case_when(
        # Un resultado positivo en cualquier prueba alcanza
        hay_positivo      ~ "Positivo",
        # El caso no tiene ninguna prueba cargada (va a clasificación manual)
        n_pruebas == 0    ~ "Sin laboratorio",
        # Sin positivos, con algún indeterminado
        hay_indeterminado ~ "Indeterminado",
        # Sin positivos ni indeterminados, con algún negativo
        hay_negativo      ~ "Negativo",
        # Tiene pruebas, pero ningún resultado que se pueda leer
        TRUE              ~ "Sin resultado"
      )
    ) |>
    
    # PASO 3. SALIDA -------------------------------------------------------
  # id_evento_caso + las columnas elegidas en la config + lo que arma
  # esta función (estas últimas no se editan: son el resultado)
  select(id_evento_caso, all_of(cols_salida), n_pruebas,
         hay_positivo, hay_indeterminado, hay_negativo,
         clasificacion)
}