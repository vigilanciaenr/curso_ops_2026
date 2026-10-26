# =========================================================================
# FUNCIONES DE CLASIFICACIÓN
# Una por evento: cada evento tiene su propia definición de caso.
# =========================================================================
#
# CÓMO SE USA ESTE ARCHIVO
#   Se carga desde el script de análisis con
#     source(here("R", "funciones_clasificacion.R"))
#   Solo DEFINE funciones; no toca ningún dato.
#
#   Las funciones no buscan los criterios por su cuenta: se los pasás al
#   llamarlas (grupos = grupos_ch, etc.), así en el análisis se ve con qué
#   criterio se clasificó. Los criterios se editan en configuracion.R.
#
# QUÉ HAY ACÁ
#   resultado_grupo()     -> ayuda: resultado de un grupo de pruebas por caso
#   clasificar_ch_emb()   -> Chagas en embarazadas
#   clasificar_ch_cg()    -> Chagas congénito (le suma la edad)
#   clasificar_sf()       -> Sífilis (congénito y embarazadas)
#   clasificar_vih()      -> VIH (congénito y embarazadas)
#
# TODAS
#   - Trabajan sobre la tabla de una fila por caso (la que devuelve
#     reordenar_por_caso), así lo que se cuenta son casos.
#   - Miran las columnas que terminan en "_resultado_simple".
#   - Devuelven una tabla NUEVA, con una fila por caso y solo las columnas
#     de la clasificación. La tabla por caso no se toca.
#   - En el case_when() final, el orden es la jerarquía: cada caso se queda
#     con la PRIMERA condición que cumple.
# =========================================================================



# -------------------------------------------------------------------------
# resultado_grupo() --------------------------------------------------------
# -------------------------------------------------------------------------
# Para cada caso, el resultado de un GRUPO de pruebas, en todas sus muestras:
#   - "Positivo" si alguna celda del grupo dice Positivo
#   - "Negativo" si ninguna dice Positivo y alguna dice Negativo
#   - NA         si el caso no tiene ninguna prueba del grupo
#
#   base_caso : tabla por caso
#   pruebas   : nombres de las pruebas del grupo, como quedaron en las
#               columnas (c("ELISA", "QL") o "Treponemica")
#
# Cómo funciona:
#   ends_with("_ELISA_resultado_simple") toma m1_ELISA_resultado_simple,
#   m2_ELISA_resultado_simple... (ignore.case = FALSE: respeta mayúsculas).
#   str_detect() y no ==, por las celdas unidas con ";" ("Negativo;Positivo").
#   rowSums(..., na.rm = TRUE) cuenta cuántos TRUE hay en cada fila
#   (TRUE vale 1; las celdas vacías no cuentan). > 0 = "al menos uno".
#
# Ejemplo:  resultado_grupo(ChEmbarazadas_caso, c("ELISA", "QL", "ECLIA"))

resultado_grupo <- function(base_caso, pruebas) {
  
  celdas <- base_caso |>
    select(ends_with(paste0("_", pruebas, "_resultado_simple"), ignore.case = FALSE))
  
  # Si el grupo no tiene ninguna columna en esta base, todo queda NA
  if (ncol(celdas) == 0) return(rep(NA_character_, nrow(base_caso)))
  
  hay_positivo <- rowSums(mutate(celdas, across(everything(), ~ str_detect(.x, "Positivo"))),
                          na.rm = TRUE) > 0
  hay_negativo <- rowSums(mutate(celdas, across(everything(), ~ str_detect(.x, "Negativo"))),
                          na.rm = TRUE) > 0
  
  case_when(
    hay_positivo ~ "Positivo",   # el orden importa: un positivo gana
    hay_negativo ~ "Negativo",
    TRUE         ~ NA_character_
  )
}



# =========================================================================
# CHAGAS
# =========================================================================
#
# Se cuentan GRUPOS de serología, no técnicas (ver grupos_ch en la config).
#   (sero1 %in% "Positivo") da TRUE/FALSE; al sumar, TRUE vale 1.
#   Usamos %in% y no == porque con NA, == da NA y la suma entera daría NA.


# -------------------------------------------------------------------------
# clasificar_ch_emb() ------------------------------------------------------
# -------------------------------------------------------------------------
# CRITERIO
#   - Confirmado      : algún método directo positivo, o
#                       dos o más grupos de serología distintos positivos
#   - Descartado      : dos o más grupos de serología distintos negativos
#   - Sin laboratorio : el caso no tiene ninguna prueba
#   - A revisar       : todo lo demás (una sola serología, sin resultado...)
#
# Ejemplo:  clasificar_ch_emb(ChEmbarazadas_caso, grupos = grupos_ch)

clasificar_ch_emb <- function(base_caso, grupos) {
  base_caso |>
    mutate(
      directo = resultado_grupo(base_caso, grupos$directo),
      sero1   = resultado_grupo(base_caso, grupos$sero1),
      sero2   = resultado_grupo(base_caso, grupos$sero2),
      sero3   = resultado_grupo(base_caso, grupos$sero3),
      n_sero_pos = (sero1 %in% "Positivo") + (sero2 %in% "Positivo") + (sero3 %in% "Positivo"),
      n_sero_neg = (sero1 %in% "Negativo") + (sero2 %in% "Negativo") + (sero3 %in% "Negativo"),
      
      clasificacion = case_when(
        directo %in% "Positivo" ~ "Confirmado",
        n_sero_pos >= 2         ~ "Confirmado",
        n_sero_neg >= 2         ~ "Descartado",
        n_pruebas == 0          ~ "Sin laboratorio",
        TRUE                    ~ "A revisar"
      )
    ) |>
    select(id_evento_caso, n_pruebas, directo, sero1, sero2, sero3,
           n_sero_pos, n_sero_neg, clasificacion)
}


# -------------------------------------------------------------------------
# clasificar_ch_cg() -------------------------------------------------------
# -------------------------------------------------------------------------
# Igual que embarazadas, más la EDAD: en un bebé la serología solo cuenta
# desde `meses_corte` meses (antes puede detectar anticuerpos de la madre).
#
# CÓMO SE CALCULA LA EDAD
#   Se cuentan `meses_corte` meses desde una FECHA DE REFERENCIA y se mira si
#   la última muestra es de esa fecha o posterior.
#   - Si la base tiene fecha de nacimiento (col_nacimiento en la config),
#     la referencia es el nacimiento: es la edad real.
#   - Si no la tiene, o a ese caso le falta, la referencia es la fecha de
#     apertura (APROXIMACIÓN):
#       · funciona bien en NEONATOS, que se notifican casi al nacer;
#       · ⚠️ en posneonatos y mayores de 1 año SUBESTIMA la edad: pueden
#         quedar "Sospechoso" casos cuya serología sí cuenta (nunca se
#         equivoca hacia el "Sí"). El análisis tiene un control para eso.
#   La columna origen_fecha dice, caso por caso, qué fecha se usó.
#
# CRITERIO
#   - Confirmado      : estadio clínico positivo, o directo positivo (a
#                       cualquier edad), o edad >= corte con 2 o más grupos
#                       de serología positivos
#   - Descartado      : estadio clínico negativo, o edad >= corte con 2 o
#                       más grupos de serología negativos
#   - Sin laboratorio : el caso no tiene ninguna prueba
#   - Sospechoso      : menor del corte sin directo positivo (en seguimiento)
#   - A revisar       : todo lo demás
#
# ARGUMENTOS
#   base_caso          : tabla por caso (ChCongenito_caso)
#   grupos             : grupos_ch
#   estadio_confirmado : estadio_confirmado_ch
#   estadio_descartado : estadio_descartado_ch
#   meses_corte        : meses_corte_ch
#   col_nacimiento     : col_fecha_nacimiento_ch. Vacío, c(), si la base no
#                        tiene fecha de nacimiento.

clasificar_ch_cg <- function(base_caso, grupos,
                             estadio_confirmado, estadio_descartado,
                             meses_corte, col_nacimiento = c()) {
  
  # Fecha de la última muestra de cada caso: la más reciente de sus columnas
  # m1_fecha, m2_fecha...
  #   matches("^m\\d+_fecha$") -> las columnas m1_fecha, m2_fecha...
  #   pmax(..., na.rm = TRUE)  -> en cada fila, la fecha más grande
  #   do.call(pmax, ...)       -> le pasa a pmax() todas esas columnas juntas
  fechas <- base_caso |> select(matches("^m\\d+_fecha$"))
  if (ncol(fechas) == 0) {
    fecha_ultima_muestra <- as.Date(rep(NA, nrow(base_caso)))
  } else {
    fecha_ultima_muestra <- do.call(pmax, c(fechas, na.rm = TRUE))
  }
  
  # Fecha de nacimiento de cada caso. Si la base no la tiene, queda NA en
  # todos los casos y se usa la apertura.
  #   length(col_nacimiento) == 0 -> col_nacimiento está vacío, c()
  if (length(col_nacimiento) == 0) {
    nacimiento <- as.Date(rep(NA, nrow(base_caso)))
  } else {
    nacimiento <- base_caso[[col_nacimiento]]
  }
  
  base_caso |>
    mutate(
      fecha_ultima_muestra = fecha_ultima_muestra,
      
      # Fecha de referencia: el nacimiento si está; si no, la apertura.
      # coalesce() = "el primer valor que no sea NA".
      fecha_referencia = coalesce(nacimiento, fecha_apertura),
      origen_fecha     = if_else(is.na(nacimiento), "Apertura", "Nacimiento"),
      
      # Edad: ¿la última muestra es posterior al corte?
      # %m+% suma meses sin pasarse de mes (31/01 + 1 mes = 28/02).
      fecha_corte = fecha_referencia %m+% months(meses_corte),
      mayor_corte = case_when(
        fecha_ultima_muestra >= fecha_corte ~ "Sí",
        fecha_ultima_muestra <  fecha_corte ~ "No",
        TRUE                                ~ "No se sabe"   # sin fecha de muestra
      ),
      
      # Grupos (igual que en embarazadas)
      directo = resultado_grupo(base_caso, grupos$directo),
      sero1   = resultado_grupo(base_caso, grupos$sero1),
      sero2   = resultado_grupo(base_caso, grupos$sero2),
      sero3   = resultado_grupo(base_caso, grupos$sero3),
      n_sero_pos = (sero1 %in% "Positivo") + (sero2 %in% "Positivo") + (sero3 %in% "Positivo"),
      n_sero_neg = (sero1 %in% "Negativo") + (sero2 %in% "Negativo") + (sero3 %in% "Negativo"),
      
      clasificacion = case_when(
        estadio_clinico %in% estadio_confirmado ~ "Confirmado",
        estadio_clinico %in% estadio_descartado ~ "Descartado",
        directo %in% "Positivo"                 ~ "Confirmado",
        mayor_corte == "Sí" & n_sero_pos >= 2   ~ "Confirmado",
        mayor_corte == "Sí" & n_sero_neg >= 2   ~ "Descartado",
        n_pruebas == 0                          ~ "Sin laboratorio",
        mayor_corte == "No"                     ~ "Sospechoso",
        TRUE                                    ~ "A revisar"
      )
    ) |>
    select(id_evento_caso, grupo_etario_diagnostico, estadio_clinico, n_pruebas,
           origen_fecha, fecha_referencia, fecha_corte, fecha_ultima_muestra, mayor_corte,
           directo, sero1, sero2, sero3, n_sero_pos, n_sero_neg,
           clasificacion, clasificacion_manual_del_caso)
}



# =========================================================================
# SÍFILIS
# =========================================================================

# -------------------------------------------------------------------------
# clasificar_sf() ----------------------------------------------------------
# -------------------------------------------------------------------------
# Se usa igual para congénito y embarazadas.
#
# CRITERIO
#   - Confirmado            : treponémica Y no treponémica positivas
#   - Probable              : solo uno de los dos tipos positivo
#   - Sin laboratorio       : ninguna prueba cargada
#   - Sin pruebas reactivas : tiene pruebas negativas y ninguna positiva
#   - A revisar             : tiene pruebas, pero ningún resultado que se
#                             pueda leer (No procesada, Sin dato, SinPrueba...)
#
# ⚠️ CONGÉNITO: criterio provisorio. En el recién nacido los anticuerpos
# pueden ser de la madre (se compara el título del bebé con el materno).
# Cuando la definición esté, conviene una función clasificar_sf_cg() aparte.
#
# Ejemplo:  clasificar_sf(SifilisEmbarazadas_caso, tipos = tipos_sf)

clasificar_sf <- function(base_caso, tipos) {
  base_caso |>
    mutate(
      trep   = resultado_grupo(base_caso, tipos$trep),
      notrep = resultado_grupo(base_caso, tipos$notrep),
      n_tipos_positivos = (trep %in% "Positivo") + (notrep %in% "Positivo"),
      
      clasificacion = case_when(
        n_tipos_positivos == 2                            ~ "Confirmado",
        n_tipos_positivos == 1                            ~ "Probable",
        n_pruebas == 0                                    ~ "Sin laboratorio",
        trep %in% "Negativo" | notrep %in% "Negativo"     ~ "Sin pruebas reactivas",
        TRUE                                              ~ "A revisar"
      )
    ) |>
    select(id_evento_caso, n_pruebas, trep, notrep, n_tipos_positivos,
           clasificacion, clasificacion_manual_del_caso)
}



# =========================================================================
# VIH
# =========================================================================

# -------------------------------------------------------------------------
# clasificar_vih() ---------------------------------------------------------
# -------------------------------------------------------------------------
# Se usa igual para congénito y embarazadas.
# Mira TODAS las pruebas del caso, sin agrupar por técnica.
#
# CRITERIO (simplificado)
#   - Positivo        : al menos un resultado positivo (cualquier técnica)
#   - Sin laboratorio : ninguna prueba cargada (va a clasificación manual)
#   - Indeterminado   : sin positivos, con algún indeterminado
#   - Negativo        : sin positivos ni indeterminados, con algún negativo
#   - Sin resultado   : tiene pruebas, pero ningún resultado clasificable
#
# ⚠️ No excluye la serología en menores de 18 meses (anticuerpos maternos).
#
# Ejemplo:  clasificar_vih(VIHCongenito_caso)

clasificar_vih <- function(base_caso) {
  
  # Todas las columnas de resultado simplificado, de todas las muestras
  celdas <- base_caso |> select(ends_with("_resultado_simple"))
  
  # ¿Alguna celda del caso dice `valor`? (TRUE / FALSE)
  hay <- function(valor) {
    if (ncol(celdas) == 0) return(rep(FALSE, nrow(base_caso)))
    rowSums(mutate(celdas, across(everything(), ~ str_detect(.x, valor))),
            na.rm = TRUE) > 0
  }
  
  base_caso |>
    mutate(
      hay_positivo      = hay("Positivo"),
      hay_indeterminado = hay("Indeterminado"),
      hay_negativo      = hay("Negativo"),
      
      clasificacion = case_when(
        hay_positivo      ~ "Positivo",
        n_pruebas == 0    ~ "Sin laboratorio",
        hay_indeterminado ~ "Indeterminado",
        hay_negativo      ~ "Negativo",
        TRUE              ~ "Sin resultado"
      )
    ) |>
    select(id_evento_caso, n_pruebas, hay_positivo, hay_indeterminado,
           hay_negativo, clasificacion, clasificacion_manual_del_caso)
}