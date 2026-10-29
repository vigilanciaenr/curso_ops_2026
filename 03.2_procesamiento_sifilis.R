# =============================================================================
# 03.2 PROCESAMIENTO SÍFILIS  — PARA COMPLETAR
# =============================================================================
#
# ✏️ Completá las partes marcadas con ✏️. El modelo es
#    03.1_funciones_chagas_ejemplo.R: tiene las mismas secciones, con la misma
#    numeración.

#
# QUÉ VAS A HACER
#   Lo mismo que en Chagas, con las dos bases de sífilis (congénita y en
#   embarazadas): limpiar, pasar a una fila por caso, clasificar y armar la
#   tabla final.
# =============================================================================



# 1. Paquetes ------------------------------------------------------------------
# ✏️ Cargá los paquetes que vas a usar. Podés copiar los del ejemplo o
#    cargarlos de a uno con library().





# 2. Archivos propios --------------------------------------------------------------
# Esta sección ya está hecha: es igual en los tres scripts.
#

source(here("configuracion_inicial", "configuracion.R"))  # ✏️ diccionarios y columnas
source(here("funciones", "funcion_multiregistro.R"))   # 🔒 reordenar_por_caso()
source(here("funciones", "funciones_clasificacion.R"))  # 🔒 clasificar_sf()...



# 3. Importación de sífilis -----------------------------------------------------------
# Importamos solo los archivos de sífilis: los de la carpeta data cuyo nombre
# Quedan dos bases: SifilisCongenito_curso y SifilisEmbarazadas_curso.





# ✏️ Mirá las dos bases: ¿qué columnas tienen? ¿hay columna "muestra" como en
#    Chagas? (pista: glimpse() o skim())




# 4. Limpieza ---------------------------------------------------------------------
# ✏️ Hacé la misma limpieza que en Chagas: nombres de
#    columnas, fechas y tildes. Podés copiar el bloque y cambiar los nombres
#    de las bases.
#
# ⚠️ Las bases limpias tienen que seguir llamándose SifilisCongenito_curso y
#    SifilisEmbarazadas_curso: con esos nombres las usa la sección 5.






# 5. De multirregistro a una fila por caso ---------------------------------------------


SifilisEmbarazadas_caso <- reordenar_por_caso(SifilisEmbarazadas_curso,
                                              cols_caso          = cols_caso_sf_emb,
                                              col_prueba         = col_prueba_sf,
                                              diccionario_prueba = tipo_por_determinacion_sf,
                                              patrones_resultado = patrones_resultado_sf,
                                              cols_resultado     = cols_resultado_sf,
                                              col_fecha_ref      = col_fecha_ref_sf,
                                              cols_muestra       = cols_muestra_sf)



# ✏️ Ahora congénita: copiá la de arriba y cambiá lo que haga falta.
#    La tabla tiene que llamarse SifilisCongenito_caso.

SifilisCongenito_caso <- reordenar_por_caso(SifilisCongenito_curso,
                                            cols_caso          = cols_caso_sf_cg,
                                            col_prueba         = col_prueba_sf,
                                            diccionario_prueba = tipo_por_determinacion_sf,
                                            patrones_resultado = patrones_resultado_sf,
                                            cols_resultado     = cols_resultado_sf,
                                            col_fecha_ref      = col_fecha_ref_sf,
                                            cols_muestra       = cols_muestra_sf)


# 6. Clasificación ----------------------------------------------------------------------
# A diferencia de Chagas, en sífilis la MISMA función sirve para las dos

clas_sf_cg  <- clasificar_sf(SifilisCongenito_caso,
                             tipos = tipos_sf)


clas_sf_emb <- clasificar_sf(SifilisEmbarazadas_caso,
                             tipos = tipos_sf)


# 7. Tabla final ------------------------------------------------------------------------
# ✏️ Armá la tabla como en el ejemplo (sección 7). Cambian los objetos (_sf),
#    conteo_clas_sf_cg y conteo_clas_sf_emb
# 7.1 Conteo de casos por clasificación ------------------------------------------------
#



# 7.2 Las dos bases lado a lado ----------------------------------------------------------
# nombres: orden_clas_sf y tabla_clas_sf


# ✏️ Uní los dos conteos, ordená las categorías y agregá la fila de total




# 7.3 Con formato gt -------------------------------------------------------------------------
# ✏️ Títulos para las columnas: "Sífilis congénita" y "Sífilis en embarazadas".
#    Notas para la tabla:
#    "Confirmado: prueba treponémica y no treponémica reactivas. Probable: solo un tipo reactivo."
#    "⚠️ Sífilis congénita: criterio provisorio, igual al de embarazadas."




