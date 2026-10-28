# =============================================================================
# 03.3 VIH CON FUNCIONES — PARA COMPLETAR
# =============================================================================
#
# ✏️  QUÉ VAS A HACER
#   Lo mismo que en Chagas y sífilis, con las dos bases de VIH (congénito y
#   en embarazadas).
# =============================================================================



# 1. Paquetes ------------------------------------------------------------------
# ✏️





# 2. Archivos propios --------------------------------------------------------------
# Esta sección ya está hecha: es igual en los tres scripts.


source(here("configuracion_inicial", "configuracion.R")) # ✏️ diccionarios y columnas
source(here("funciones", "funcion_multiregistro.R"))   # 🔒 reordenar_por_caso()
source(here("funciones", "funciones_clasificacion.R"))  # 🔒 clasificar_vih()...



# 3. Importación de VIH ---------------------------------------------------------------
# Igual que en Chagas: un import() por archivo, con el mismo nombre del archivo.
# Quedan dos bases: VIHCongenito_curso y VIHEmbarazadas_curso



# ✏️ Mirá las dos bases.




# 4. Limpieza ---------------------------------------------------------------------
# ✏️ Nombres de columnas, fechas y tildes, en las dos bases.
#    Las bases limpias tienen que seguir llamándose VIHCongenito_curso y
#    VIHEmbarazadas_curso.





# 5. De multirregistro a una fila por caso ---------------------------------------------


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





# 6. Clasificación ----------------------------------------------------------------------


clas_vih_cg  <- clasificar_vih(VIHCongenito_caso)

clas_vih_emb <- clasificar_vih(VIHEmbarazadas_caso)


# 7. Tabla final ------------------------------------------------------------------------
# ✏️ Conteo por clasificación, las dos bases lado a lado con fila de total,
#    y la tabla con formato gt.




