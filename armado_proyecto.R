# =============================================================================
#  Proyecto de seguimiento
# =============================================================================
#
# CÓMO ESTÁ ARMADO EL PROYECTO
#   mi_proyecto/
#   ├── data/                          <- las bases
#   ├── configuracion.R            <- ✏️ SE EDITA: diccionarios y columnas
#   ├── funcion_multirregistro.R   <- 🔒 NO se edita
#   └── funciones_clasificacion.R  <- 🔒 NO se edita
#   └── Armado de proyecto.R                     <- ✏️ ESTE: lo completás vos
#
#   ✏️ = lo completás vos     🔒 = ya está hecho, solo se usa


# 1. Paquetes ------------------------------------------------------------------
# Cargá los paquetes que necesitás para tu trabajo, de a uno con library()
# o todos juntos con pacman::p_load().
# ✏️




# 2. Archivos propios (source) ---------------------------------------------------
# source() corre un archivo .R entero. Estos dos solo DEFINEN funciones:
# después de correrlos las vas a ver en el Environment, en "Functions".
# Todavía no cambia ningún dato.

source("diccionarios.R")             # 🔒
source("funcion_multirregistro.R")   # 🔒
source("funciones_clasificacion.R")  # 🔒


# 3. Importación -------------------------------------------------------------------
# Recordá que al importar ya podés indicar qué valores leer como NA.
# ✏️






# 4. Limpieza --------------------------------------------------------------------
# Tené en cuenta el formato de los datos (fechas), los caracteres especiales,
# la simplificación de los nombres de columnas, etc.
# ✏️








# 5. De multirregistro a una fila por caso -------------------------------------------
# reordenar_por_caso() 🔒 — completá cada argumento con el objeto de la config

# --------- CHAGAS ----------------
ChCongenito_caso <- reordenar_por_caso(ChCongenito_curso,
                                       cols_caso          = cols_caso_ch_cg,
                                       col_prueba         = col_prueba_ch,
                                       diccionario_prueba = tecnicas_ch,
                                       patrones_resultado = patrones_resultado_ch,
                                       cols_resultado     = cols_resultado_ch,
                                       cols_muestra       = cols_muestra_ch)

ChEmbarazadas_caso <- reordenar_por_caso(ChEmbarazadas_curso,
                                         cols_caso          = cols_caso_ch_emb,
                                         col_prueba         = col_prueba_ch,
                                         diccionario_prueba = tecnicas_ch,
                                         patrones_resultado = patrones_resultado_ch,
                                         cols_resultado     = cols_resultado_ch,
                                         cols_muestra       = cols_muestra_ch)


# --------- SIFILIS ----------------

SifilisEmbarazadas_caso <- reordenar_por_caso(SifilisEmbarazadas_curso,
                                              cols_caso          = cols_caso_sf_emb,
                                              col_prueba         = col_prueba_sf,
                                              diccionario_prueba = tipo_por_determinacion_sf,
                                              patrones_resultado = patrones_resultado_sf,
                                              cols_resultado     = cols_resultado_sf,
                                              cols_muestra       = cols_muestra_sf,
                                              pruebas_fijas      = pruebas_fijas_sf)



SifilisCongenito_caso <- reordenar_por_caso(SifilisCongenito_curso,
                                            cols_caso          = cols_caso_sf_cg,
                                            col_prueba         = col_prueba_sf,
                                            diccionario_prueba = tipo_por_determinacion_sf,
                                            patrones_resultado = patrones_resultado_sf,
                                            cols_resultado     = cols_resultado_sf,
                                            cols_muestra       = cols_muestra_sf,
                                            pruebas_fijas      = pruebas_fijas_sf)

# --------- VIH ----------------

VIHEmbarazadas_caso <- reordenar_por_caso(VIHEmbarazadas_curso,
                                          cols_caso          = cols_caso_vih_emb,
                                          col_prueba         = col_prueba_vih,
                                          diccionario_prueba = tecnicas_vih,
                                          patrones_resultado = patrones_resultado_vih,
                                          cols_resultado     = cols_resultado_vih,
                                          cols_muestra       = cols_muestra_vih)


VIHCongenito_caso <- reordenar_por_caso(VIHCongenito_curso,
                                        cols_caso          = cols_caso_vih_cg,
                                        col_prueba         = col_prueba_vih,
                                        diccionario_prueba = tecnicas_vih,
                                        patrones_resultado = patrones_resultado_vih,
                                        cols_resultado     = cols_resultado_vih,
                                        cols_muestra       = cols_muestra_vih)


# 6. Clasificación ---------------------------------------------------------------------
# clasificar_____() 🔒 — devuelve una tabla NUEVA con la clasificación

#---------  CHAGAS-----------------------------

clas_ch_cg <- clasificar_ch_cg(ChCongenito_caso,
                               grupos             = grupos_ch,
                               estadio_confirmado = estadio_confirmado_ch,
                               estadio_descartado = estadio_descartado_ch,
                               meses_corte        = meses_corte_ch,
                               col_nacimiento     = col_fecha_nacimiento_ch)

clas_ch_emb <- clasificar_ch_emb(ChEmbarazadas_caso, grupos = grupos_ch)


#---------  SIFILIS-----------------------------

clas_sf_cg  <- clasificar_sf(SifilisCongenito_caso,
                             tipos = tipos_sf)

clas_sf_emb <- clasificar_sf(SifilisEmbarazadas_caso,
                             tipos = tipos_sf)


#--------  VIH-----------------------------


clas_vih_cg  <- clasificar_vih(VIHCongenito_caso)

clas_vih_emb <- clasificar_vih(VIHEmbarazadas_caso)




# 7. Tablas con totales -----------------------------------------------------------------
# ✏️ (pista: count())





