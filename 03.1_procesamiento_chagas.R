# =============================================================================
# 03.1 CHAGAS CON FUNCIONES — EJEMPLO RESUELTO
# =============================================================================
#
# 📖 Este script está completo: leelo y corrélo de arriba hacia abajo
#    (Ctrl + Enter línea por línea).
#    Es el modelo para 03.2_funciones_sifilis.R y 03.3_funciones_vih.R: los
#    tres tienen las mismas secciones, con la misma numeración.
#
#    Arranca de cero: importa las bases de nuevo, así que no hace falta
#    haber corrido 02.1_limpieza_chagas.R antes.
#
# CÓMO ESTÁ ARMADO EL PROYECTO
#   curso_ops_2026/
#   ├── curso_ops_2026.Rproj
#   ├── data/                             <- las bases
#   ├── funciones/
#   │   ├── funcion_multirregistro.R      🔒 reordenar_por_caso()
#   │   └── funciones_clasificacion.R     🔒 clasificar_...()
#   ├── configuracion.R                   ✏️ diccionarios y columnas de los 3 eventos
#   ├── 03.1_funciones_chagas_ejemplo.R   📖 ESTE
#   ├── 03.2_funciones_sifilis.R          ✏️ para completar
#   └── 03.3_funciones_vih.R              ✏️ para completar
#
#   📖 = para leer y correr
#   ✏️ = lo completás o editás vos
#   🔒 = ya está hecho: se usa, no se toca
#
# QUÉ HACE
#   Parte de las dos bases de Chagas (congénito y embarazadas), que vienen en
#   formato MULTIRREGISTRO (varias filas por caso: una por prueba), y termina
#   en una tabla con la clasificación de los casos de cada base.
#
#   Todos los objetos de Chagas terminan en _ch. Así no se pisan con los de
#   sífilis (_sf) y VIH (_vih) si corrés los tres scripts en la misma sesión.
# =============================================================================



# 1. Paquetes ------------------------------------------------------------------
# pacman::p_load() carga los paquetes y, si alguno falta, lo instala.
# pacman:: quiere decir "la función p_load() del paquete pacman": así se usa
# sin cargar pacman antes (pacman sí tiene que estar instalado).

pacman::p_load(
  rio,        # importar datos de cualquier formato
  here,       # rutas a partir de la carpeta del proyecto
  tidyverse,  # manejo de datos (dplyr, tidyr, stringr...) y gráficos
  lubridate,  # fechas
  janitor,    # limpiar nombres de columnas
  skimr,      # resumen completo de una base
  gt          # tablas con formato
)



# 2. Archivos propios --------------------------------------------------------------
# source() corre un archivo .R entero. Estos tres solo DEFINEN cosas: después
# de correrlos aparecen en el Environment (la config en "Values" y las
# funciones en "Functions"), pero ningún dato cambió todavía.
# here() arma la ruta desde la carpeta del proyecto:
#   here("funciones", "funcion_multirregistro.R")  ->  funciones/funcion_multirregistro.R


source(here("configuracion_inicial", "configuracion.R")) # ✏️ diccionarios y columnas
source(here("funciones", "funcion_multiregistro.R"))   # 🔒 reordenar_por_caso()
source(here("funciones", "funciones_clasificacion.R"))  # 🔒 clasificar_ch_cg(), clasificar_ch_emb()...



# 3. Importación de Chagas -----------------------------------------------------------
# Importamos solo los archivos de Chagas: los de la carpeta data cuyo nombre
# empieza con "Ch" (patron_archivos_ch, en la config).
#
#   list.files(..., pattern = )   -> lista los archivos que cumplen el patrón
#   full.names = TRUE             -> con la ruta completa, para poder abrirlos
#   import_list()                 -> importa todos esos archivos juntos
#   na.strings = c("", "NA")      -> las celdas vacías y los "NA" se leen como NA
#   list2env(envir = .GlobalEnv)  -> crea un objeto por archivo en el
#                                    Environment, con el nombre del archivo
#                                    (sin la extensión)

ChCongenito_curso   <- import(here("data", "ChCongenito_curso.csv"),   na.strings = c("", "NA"))
ChEmbarazadas_curso <- import(here("data", "ChEmbarazadas_curso.csv"), na.strings = c("", "NA"))

# Primera mirada: qué columnas tiene cada base, de qué tipo y cuántos vacíos
glimpse(ChCongenito_curso)
glimpse(ChEmbarazadas_curso)

skim(ChCongenito_curso)
skim(ChEmbarazadas_curso)



# 4. Limpieza ---------------------------------------------------------------------
# Tres pasos, iguales en las dos bases:
#   1. clean_names()  -> nombres en minúscula, sin tildes ni espacios
#                        ("Fecha de Apertura" -> "fecha_de_apertura")
#   2. fechas         -> a las columnas que empiezan con "fecha" y todavía son
#                        texto les aplica dmy() (día/mes/año -> fecha):
#                        across(starts_with("fecha") & where(is.character), dmy)
#   3. tildes         -> str_replace_all() reemplaza cada texto de la izquierda
#                        de arreglos_tildes_ch por el de la derecha

# Palabras rotas al importar: izquierda como aparece, derecha como queda
arreglos_tildes_ch <- c("d¿as" = "días",
                        "a¿os" = "años")

# 4.1 Congénito
ChCongenito_curso <- ChCongenito_curso |>
  clean_names() |>                                                     # 1. nombres
  mutate(across(starts_with("fecha") & where(is.character), dmy)) |>   # 2. fechas
  mutate(grupo_etario_diagnostico =                                    # 3. tildes
           str_replace_all(grupo_etario_diagnostico, arreglos_tildes_ch))

# 4.2 Embarazadas
ChEmbarazadas_curso <- ChEmbarazadas_curso |>
  clean_names() |>                                                     # 1. nombres
  mutate(across(starts_with("fecha") & where(is.character), dmy)) |>   # 2. fechas
  mutate(grupo_etario_diagnostico =                                    # 3. tildes
           str_replace_all(grupo_etario_diagnostico, arreglos_tildes_ch))

# Control: ¿las fechas quedaron como fecha (<date>)?
glimpse(ChCongenito_curso)



# 5. De multirregistro a una fila por caso ---------------------------------------------
# reordenar_por_caso() 🔒 recibe la base limpia (una fila por prueba) y
# devuelve UNA FILA POR CASO, con las pruebas de cada muestra en columnas:
# m1_fecha, m1_ELISA_resultado_simple, m1_HAI_resultado_simple, m2_fecha...
#
# Cada argumento es un objeto de configuracion.R (sección 1, Chagas).
# Entre congénito y embarazadas solo cambia cols_caso; el resto es igual.
#
# Si hay algo para revisar (resultados sin categoría, técnicas que no están
# en el diccionario), lo avisa en la consola con ⚠️.

ChCongenito_caso <- reordenar_por_caso(ChCongenito_curso,
                                       cols_caso          = cols_caso_ch_cg,
                                       col_prueba         = col_prueba_ch,
                                       diccionario_prueba = tecnicas_ch,
                                       patrones_resultado = patrones_resultado_ch,
                                       cols_resultado     = cols_resultado_ch,
                                       cols_muestra       = cols_muestra_ch,
                                       col_fecha_ref      = col_fecha_ref_ch)

ChEmbarazadas_caso <- reordenar_por_caso(ChEmbarazadas_curso,
                                         cols_caso          = cols_caso_ch_emb,
                                         col_prueba         = col_prueba_ch,
                                         diccionario_prueba = tecnicas_ch,
                                         patrones_resultado = patrones_resultado_ch,
                                         cols_resultado     = cols_resultado_ch,
                                         cols_muestra       = cols_muestra_ch,
                                         col_fecha_ref      = col_fecha_ref_ch)

# Para mirar las tablas por caso: View(ChCongenito_caso)



# 6. Clasificación ----------------------------------------------------------------------
# Las reglas están en funciones/funciones_clasificacion.R 🔒. El resultado va
# a una tabla NUEVA (clas_...): la tabla por caso no se toca.
#
# Chagas tiene una función para cada base: en congénito importa la edad del
# bebé, porque la serología recién cuenta desde meses_corte_ch meses (antes
# puede detectar anticuerpos de la madre).

clas_ch_cg <- clasificar_ch_cg(ChCongenito_caso,
                               grupos             = grupos_ch,
                               estadio_confirmado = estadio_confirmado_ch,
                               estadio_descartado = estadio_descartado_ch,
                               meses_corte        = meses_corte_ch,
                               col_nacimiento     = col_fecha_nacimiento_ch,
                               cols_salida = cols_salida_ch)

clas_ch_emb <- clasificar_ch_emb(ChEmbarazadas_caso, grupos = grupos_ch, cols_salida = cols_salida_ch)




# 7. Tabla final ------------------------------------------------------------------------

# 7.1 Conteo de casos por clasificación ------------------------------------------------
# count() cuenta cuántos casos hay en cada categoría; name = le pone nombre a
# la columna del conteo. Cada base con sus propios nombres (n_cg / n_emb)
# para después ponerlas lado a lado.

conteo_clas_ch_cg <- clas_ch_cg |>
  count(clasificacion, name = "n_cg") |>
  mutate(pct_cg = n_cg / sum(n_cg))

conteo_clas_ch_emb <- clas_ch_emb |>
  count(clasificacion, name = "n_emb") |>
  mutate(pct_emb = n_emb / sum(n_emb))



# 7.2 Las dos bases lado a lado ----------------------------------------------------------
# Orden en que se muestran las categorías. Si agregás una en la
# clasificación, sumala acá.
orden_clas_ch <- c("Confirmado", "Sospechoso", "Descartado",
                   "Sin laboratorio", "A revisar")

# full_join() conserva todas las categorías aunque estén en una sola base
# (ahí queda NA, que pasamos a 0). arrange(match()) ordena según orden_clas_ch.
tabla_clas_ch <- full_join(conteo_clas_ch_cg, conteo_clas_ch_emb, by = "clasificacion") |>
  mutate(across(c(n_cg, pct_cg, n_emb, pct_emb), ~ replace_na(.x, 0))) |>
  arrange(match(clasificacion, orden_clas_ch))

# Fila de total: summarise() suma cada columna y bind_rows() la pega abajo
tabla_clas_ch <- tabla_clas_ch |>
  bind_rows(tabla_clas_ch |>
              summarise(clasificacion = "Total",
                        across(c(n_cg, pct_cg, n_emb, pct_emb), sum)))

tabla_clas_ch


# 7.3 Con formato gt -------------------------------------------------------------------------
tabla_final_clas_ch <- tabla_clas_ch |>
  gt() |>
  tab_header(title    = "Clasificación final de los casos de Chagas",
             subtitle = "Casos notificados (una fila por id_evento_caso)") |>
  tab_spanner(label = "Chagas congénito",      columns = c(n_cg, pct_cg)) |>
  tab_spanner(label = "Chagas en embarazadas", columns = c(n_emb, pct_emb)) |>
  cols_label(clasificacion = "Clasificación",
             n_cg = "Casos", pct_cg = "%", n_emb = "Casos", pct_emb = "%") |>
  fmt_percent(columns = c(pct_cg, pct_emb), decimals = 1) |>
  tab_style(style     = cell_text(weight = "bold"),
            locations = cells_body(rows = clasificacion == "Total")) |>
  tab_source_note("Confirmado: método directo positivo, o 2 o más grupos de serología positivos (en congénito, desde los 10 meses).") |>
  tab_source_note("Sospechoso: solo congénito; menor de 10 meses sin método directo positivo.") |>
  tab_source_note("⚠️ Congénito: sin fecha de nacimiento, la edad se aproxima con la fecha de apertura.")

tabla_final_clas_ch
