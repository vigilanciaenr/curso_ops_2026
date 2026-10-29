# ========================================================================
# CONFIGURACIÓN
# Todo lo que se EDITA está acá: diccionarios, columnas y criterios de los
# tres eventos. Los archivos de la carpeta funciones/ no se tocan.
# =========================================================================
#
# CÓMO SE USA
#   Se carga desde cada script de análisis con
#     source(here("configuracion.R"))
#   Solo crea objetos (vectores y listas). No toca ningún dato.
#
# CÓMO ESTÁ ORDENADO
#   1. Chagas   (objetos que terminan en _ch)
#   2. Sífilis  (objetos que terminan en _sf)
#   3. VIH      (objetos que terminan en _vih)
#   Cada evento tiene las mismas partes, en el mismo orden:
#     a. Diccionarios (técnica y resultado)
#     b. Columnas que se usan (caso, muestra, prueba, resultado, salida)
#     c. Criterios de clasificación (VIH no tiene: su criterio no se edita)
#   Así se pueden comparar los tres eventos parte por parte.
#
# CÓMO SE EDITA
#   - Vector con nombres (diccionario):  c("como viene en la base" = "valor nuevo")
#     Lo de la izquierda tiene que coincidir EXACTO con la base (tildes y
#     mayúsculas incluidas).
#   - Lista de columnas:  c("columna_1", "columna_2")
#     Para sacar una columna, borrala de la lista; para sumarla, agregala
#     entre comillas y separada por coma.
#   - Patrón de resultado:  "^(valor1|valor2)"
#       ^  = "empieza con"
#       |  = "o"
#     "^(Reactivo|Detectable)" encuentra "Reactivo", "Reactivo 8 dils" y
#     "Detectable", pero no "No reactivo" (no empieza con "Reactivo").
# =========================================================================





# =========================================================================
# 1. CHAGAS (_ch)
# =========================================================================


# 1a. Diccionarios ----------------------------------------------------------

# Técnica -> nombre corto (va a ser parte del nombre de columna: m1_HAI_...)
# Una técnica que no esté acá conserva su nombre largo.
tecnicas_ch <- c(
  "PCR"                                 = "PCR",
  "ELISA"                               = "ELISA",
  "Quimioluminiscencia"                 = "QL",
  "Hemoaglutinación Indirecta (HAI)"    = "HAI",
  "Microhematocrito"                    = "MH",
  "Microstrout"                         = "Microstrout",
  "Micrométodo"                         = "Micrometodo",
  "Gota fresca"                         = "GotaFresca",
  "InmunoFluorescencia Indirecta (IFI)" = "IFI",
  "Electroquimioluminiscencia"          = "ECLIA"
)

# Resultado -> resultado_simple.
#   Izquierda: la categoría. Derecha: el patrón que la reconoce.
#   Se prueban EN ESTE ORDEN: los negativos van primero para que
#   "No reactivo" no se lea como "Reactivo".
#   Lo que no entre en ningún patrón queda "REVISAR".
patrones_resultado_ch <- c(
  "Negativo"      = "^(Negativo|No detectable|No reactivo|Ausencia)",  # ⚠️ Ausencia: a confirmar
  "Positivo"      = "^(Positivo|Detectable|Reactivo)",
  "Indeterminado" = "^(Indeterminado|En estudio)",                     # ⚠️ En estudio: a decidir
  "No procesada"  = "^No procesada"
)


# 1b. Columnas que se usan ----------------------------------------------------

#   FECHA DE NACIMIENTO (solo congénito) ----------------------------------
# Se usa para saber si el bebé tenía 10 meses o más en la última muestra.
#   - Si tu base NO la tiene: dejalo vacío, c(). La edad se aproxima con la
#     fecha de apertura.
#   - Si tu base SÍ la tiene: escribí el nombre de la columna (como queda
#     después de clean_names()), por ejemplo:
#       col_fecha_nacimiento_ch <- "fecha_nacimiento"
#     Es el ÚNICO cambio: la columna pasa sola a la tabla por caso (porque
#     está incluida en cols_caso_ch_cg, abajo) y la clasificación la usa.
#     Si a algún caso le falta la fecha, para ese caso se usa la apertura.
col_fecha_nacimiento_ch <- c()

# Variables del CASO (un solo valor por caso). Si alguna cambia dentro de un
# mismo caso, reordenar_por_caso() frena y dice cuál: sacala de la lista.
cols_caso_ch_cg <- c(
  "nro_doc", "sexo_legal", "edad_diagnostico", "grupo_etario_diagnostico",
  "departamento_residencia", 
  "evento", "fecha_apertura", "fecha_consulta", "establecimiento_de_carga",
  "clasificacion_manual_del_caso", "estadio_clinico", "tratamiento",
  "dni_del_responsable_a_cargo",
  col_fecha_nacimiento_ch    # no se toca: si está vacío, no agrega nada
)

# ⚠️ Arranca igual que congénito: ajustala con el control de embarazadas
cols_caso_ch_emb <- c(
  "nro_doc", "sexo_legal", "edad_diagnostico", "grupo_etario_diagnostico",
  "departamento_residencia", 
  "evento", "fecha_apertura", "fecha_consulta", "establecimiento_de_carga",
  "clasificacion_manual_del_caso", "estadio_clinico", "tratamiento",
  "dni_del_responsable_a_cargo")

# Columnas que, junto con la fecha, definen una MUESTRA.
# En Chagas el mismo día se puede tomar suero y sangre entera: son dos muestras.
cols_muestra_ch <- c("muestra")

# Columna de la base que dice qué prueba es. Se traduce con tecnicas_ch y
# da el nombre de las columnas de cada muestra (m1_ELISA_...)
col_prueba_ch <- "tecnica"

# Datos que se guardan de cada prueba ("resultado_simple" no se puede sacar).
cols_resultado_ch <- c("resultado_simple")


# Elegir la fecha para calcular los indicadores
col_fecha_ref_ch  <- "fecha_apertura"

# Columnas del caso que se suman a la tabla de clasificación (las dos bases).
# Tienen que existir en la tabla por caso: las de cols_caso_ch_cg Y
# cols_caso_ch_emb, más fecha_ref (la arma reordenar_por_caso()).
cols_salida_ch <- c("fecha_ref", "departamento_residencia",
                    "clasificacion_manual_del_caso", "nro_doc", "dni_del_responsable_a_cargo")



# 1c. Criterios de clasificación ----------------------------------------------

# Grupos de técnicas (con los nombres CORTOS de tecnicas_ch).
# Se cuentan GRUPOS de serología, no técnicas: ELISA + QL positivos son el
# mismo grupo y cuentan como UNA serología positiva.
# list() guarda varios vectores juntos; cada uno se saca con $:
#   grupos_ch$directo -> c("PCR", "MH", ...)
grupos_ch <- list(
  directo = c("PCR", "MH", "Microstrout", "Micrometodo", "GotaFresca"),
  sero1   = c("HAI"),
  sero2   = c("ELISA", "QL", "ECLIA"),
  sero3   = c("IFI")
)

# Solo congénito: textos de estadio_clinico que ya definen el caso.
# ⚠️ Tienen que coincidir EXACTO: revisalos con count(ChCongenito_caso, estadio_clinico)
estadio_confirmado_ch <- c("Diagnóstico positivo por parasitología constatado",
                           "Diagnóstico positivo por 2 técnicas serológicas")
estadio_descartado_ch <- c("Serología negativa por 2 técnicas a partir de 10 m")

# Solo congénito: desde qué edad (en meses) cuenta la serología del bebé
# (antes puede detectar anticuerpos de la madre)
meses_corte_ch <- 10





# =========================================================================
# 2. SÍFILIS (_sf)
# =========================================================================


# 2a. Diccionarios ----------------------------------------------------------

# Técnica -> tipo de prueba.
# Para clasificar importa si la prueba es treponémica o no. Lo decide la
# TÉCNICA: VDRL, USR y RPR son no treponémicas; las demás, treponémicas.
# Los nombres de la izquierda tienen que coincidir EXACTO con la base
# (espacios incluidos: "FTA - Abs"). Si aparece una técnica nueva, la función
# avisa en la consola y hay que sumarla acá.
# "NoTreponemica" va sin "_" a propósito: si fuera "No_Treponemica", su
# columna también terminaría en "_Treponemica" y se mezclarían los grupos.
tipo_por_tecnica_sf <- c(
  "VDRL"                       = "NoTreponemica",
  "USR"                        = "NoTreponemica",
  "RPR"                        = "NoTreponemica",
  "EIA"                        = "Treponemica",
  "EIA-IgG"                    = "Treponemica",
  "Electroquimioluminiscencia" = "Treponemica",
  "FTA - Abs"                  = "Treponemica",
  "Inmunocromatografía"        = "Treponemica",
  "Métodos Rápidos"            = "Treponemica",
  "Quimioluminiscencia"        = "Treponemica",
  "TP-HA"                      = "Treponemica",
  "TP-PA"                      = "Treponemica"
)



# Resultado -> resultado_simple (mismo formato que en Chagas).
# "^Reactivo" incluye las diluciones ("Reactivo 8 dils"); el resultado
# original, con la dilución, se guarda igual en la tabla por caso.
patrones_resultado_sf <- c(
  "Negativo"      = "^(No reactivo|Negativo|No detectable)",
  "Positivo"      = "^(Reactivo|Detectable|Positivo)",
  "Indeterminado" = "^(Indeterminado|En estudio)",
  "No procesada"  = "^No procesada"                    # ⚠️ a decidir
)


# 2b. Columnas que se usan ----------------------------------------------------
cols_caso_sf_cg <- c(
  "nro_doc", "sexo_legal", "grupo_etario_diagnostico",
  "provincia_residencia", "departamento_residencia",
  "evento", "fecha_apertura", "semana_epi_apertura", "fecha_consulta",
  "fecha_de_inicio_de_sintomas", "establecimiento_de_carga",
  "clasificacion_manual_del_caso",
  "internado", "fecha_internacion",
  "cuidados_intensivos", "fecha_cuidado_intensivo",
  "fallecido", "fecha_fallecimiento", "causa_fallecimiento_asociada")

cols_caso_sf_emb <- c(
  "nro_doc", "sexo_legal", "grupo_etario_diagnostico",
  "provincia_residencia", "departamento_residencia",
  "evento", "fecha_apertura", "semana_epi_apertura", "fecha_consulta",
  "fecha_de_inicio_de_sintomas", "establecimiento_de_carga",
  "clasificacion_manual_del_caso",
  "internado", "fecha_internacion",
  "cuidados_intensivos", "fecha_cuidado_intensivo",
  "fallecido", "fecha_fallecimiento", "causa_fallecimiento_asociada")

# La base de sífilis no tiene tipo de muestra: una muestra = una fecha.
# c() = vacío.
cols_muestra_sf <- c()

# Columna de la base que dice qué prueba es: en sífilis, como en Chagas y VIH,
# la TÉCNICA. Se traduce con tipo_por_tecnica_sf.
col_prueba_sf <- "tecnica"

# "resultado" guarda la dilución, que hace falta para comparar títulos
cols_resultado_sf <- c("tecnica", "resultado", "resultado_simple")


# Editar fecha que se utilizará para los indicadores
col_fecha_ref_sf  <- "fecha_apertura"

# Columnas del caso que se suman a la tabla de clasificación (las dos bases).
# Tienen que existir en la tabla por caso: las de cols_caso_sf_cg Y
# cols_caso_sf_emb, más fecha_ref (la arma reordenar_por_caso()).
cols_salida_sf <- c("fecha_ref", "departamento_residencia", "provincia_residencia",
                    "clasificacion_manual_del_caso", "nro_doc")



# 2c. Criterios de clasificación ----------------------------------------------
# Confirmado: los dos tipos positivos. Probable: uno solo.
# ⚠️ Congénito: criterio provisorio, igual al de embarazadas.
tipos_sf <- list(
  trep   = "Treponemica",
  notrep = "NoTreponemica"
)





# =========================================================================
# 3. VIH (_vih)
# =========================================================================



# 3a. Diccionarios ----------------------------------------------------------
tecnicas_vih <- c(
  "ELISA"               = "ELISA",
  "Quimioluminiscencia" = "QL",
  "Test rápido"         = "TR",
  "RT-PCR"              = "RTPCR"
)

# Resultado -> resultado_simple (mismo formato que en Chagas)
patrones_resultado_vih <- c(
  "Negativo"      = "^(No reactivo|No detectable|Negativo)",
  "Positivo"      = "^(Reactivo|Detectable|Positivo)",     # incluye "Reactivo 1/8"
  "Indeterminado" = "^(Indeterminado|En estudio)",         # ⚠️ a decidir
  "No procesada"  = "^No procesada"                        # ⚠️ a decidir
)


# 3b. Columnas que se usan ----------------------------------------------------
cols_caso_vih_cg <- c(
  "nro_doc", "sexo_legal", "grupo_etario_diagnostico",
  "provincia_residencia", "departamento_residencia",
  "evento", "fecha_apertura", "semana_epi_apertura", "fecha_consulta",
  "fecha_de_inicio_de_sintomas", "establecimiento_de_carga",
  "clasificacion_manual_del_caso",
  "internado", "fecha_internacion",
  "cuidados_intensivos", "fecha_cuidado_intensivo",
  "fallecido", "fecha_fallecimiento", "causa_fallecimiento_asociada")

cols_caso_vih_emb <- c(
  "nro_doc", "sexo_legal", "grupo_etario_diagnostico",
  "provincia_residencia", "departamento_residencia",
  "evento", "fecha_apertura", "semana_epi_apertura", "fecha_consulta",
  "fecha_de_inicio_de_sintomas", "establecimiento_de_carga",
  "clasificacion_manual_del_caso",
  "internado", "fecha_internacion",
  "cuidados_intensivos", "fecha_cuidado_intensivo",
  "fallecido", "fecha_fallecimiento", "causa_fallecimiento_asociada")

# La base de VIH no tiene tipo de muestra: una muestra = una fecha.
cols_muestra_vih <- c()

# Columna de la base que dice qué prueba es. Se traduce con tecnicas_vih.
col_prueba_vih <- "tecnica"

# En VIH se guarda también la determinación: no es lo mismo anticuerpos que
# carga viral.
cols_resultado_vih <- c("determinacion", "resultado_simple")


# Editar fecha que se utilizará en los indicadores
col_fecha_ref_vih <- "fecha_apertura"



# Columnas del caso que se suman a la tabla de clasificación (las dos bases).
# Tienen que existir en la tabla por caso: las de cols_caso_vih_cg Y
# cols_caso_vih_emb, más fecha_ref (la arma reordenar_por_caso()).
cols_salida_vih <- c("fecha_ref", "departamento_residencia",
                     "clasificacion_manual_del_caso", "nro_doc", 
                     "provincia_residencia")