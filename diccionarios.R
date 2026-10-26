# =========================================================================
# DICCIONARIOS
# Todo lo que se EDITA está acá: diccionarios, columnas y criterios de los
# tres eventos. Los demás archivos de la carpeta R/ no se tocan.
# =========================================================================
#
# CÓMO SE USA
#   Se carga desde cada script de análisis con
#     source(here("R", "configuracion.R"))
#   Solo crea objetos (vectores y listas). No toca ningún dato.
#
# CÓMO ESTÁ ORDENADO
#   0. Lo común a los tres eventos
#   1. Chagas   (objetos que terminan en _ch)
#   2. Sífilis  (objetos que terminan en _sf)
#   3. VIH      (objetos que terminan en _vih)
#   Cada evento tiene las mismas partes, en el mismo orden:
#     a. Archivos
#     b. Diccionarios (técnica, determinación, resultado)
#     c. Columnas que se usan (caso, muestra, prueba, resultado)
#     d. Criterios de clasificación
#     e. Tabla final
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

# 1a. Archivos -------------------------------------------------------------
# Archivos de la carpeta data cuyo nombre empieza con "Ch"
patron_archivos_ch <- "^Ch"

# 1b. Diccionarios ----------------------------------------------------------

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


# 1c. Columnas que se usan ----------------------------------------------------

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

# Variables del CASO (un solo valor por caso). Se controlan en la sección
# 5.4 del script de análisis (no pueden cambiar dentro de un caso).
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
  "dni_del_responsable_a_cargo", "clasificacion_manual_del_caso"
)

# Columnas que, junto con la fecha, definen una MUESTRA.
# En Chagas el mismo día se puede tomar suero y sangre entera: son dos muestras.
cols_muestra_ch <- c("muestra")

# Columna de la base que dice qué prueba es. Se traduce con tecnicas_ch y
# da el nombre de las columnas de cada muestra (m1_ELISA_...)
col_prueba_ch <- "tecnica"

# Datos que se guardan de cada prueba ("resultado_simple" no se puede sacar).
# Son los mismos que en VIH, así las dos tablas por caso tienen la misma forma.
cols_resultado_ch <- c( "resultado_simple")


# 1d. Criterios de clasificación ----------------------------------------------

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


# 1e. Tabla final ----------------------------------------------------------------
orden_clas_ch <- c("Confirmado", "Sospechoso", "Descartado",
                   "Sin laboratorio", "A revisar")

notas_clas_ch <- c(
  "Confirmado: método directo positivo, o 2 o más grupos de serología positivos (en congénito, desde los 10 meses).",
  "Sospechoso: solo congénito; menor de 10 meses sin método directo positivo.",
  "⚠️ Congénito: sin fecha de nacimiento, la edad se aproxima con la fecha de apertura."
)



# =========================================================================
# 2. SÍFILIS (_sf)
# =========================================================================

# 2a. Archivos -------------------------------------------------------------
patron_archivos_sf <- "Sifilis"
# 2b. Diccionarios ----------------------------------------------------------

# En sífilis las pruebas se agrupan por DETERMINACIÓN (lo que se midió), no
# por técnica: para clasificar importa si es treponémica o no.
# Determinación -> tipo de prueba.
# "NoTreponemica" va sin "_" a propósito: si fuera "No_Treponemica", su
# columna también terminaría en "_Treponemica" y se mezclarían los grupos.
# Una determinación que no esté acá queda sin tipo ("SinPrueba").
tipo_por_determinacion_sf <- c(
  "Anticuerpos anti-Treponema pallidum"             = "Treponemica",
  "Anticuerpos IgG anti-Treponema pallidum"         = "Treponemica",
  "Anticuerpos IgG y/o IgM anti-Treponema pallidum" = "Treponemica",
  "Anticuerpos IgM anti-Treponema pallidum"         = "Treponemica",
  "Detección de Ac totales"                         = "Treponemica",
  "Detección de ADN de Treponema pallidum"          = "Treponemica",
  "Detección de genoma viral"                       = "Treponemica",
  "Detección de Treponema pallidum"                 = "Treponemica",
  "Anticuerpos Inespecíficos Reaginas IgG y/o IgM"  = "NoTreponemica"
)

# Pruebas fijas: estas TÉCNICAS son siempre no treponémicas, aunque la
# determinación se haya cargado mal. Mandan sobre el diccionario de arriba.
# La técnica tiene que estar escrita como en la base.
pruebas_fijas_sf <- c(
  "VDRL" = "NoTreponemica",
  "USR"  = "NoTreponemica",
  "RPR"  = "NoTreponemica"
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


# 2c. Columnas que se usan ----------------------------------------------------
cols_caso_sf_cg <- c(
  "nro_doc", "sexo_legal", "grupo_etario_diagnostico",
  "provincia_residencia", "departamento_residencia",
  "evento", "fecha_apertura", "semana_epi_apertura", "fecha_consulta",
  "fecha_de_inicio_de_sintomas", "establecimiento_de_carga",
  "clasificacion_manual_del_caso",
  "internado", "fecha_internacion",
  "cuidados_intensivos", "fecha_cuidado_intensivo",
  "fallecido", "fecha_fallecimiento", "causa_fallecimiento_asociada"
)

cols_caso_sf_emb <- c(
  "nro_doc", "sexo_legal", "grupo_etario_diagnostico",
  "provincia_residencia", "departamento_residencia",
  "evento", "fecha_apertura", "semana_epi_apertura", "fecha_consulta",
  "fecha_de_inicio_de_sintomas", "establecimiento_de_carga",
  "clasificacion_manual_del_caso",
  "internado", "fecha_internacion",
  "cuidados_intensivos", "fecha_cuidado_intensivo",
  "fallecido", "fecha_fallecimiento", "causa_fallecimiento_asociada"
)

# La base de sífilis no tiene tipo de muestra: una muestra = una fecha.
# c() = vacío.
cols_muestra_sf <- c()

# Columna de la base que dice qué prueba es: en sífilis, la DETERMINACIÓN.
# Se traduce con tipo_por_determinacion_sf, así cada muestra tiene una
# columna por TIPO (m1_Treponemica_..., m1_NoTreponemica_...)
col_prueba_sf <- "determinacion"

# "resultado" guarda la dilución, que hace falta para comparar títulos
cols_resultado_sf <- c("resultado", "resultado_simple")


# 2d. Criterios de clasificación ----------------------------------------------
# Confirmado: los dos tipos positivos. Probable: uno solo.
# ⚠️ Congénito: criterio provisorio, igual al de embarazadas.
tipos_sf <- list(
  trep   = "Treponemica",
  notrep = "NoTreponemica"
)


# 2e. Tabla final ----------------------------------------------------------------
orden_clas_sf <- c("Confirmado", "Probable", "Sin pruebas reactivas",
                   "Sin laboratorio", "A revisar")

notas_clas_sf <- c(
  "Confirmado: prueba treponémica y no treponémica reactivas. Probable: solo un tipo reactivo.",
  "⚠️ Sífilis congénita: criterio provisorio, igual al de embarazadas."
)



# =========================================================================
# 3. VIH (_vih)
# =========================================================================


# 3a. Archivos -------------------------------------------------------------
patron_archivos_vih <- "^VIH"

# 3b. Diccionarios ----------------------------------------------------------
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


# 3c. Columnas que se usan ----------------------------------------------------
cols_caso_vih_cg <- c(
  "nro_doc", "sexo_legal", "grupo_etario_diagnostico",
  "provincia_residencia", "departamento_residencia",
  "evento", "fecha_apertura", "semana_epi_apertura", "fecha_consulta",
  "fecha_de_inicio_de_sintomas", "establecimiento_de_carga",
  "clasificacion_manual_del_caso",
  "internado", "fecha_internacion",
  "cuidados_intensivos", "fecha_cuidado_intensivo",
  "fallecido", "fecha_fallecimiento", "causa_fallecimiento_asociada"
)

cols_caso_vih_emb <- c(
  "nro_doc", "sexo_legal", "grupo_etario_diagnostico",
  "provincia_residencia", "departamento_residencia",
  "evento", "fecha_apertura", "semana_epi_apertura", "fecha_consulta",
  "fecha_de_inicio_de_sintomas", "establecimiento_de_carga",
  "clasificacion_manual_del_caso",
  "internado", "fecha_internacion",
  "cuidados_intensivos", "fecha_cuidado_intensivo",
  "fallecido", "fecha_fallecimiento", "causa_fallecimiento_asociada"
)

# La base de VIH no tiene tipo de muestra: una muestra = una fecha.
cols_muestra_vih <- c()

# Columna de la base que dice qué prueba es. Se traduce con tecnicas_vih.
col_prueba_vih <- "tecnica"

# En VIH se guarda también la determinación: no es lo mismo anticuerpos que
# carga viral.
cols_resultado_vih <- c("determinacion", "resultado_simple")


# 3d. Criterios de clasificación ----------------------------------------------
# Simplificado: con un resultado positivo en cualquier prueba, el caso es
# Positivo. No hay grupos de técnicas que editar.


# 3e. Tabla final ----------------------------------------------------------------
orden_clas_vih <- c("Positivo", "Indeterminado", "Negativo",
                    "Sin resultado", "Sin laboratorio")

notas_clas_vih <- c(
  "Positivo: al menos un resultado positivo en cualquier técnica. Sin laboratorio: va a clasificación manual.",
  "⚠️ Criterio simplificado: no distingue tamizaje de confirmación ni la edad del niño."
)