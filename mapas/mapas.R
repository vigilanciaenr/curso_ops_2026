# =============================================================================
# mapas_mendoza.R
# Mapas de indicadores ETMI Plus — Mendoza
# =============================================================================
#
# Se corre DESPUÉS del script de gráficos: usa la tabla `indicadores` que
# ese script arma, y las tablas del año que deja el script de indicadores.
#
#  0. Paquetes y datos
#  1. La capa de departamentos: leer y quedarnos con Mendoza
#  2. Regiones sanitarias
#  3. Unir el mapa con los indicadores
#  4. Un mapa paso a paso: de lo simple a lo bien comunicado
#  5. Los mapas
#  6. Guardar los mapas
#
# La lógica es la misma que la del script de gráficos: primero se organiza
# la información, después se aprende a hacer UN mapa de a un paso, y al
# final quedan todos los mapas armados.
#
# -----------------------------------------------------------------------------
# MAPAS QUE QUEDAN ARMADOS (cada objeto se guarda con el mismo nombre en
# mapas/salidas/)
#
#   Sección 4  Paso a paso
#     mapa_paso1 ... mapa_paso7              prevalencia materna de sífilis
#
#   Sección 5.1  Prevalencias maternas por departamento
#     mapa_prevalencia_sifilis_depto         S6
#     mapa_prevalencia_chagas_depto          C2
#
#   Sección 5.2  Transmisión congénita por región sanitaria
#     mapa_sifilis_congenita_region          S1
#     mapa_chagas_congenito_region           C5
#
#   Sección 5.3  Dónde están los casos (círculos)
#     mapa_sifilis_congenita_casos           casos de S1 por departamento
#
#   Sección 5.4  Mapa interactivo
#     mapa_interactivo_prevalencias          S6 y C2, con capas
#
#   Sección 5.5  Serie temporal
#     mapa_sifilis_embarazadas_trimestre     casos por trimestre del año
#
#
# -----------------------------------------------------------------------------
# CONCEPTOS
#
# Un objeto sf es una tabla común (una fila por departamento) con una
# columna especial, `geometry`, que guarda el polígono. Por eso se le
# aplican las funciones de siempre: filter(), mutate(), left_join().
#
# Shapefile: no es un solo archivo, sino varios (.shp, .shx, .dbf, .prj...)
# que TIENEN QUE LLAMARSE IGUAL y estar en la misma carpeta.
# GeoJSON: lo mismo en UN solo archivo.
#
# Qué mapa para qué pregunta:
#   - Coroplético (polígonos pintados): ¿dónde es más alto el RIESGO?
#     Solo con tasas o proporciones, y solo si el denominador es grande.
#   - Círculos proporcionales: ¿dónde están los CASOS? (la carga)
#     Con conteos. Sirve aunque los números sean chicos.
#
# Qué se mapea con nuestros indicadores:
#   S6, C2  prevalencias maternas  -> por departamento (N = nacidos vivos)
#   S1      sífilis congénita      -> por región, y los casos con círculos
#   C5      Chagas congénito       -> solo por región (N muy chico)
#   V1, V19 VIH                    -> no se mapea: es solo provincial
#
# -----------------------------------------------------------------------------
# DATOS
#
# Capa de departamentos de todo el país (IGN), en SHP o GeoJSON:
# https://ramsac.ign.gob.ar/api/v1/capas-sig/Geodesia+y+demarcaci%C3%B3n/L%C3%ADmites/departamento/json
#
# Se guarda dentro del proyecto, en:
#   mapas/data_ign/departamentoPolygon.shp   (+ .shx, .dbf, .prj, .cst)
# =============================================================================


# 0. Paquetes y datos ----------------------------------------------------------

pacman::p_load(here, tidyverse, scales, sf, ggspatial, ggrepel,
               leaflet, htmltools)

options(scipen = 999)   # sin notación científica

# Colores por evento --------------------------------------------------------
# Cada evento tiene SU color en todos los mapas: sífilis en azules y Chagas
# en naranjas, la misma familia de colores que en el script de gráficos.
# Se definen una sola vez acá y todos los mapas los usan: si se quiere
# cambiar un color, se cambia en un solo lugar y cambia en todos.
#   claro:  los valores bajos (no es blanco, para no confundirse con el fondo)
#   oscuro: los valores altos, y el color de los círculos

colores_sifilis <- c(claro = "#deebf7", oscuro = "#08519c")   # azules
colores_chagas  <- c(claro = "#fee6ce", oscuro = "#a63603")   # naranjas

# Para usarlos: colores_sifilis["claro"], colores_chagas["oscuro"]...

# here() arma las rutas desde la carpeta del proyecto, como en el script de
# gráficos. Así funcionan sin importar dónde esté el directorio de trabajo:
#   here("mapas", "data_ign", "x.shp")  ->  .../curso_ops_2026/mapas/data_ign/x.shp

# El script de gráficos ya corre el de indicadores. Deja creados:
#   - indicadores: una fila por indicador y departamento (más la fila
#     "Total provincial"), con codigo, indicador, evento,
#     departamento_residencia, n, N y valor
#   - las tablas del año (sf_emb, ch_cg...) y los criterios de caso
#     (categorias_sf_emb...), que se usan en la serie temporal (5.5)
# ⚠️ Poné el nombre y la carpeta de tu script de gráficos.

source(here("graficos.R"))


# 1. La capa de departamentos --------------------------------------------------

## 1.1 Leer el shapefile --------------------------------------------------------
# options = "ENCODING=LATIN1": el .dbf del IGN guarda el texto en Latin-1.
# Sin esta opción, las tildes aparecen rotas (Maip\xfa en lugar de Maipú).
# Con el GeoJSON no hace falta: ese formato siempre usa UTF-8.

departamentos <- read_sf(
  here("mapas", "data_ign", "departamentoPolygon.shp"),
  options = "ENCODING=LATIN1"
)

# departamentos <- read_sf(here("mapas", "data_ign", "departamento.geojson"))


## 1.2 Mirar qué trae -------------------------------------------------------------

nrow(departamentos)    # ~529: la capa es de TODO el país
names(departamentos)   # nam = nombre; in1 = código INDEC; geometry = polígono


## 1.3 Filtrar Mendoza --------------------------------------------------------------
# En el código INDEC, los dos primeros dígitos son la provincia: Mendoza = 50.

mendoza <- departamentos |>
  filter(substr(in1, 1, 2) == "50")   # substr(): toma los caracteres 1 a 2 del código

nrow(mendoza)   # tienen que ser 18

plot(st_geometry(mendoza))   # primera vista: st_geometry() deja solo los polígonos


## 1.4 Guardar la capa de Mendoza ---------------------------------------------------
# La capa del país pesa ~80 MB. Guardamos solo Mendoza para la próxima vez.

st_write(mendoza, here("mapas", "data_ign", "departamentos_mendoza.geojson"),
         delete_dsn = TRUE,   # si el archivo ya existe, lo reemplaza
         quiet = TRUE)        # sin mensajes en la consola

# La próxima vez alcanza con:
# mendoza <- read_sf(here("mapas", "data_ign", "departamentos_mendoza.geojson"))


# 2. Regiones sanitarias -------------------------------------------------------
#
# Las regiones son grupos de departamentos (Decreto 1448/2002). No hace
# falta otra capa: se arman uniendo los polígonos de los departamentos.

## 2.1 Asignar la región a cada departamento ---------------------------------------
# case_when() revisa las condiciones en orden; %in% pregunta si el nombre
# está en la lista.

mendoza <- mendoza |>
  mutate(region = case_when(
    nam %in% c("Capital", "Guaymallén", "Las Heras", "Lavalle")            ~ "Metropolitana Norte",
    nam %in% c("Godoy Cruz", "Luján de Cuyo", "Maipú")                     ~ "Metropolitana Sur",
    nam %in% c("San Martín", "Rivadavia", "Junín", "Santa Rosa", "La Paz") ~ "Este",
    nam %in% c("Tunuyán", "Tupungato", "San Carlos")                       ~ "Valle de Uco",
    nam %in% c("San Rafael", "General Alvear", "Malargüe")                 ~ "Sur"
  ))

# Control: tiene que devolver character(0) (ningún departamento sin región)
filter(mendoza, is.na(region))$nam


## 2.2 Unir los departamentos en regiones --------------------------------------------
# summarise() sobre un objeto sf agrupado UNE los polígonos de cada grupo.
# Se quedan solo las columnas que tienen un valor por región: la región,
# lo que se calcula (n_departamentos) y la geometría. Las demás (nam, in1...)
# se descartan porque cada región tiene varios valores.

regiones <- mendoza |>
  group_by(region) |>                  # un grupo por región
  summarise(n_departamentos = n())     # una fila por región; n() cuenta los departamentos

regiones   # control: 4, 3, 5, 3 y 3 departamentos


# 3. Unir el mapa con los indicadores -----------------------------------------

## 3.1 Una clave para unir: nombres sin tildes y en mayúsculas ----------------------
# left_join() necesita una columna con EXACTAMENTE el mismo valor en las dos
# tablas. El SNVS y el IGN pueden escribir los nombres distinto
# ("Guaymallén" / "GUAYMALLEN"). Por eso armamos una clave en las dos.

normalizar <- function(x) {
  x <- str_to_upper(x)                 # todo en mayúsculas
  x <- chartr("ÁÉÍÓÚÜ", "AEIOUU", x)   # reemplaza letra por letra: Á por A, É por E...
  str_trim(x)                          # saca los espacios del principio y del final
}

mendoza <- mendoza |> mutate(depto_clave = normalizar(nam))


## 3.2 Controlar antes de unir -------------------------------------------------------
# anti_join() devuelve las filas de la primera tabla que NO encuentran
# pareja en la segunda. Se controlan todos los indicadores de una vez.
#   - Tabla vacía: todos los departamentos tienen su polígono.
#   - Si aparece alguno: el nombre es distinto en las dos fuentes.

indicadores |>
  filter(departamento_residencia != "Total provincial") |>      # solo departamentos
  mutate(depto_clave = normalizar(departamento_residencia)) |>  # la misma clave
  anti_join(st_drop_geometry(mendoza), by = "depto_clave") |>   # los que no tienen pareja
  distinct(departamento_residencia)                             # cada nombre una vez

# st_drop_geometry() saca los polígonos: anti_join() compara tablas comunes.
# Si aparece alguno, se corrige dentro de normalizar() agregando una línea,
# por ejemplo:  x <- if_else(x == "GENERAL SAN MARTIN", "SAN MARTIN", x)


## 3.3 Unir cada indicador con el mapa ----------------------------------------------
# Para cada indicador, la misma receta:
#   1. quedarse con ese indicador y sacar la fila "Total provincial"
#   2. armar la clave
#   3. unir: se PARTE DEL MAPA y se le agregan los datos
# Por qué se parte del mapa: así quedan los 18 departamentos aunque alguno
# no tenga dato (queda NA, en gris en el mapa), y el resultado sigue siendo
# un objeto sf.

# S6. Prevalencia materna de sífilis
datos_s6 <- indicadores |>
  filter(codigo == "S6", departamento_residencia != "Total provincial") |>
  mutate(depto_clave = normalizar(departamento_residencia))

mendoza_s6 <- mendoza |>
  left_join(datos_s6, by = "depto_clave")

# C2. Prevalencia materna de Chagas
datos_c2 <- indicadores |>
  filter(codigo == "C2", departamento_residencia != "Total provincial") |>
  mutate(depto_clave = normalizar(departamento_residencia))

mendoza_c2 <- mendoza |>
  left_join(datos_c2, by = "depto_clave")

# S1. Tasa de sífilis congénita
datos_s1 <- indicadores |>
  filter(codigo == "S1", departamento_residencia != "Total provincial") |>
  mutate(depto_clave = normalizar(departamento_residencia))

mendoza_s1 <- mendoza |>
  left_join(datos_s1, by = "depto_clave")

# C5. Tasa de Chagas congénito
datos_c5 <- indicadores |>
  filter(codigo == "C5", departamento_residencia != "Total provincial") |>
  mutate(depto_clave = normalizar(departamento_residencia))

mendoza_c5 <- mendoza |>
  left_join(datos_c5, by = "depto_clave")


# 4. Un mapa paso a paso -------------------------------------------------------
#
# Un mismo mapa en seis pasos. Cada paso agrega UNA cosa y se guarda en su
# propio objeto: así se puede volver atrás (en ggplot una capa se suma con
# +, pero no se puede restar).
# Pregunta del mapa: ¿en qué departamentos es más alta la prevalencia
# materna de sífilis?

## Paso 1. La versión mínima ------------------------------------------------------

mapa_paso1 <- ggplot(mendoza_s6) +   # los datos: Mendoza con la prevalencia de sífilis
  geom_sf(aes(fill = valor))         # dibuja los polígonos; fill: el color según el valor

mapa_paso1


## Paso 2. Colores que se lean ----------------------------------------------------
# Cambiar el borde es cambiar la capa, así que se arma el mapa de nuevo.
#
# Los colores: un solo tono, de claro (valores bajos) a oscuro (altos).
# Es un mapa de sífilis, así que usa los azules de colores_sifilis
# (sección 0).
#
# ¿Y los cortes de Jenks (categorías)? Con 18 departamentos no hacen falta:
# un degradé continuo se lee bien y no esconde diferencias. Con 4 o 5
# categorías quedarían 3 o 4 departamentos por clase, y dos valores casi
# iguales podrían caer en colores distintos solo por dónde cae el corte.
# Las categorías sirven cuando hay muchas unidades (los 529 departamentos
# del país) o cuando el mapa se imprime en blanco y negro.

mapa_paso2 <- ggplot(mendoza_s6) +
  geom_sf(aes(fill = valor),
          color = "white",                         # borde blanco entre departamentos
          linewidth = 0.4) +                       # grosor del borde
  scale_fill_gradient(low  = colores_sifilis["claro"],    # valores bajos: celeste
                      high = colores_sifilis["oscuro"],   # valores altos: azul oscuro
                      na.value = "grey70",         # gris para los departamentos sin dato
                      labels = label_number(decimal.mark = ","))   # coma decimal en la leyenda

mapa_paso2


## Paso 3. Las regiones sanitarias encima --------------------------------------------

mapa_paso3 <- mapa_paso2 +
  geom_sf(data = regiones,      # otra capa, con otra tabla: las regiones
          fill = NA,            # sin relleno: se ve el color de abajo
          color = "grey25",     # gris oscuro pero no negro: no compite con los colores
          linewidth = 0.6)      # un poco más grueso que el borde de los departamentos

mapa_paso3


## Paso 4. Los nombres -----------------------------------------------------------------
# En el Gran Mendoza los departamentos son tan chicos que, si se escribe
# cada nombre en el centro de su polígono, los nombres se pisan.
# geom_text_repel() (paquete ggrepel) los corre hasta que no se superpongan
# y los une con una línea a su departamento.
# Puede dar un aviso sobre coordenadas geográficas: no importa.

mapa_paso4 <- mapa_paso3 +
  geom_text_repel(aes(label = nam,               # el texto: el nombre del departamento
                      geometry = geometry),      # la ubicación: el polígono de cada uno
                  stat = "sf_coordinates",       # le dice a ggrepel cómo leer polígonos
                  size = 2.5,                    # tamaño de la letra
                  color = "grey15",              # color de la letra
                  min.segment.length = 0,        # dibuja siempre la línea al departamento
                  segment.color = "grey40",      # color de esa línea
                  max.overlaps = Inf,            # no descarta ningún nombre
                  seed = 1)                      # los nombres quedan siempre en el mismo lugar

mapa_paso4


## Paso 5. Escala y norte ---------------------------------------------------------------

mapa_paso5 <- mapa_paso4 +
  annotation_scale(location = "bl",              # escala abajo a la izquierda (bottom left)
                   width_hint = 0.25,            # ocupa 1/4 del ancho del mapa
                   style = "ticks") +            # una línea con marcas
  annotation_north_arrow(location = "tr",        # norte arriba a la derecha (top right)
                         which_north = "true",   # el norte geográfico
                         height = unit(1, "cm"),
                         width = unit(1, "cm"),
                         style = north_arrow_fancy_orienteering)

mapa_paso5


## Paso 6. Textos y fondo limpio --------------------------------------------------------

mapa_paso6 <- mapa_paso5 +
  labs(
    title    = "Prevalencia materna de sífilis",
    subtitle = "Mendoza, por departamento. Líneas gruesas: regiones sanitarias",
    fill     = "%",                              # título de la leyenda
    caption  = "Fuente: SNVS 2.0 y estadísticas vitales. En gris: departamentos sin dato."
  ) +
  theme_void() +                                 # sin ejes ni grilla: en un mapa no aportan
  theme(plot.title = element_text(face = "bold"))   # título en negrita

mapa_paso6


## Paso 7. Un tema prolijo --------------------------------------------------------------
# Los detalles de aspecto se guardan en un objeto, tema_mapa, igual que
# tema_etmi en el script de gráficos. Se suma con + a cualquier mapa, y así
# todos los mapas del curso se ven iguales.
#   - leyenda abajo y horizontal: deja más lugar al mapa
#   - título, subtítulo y fuente alineados al borde izquierdo de la figura
#   - fuente (caption) en gris y más chica: es información secundaria
# Requiere ggplot2 3.5 o más nuevo (legend.title.position).

tema_mapa <- theme_void(base_size = 12) +
  theme(
    plot.title            = element_text(face = "bold", size = 15),    # título más grande
    plot.subtitle         = element_text(color = "grey30",              # subtítulo gris oscuro
                                         margin = margin(b = 10)),      # aire debajo
    plot.caption          = element_text(color = "grey45", size = 8,    # fuente gris y chica
                                         hjust = 0),                    # alineada a la izquierda
    plot.title.position   = "plot",        # título alineado al borde de la figura
    plot.caption.position = "plot",        # fuente alineada al borde de la figura
    legend.position       = "bottom",      # leyenda abajo
    legend.title.position = "top",         # el título de la leyenda, arriba de la barra
    legend.key.width      = unit(1.2, "cm"),   # barra de colores más larga
    legend.key.height     = unit(0.3, "cm"),   # y más finita
    plot.margin           = margin(15, 15, 15, 15)   # margen alrededor de toda la figura
  )

mapa_paso7 <- mapa_paso6 +
  tema_mapa        # reemplaza el theme_void() y el theme() del paso 6

mapa_paso7


# 5. Los mapas -----------------------------------------------------------------
#
# Desde acá, cada mapa queda armado en su propio objeto. No hay que cambiar
# nada: se corre todo y quedan listos.


## 5.1 Prevalencias maternas por departamento (S6 y C2) ---------------------------
# ▶ mapa_prevalencia_sifilis_depto, mapa_prevalencia_chagas_depto
#
# Son los dos indicadores que aguantan un mapa por departamento: el
# denominador son los nacidos vivos, que son muchos. Es el mapa del paso 7,
# armado completo para cada uno, SIN los nombres de los departamentos: en el
# informe el mapa muestra el patrón, y el detalle por departamento va en la
# tabla. Sífilis en azules, Chagas en naranjas.


mapa_prevalencia_sifilis_depto <- ggplot(mendoza_s6) +
  geom_sf(aes(fill = valor), color = "white", linewidth = 0.4) +
  geom_sf(data = regiones, fill = NA, color = "grey25", linewidth = 0.6) +
  scale_fill_gradient(low = colores_sifilis["claro"], high = colores_sifilis["oscuro"],
                      na.value = "grey70",
                      labels = label_number(decimal.mark = ",")) +
  labs(
    title    = "Prevalencia materna de sífilis",
    subtitle = "Embarazadas con sífilis / nacidos vivos, por departamento",
    fill     = "Prevalencia (%)",
    caption  = "Fuente: SNVS 2.0 y estadísticas vitales. Líneas oscuras: regiones sanitarias."
  ) +
  tema_mapa

# 🌎🌎🌎 MAPA para INFORME 🌎🌎🌎
mapa_prevalencia_sifilis_depto


mapa_prevalencia_chagas_depto <- ggplot(mendoza_c2) +
  geom_sf(aes(fill = valor), color = "white", linewidth = 0.4) +
  geom_sf(data = regiones, fill = NA, color = "grey25", linewidth = 0.6) +
  scale_fill_gradient(low = colores_chagas["claro"], high = colores_chagas["oscuro"],
                      na.value = "grey70",
                      labels = label_number(decimal.mark = ",")) +
  labs(
    title    = "Prevalencia materna de Chagas",
    subtitle = "Embarazadas con Chagas / nacidos vivos, por departamento",
    fill     = "Prevalencia (%)",
    caption  = "Fuente: SNVS 2.0 y estadísticas vitales. Líneas oscuras: regiones sanitarias."
  ) +
  tema_mapa

# 🌎🌎🌎 MAPA para INFORME 🌎🌎🌎
mapa_prevalencia_chagas_depto

## 5.2 Transmisión congénita por región sanitaria (S1 y C5) ------------------------
# ▶ mapa_sifilis_congenita_region, mapa_chagas_congenito_region
#
# Por departamento hay muy pocos casos (S1) o muy pocos niños en el
# denominador (C5): un caso más o menos cambia todo el color.
# Por región se juntan más casos y el valor es más estable.
#
# Para la región se SUMAN los n y los N de sus departamentos y se calcula
# el valor de nuevo. Nunca se promedian los valores.

### S1. Sífilis congénita (por 1.000 nacidos vivos)

s1_region <- mendoza_s1 |>
  st_drop_geometry() |>                  # se suman números, no polígonos
  group_by(region) |>
  summarise(n = sum(n, na.rm = TRUE),    # casos de la región (na.rm: ignora los sin dato)
            N = sum(N, na.rm = TRUE)) |> # nacidos vivos de la región
  mutate(valor = n / N * 1000)           # la tasa, calculada de nuevo

regiones_s1 <- regiones |>
  left_join(s1_region, by = "region")    # se parte del mapa de regiones


mapa_sifilis_congenita_region <- ggplot(regiones_s1) +
  geom_sf(aes(fill = valor), color = "white", linewidth = 1) +
  geom_sf_text(aes(label = paste0(region, "\n",                      # nombre de la región
                                  number(valor, accuracy = 0.1, decimal.mark = ","),
                                  "  (", n, " / ", number(N, big.mark = "."), ")")),
               size = 2.8, color = "grey10") +
  scale_fill_gradient(low = colores_sifilis["claro"], high = colores_sifilis["oscuro"],
                      labels = label_number(decimal.mark = ",")) +
  labs(
    title    = "Tasa de sífilis congénita",
    subtitle = "Por región sanitaria. Entre paréntesis: casos / nacidos vivos",
    fill     = "Casos por 1.000 nacidos vivos",
    caption  = "Fuente: SNVS 2.0 y estadísticas vitales."
  ) +
  tema_mapa


# 🌎🌎🌎 MAPA para INFORME 🌎🌎🌎
mapa_sifilis_congenita_region


### C5. Chagas congénito (%)

c5_region <- mendoza_c5 |>
  st_drop_geometry() |>
  group_by(region) |>
  summarise(n = sum(n, na.rm = TRUE),    # niños con Chagas congénito
            N = sum(N, na.rm = TRUE)) |> # niños de madre positiva con diagnóstico cerrado
  mutate(valor = n / N * 100)

regiones_c5 <- regiones |>
  left_join(c5_region, by = "region")


mapa_chagas_congenito_region <- ggplot(regiones_c5) +
  geom_sf(aes(fill = valor), color = "white", linewidth = 1) +
  geom_sf_text(aes(label = paste0(region, "\n",
                                  number(valor, accuracy = 0.1, decimal.mark = ","),
                                  " %  (", n, " / ", N, ")")),
               size = 2.8, color = "grey10") +
  scale_fill_gradient(low = colores_chagas["claro"], high = colores_chagas["oscuro"],
                      labels = label_number(decimal.mark = ",")) +
  labs(
    title    = "Tasa de Chagas congénito",
    subtitle = "Por región sanitaria. Entre paréntesis: casos / niños con diagnóstico cerrado",
    fill     = "Tasa (%)",
    caption  = "Fuente: SNVS 2.0."
  ) +
  tema_mapa

# 🌎🌎🌎 MAPA para INFORME 🌎🌎🌎
mapa_chagas_congenito_region


## 5.3 Dónde están los casos: círculos proporcionales (S1) ------------------------
# ▶ mapa_sifilis_congenita_casos
#
# Otra pregunta: no dónde es más alto el riesgo, sino DÓNDE ESTÁN los casos.
# Un círculo en cada departamento, con el tamaño según la cantidad de casos.
# Los departamentos van de fondo en gris: dan la referencia sin competir
# con los círculos.

puntos_sifilis_congenita <- mendoza_s1 |>
  filter(n > 0) |>          # los departamentos sin casos no llevan círculo
  st_point_on_surface()     # un punto DENTRO de cada departamento (puede dar avisos: no importan)


mapa_sifilis_congenita_casos <- ggplot() +
  geom_sf(data = mendoza, fill = "grey88", color = "white", linewidth = 0.4) +   # departamentos de fondo
  geom_sf(data = regiones, fill = NA, color = "grey45", linewidth = 0.6) +
  geom_sf(data = puntos_sifilis_congenita, aes(size = n),   # tamaño del círculo: los casos
          color = colores_sifilis["oscuro"], alpha = 0.6) +                 # alpha: semitransparente
  geom_sf_text(data = puntos_sifilis_congenita, aes(label = n),   # el número adentro
               size = 3, color = "white", fontface = "bold") +
  scale_size_area(max_size = 14,     # el ÁREA es proporcional a los casos (no el radio)
                  guide = "none") +  # sin leyenda: el número ya está en el círculo
  labs(
    title    = "Casos de sífilis congénita",
    subtitle = "Por departamento de residencia. El área del círculo es proporcional a los casos",
    caption  = "Fuente: SNVS 2.0. Departamentos sin círculo: sin casos."
  ) +
  tema_mapa


# 🌎🌎🌎 MAPA para INFORME 🌎🌎🌎
mapa_sifilis_congenita_casos


## 5.4 Mapa interactivo (S6 y C2) ----------------------------------------------------
# ▶ mapa_interactivo_prevalencias
#
# leaflet: mapa con fondo, zoom y etiquetas al pasar el mouse.
# Funciona distinto de ggplot2: las capas se encadenan con el pipe (no con
# +) y cada función empieza con add...().
# Cada indicador es una CAPA con un nombre (group). Un menú arriba a la
# derecha permite prender y apagar cada una.
#
# ⚠️ Mapa de fondo: desde septiembre de 2026 los fondos de CARTO
#    ("CartoDB.Positron"...) piden clave de API y sin ella muestran la marca
#    de agua "API KEY REQUIRED". Usamos OpenStreetMap, que no pide clave.

### Preparar: sistema de coordenadas, paletas y etiquetas

mendoza_s6_web <- st_transform(mendoza_s6, 4326)   # leaflet trabaja siempre en WGS84 (4326)
mendoza_c2_web <- st_transform(mendoza_c2, 4326)
regiones_web   <- st_transform(regiones, 4326)

# colorNumeric() crea una función que recibe un valor y devuelve un color.
# Cada indicador tiene la suya: cada uno con su propia escala, y con los
# mismos colores que en los mapas estáticos (azules y naranjas).
paleta_s6 <- colorNumeric(colores_sifilis, domain = mendoza_s6_web$valor,
                          na.color = "#b3b3b3")
paleta_c2 <- colorNumeric(colores_chagas, domain = mendoza_c2_web$valor,
                          na.color = "#b3b3b3")

# Etiquetas en HTML: <strong> es negrita, <br> es salto de línea
etiquetas_s6 <- paste0(
  "<strong>", mendoza_s6_web$nam, "</strong> (", mendoza_s6_web$region, ")<br>",
  "Prevalencia de sífilis: ",
  number(mendoza_s6_web$valor, accuracy = 0.1, decimal.mark = ","), " %<br>",
  "Casos / nacidos vivos: ", mendoza_s6_web$n, " / ", mendoza_s6_web$N
)

etiquetas_c2 <- paste0(
  "<strong>", mendoza_c2_web$nam, "</strong> (", mendoza_c2_web$region, ")<br>",
  "Prevalencia de Chagas: ",
  number(mendoza_c2_web$valor, accuracy = 0.1, decimal.mark = ","), " %<br>",
  "Casos / nacidos vivos: ", mendoza_c2_web$n, " / ", mendoza_c2_web$N
)

### El mapa


mapa_interactivo_prevalencias <- leaflet() |>
  addProviderTiles(providers$Esri.WorldGrayCanvas) |>   # más suave
  # Capa 1: sífilis
  addPolygons(data = mendoza_s6_web,
              group = "Prevalencia de sífilis",              # nombre de la capa
              fillColor = paleta_s6(mendoza_s6_web$valor),   # color según el valor
              fillOpacity = 0.7,
              color = "white", weight = 1,                   # borde blanco fino
              label = lapply(etiquetas_s6, HTML),            # lapply(..., HTML): muestra el formato
              highlightOptions = highlightOptions(weight = 3, color = "black",
                                                  bringToFront = TRUE)) |>   # resalta al pasar el mouse
  addLegend(pal = paleta_s6, values = mendoza_s6_web$valor,
            group = "Prevalencia de sífilis",                # se prende y apaga con su capa
            title = "Sífilis (%)", position = "bottomright", na.label = "Sin dato") |>
  # Capa 2: Chagas
  addPolygons(data = mendoza_c2_web,
              group = "Prevalencia de Chagas",
              fillColor = paleta_c2(mendoza_c2_web$valor),
              fillOpacity = 0.7,
              color = "white", weight = 1,
              label = lapply(etiquetas_c2, HTML),
              highlightOptions = highlightOptions(weight = 3, color = "black",
                                                  bringToFront = TRUE)) |>
  addLegend(pal = paleta_c2, values = mendoza_c2_web$valor,
            group = "Prevalencia de Chagas",
            title = "Chagas (%)", position = "bottomright", na.label = "Sin dato") |>
  # Bordes de las regiones
  addPolygons(data = regiones_web, fill = FALSE,             # solo el borde
              color = "grey20", weight = 2) |>
  # Menú de capas
  addLayersControl(overlayGroups = c("Prevalencia de sífilis", "Prevalencia de Chagas"),
                   options = layersControlOptions(collapsed = FALSE)) |>   # menú abierto
  hideGroup("Prevalencia de Chagas") |>                      # arranca mostrando solo sífilis
  addScaleBar(position = "bottomleft",
              options = scaleBarOptions(imperial = FALSE))   # escala solo en km



# 🌎🌎🌎 MAPA para INFORME 🌎🌎🌎
mapa_interactivo_prevalencias


## 5.5 Serie temporal: casos por trimestre --------------------------------------------
# ▶ mapa_sifilis_embarazadas_trimestre
#
# Un mapa en el tiempo es el mismo mapa repetido una vez por período, uno al
# lado del otro. facet_wrap() hace eso: un panel por período.
#
# Qué se mapea: embarazadas con sífilis (el numerador de S6), por
# departamento y por trimestre del año.
#   - CASOS y no prevalencia: el denominador (nacidos vivos) se tiene por
#     año, no por mes. Igual que en los gráficos por mes.
#   - CÍRCULOS y no polígonos pintados: son conteos (ver 5.3).
#   - TRIMESTRES y no meses: por mes hay muy pocos casos por departamento,
#     y 12 mapitas quedan demasiado chicos. Para verlo por mes se cambia
#     quarter() por month() y se ajustan las etiquetas.
#   - Los mismos criterios de caso del script de indicadores
#     (categorias_sf_emb): los números suman lo mismo que el indicador.
#   - Qué fecha: fecha_ref (la fecha de apertura). Muestra cuándo se
#     notificó el caso, no cuándo ocurrió.
#
# ⚠️ Revisá que sf_emb tenga las columnas provincia_residencia,
#    departamento_residencia, fecha_ref y clasificacion_final. El filtro de
#    provincia conviene dejarlo: hay departamentos con el mismo nombre en
#    otras provincias (San Martín, Rivadavia, La Paz...).

### Contar los casos por trimestre y departamento

casos_trimestre <- sf_emb |>
  filter(provincia_residencia == provincia_analisis) |>
  mutate(caso      = clasificacion_final %in% categorias_sf_emb,   # TRUE si es caso
         trimestre = factor(quarter(fecha_ref),        # quarter(): trimestre de la fecha (1 a 4)
                            levels = 1:4,              # el orden de los paneles
                            labels = c("Ene-Mar", "Abr-Jun", "Jul-Sep", "Oct-Dic"))) |>
  group_by(trimestre, departamento_residencia) |>
  summarise(casos = sum(caso), .groups = "drop") |>    # sum() de TRUE/FALSE cuenta los TRUE
  filter(casos > 0) |>                                 # sin casos, sin círculo
  mutate(depto_clave = normalizar(departamento_residencia))

casos_trimestre

### Ubicar los casos en el mapa
# Un punto dentro de cada departamento, y se le pegan los casos.
# inner_join() se queda solo con los departamentos que tienen casos.
# Queda una fila por departamento y trimestre.

puntos_trimestre <- st_point_on_surface(mendoza) |>
  inner_join(casos_trimestre, by = "depto_clave")

### El mapa
# Los cuatro paneles comparten UNA escala de tamaños (a diferencia de 5.1,
# donde cada indicador tiene la suya): es el mismo dato en distintos
# momentos, y lo que interesa es ver cómo cambia.


mapa_sifilis_embarazadas_trimestre <- ggplot() +
  geom_sf(data = mendoza, fill = "grey88", color = "white", linewidth = 0.2) +
  geom_sf(data = regiones, fill = NA, color = "grey45", linewidth = 0.4) +
  geom_sf(data = puntos_trimestre, aes(size = casos),
          color = colores_sifilis["oscuro"], alpha = 0.6) +
  facet_wrap(~ trimestre, nrow = 1) +    # un panel por trimestre, todos en una fila
  # (mendoza y regiones no tienen trimestre:
  #  por eso se repiten en todos los paneles)
  scale_size_area(max_size = 10, name = "Casos") +
  labs(
    title    = "Embarazadas con sífilis por trimestre",
    subtitle = paste0("Por departamento de residencia. ", provincia_analisis, ", ", anio_analisis),
    caption  = "Fuente: SNVS 2.0. Trimestre de la fecha de apertura. El área del círculo es proporcional a los casos."
  ) +
  tema_mapa +
  theme(strip.text = element_text(face = "bold", size = 11))   # títulos de los paneles

# 🌎🌎🌎 MAPA para INFORME 🌎🌎🌎
mapa_sifilis_embarazadas_trimestre

# Con varios AÑOS, la lógica es la misma: se agrupa por anio en lugar de
# trimestre y se usa facet_wrap(~ anio). Con años sí se puede mapear la
# prevalencia con polígonos pintados, porque los nacidos vivos son anuales.




# =============================================================================
# RESUMEN
#   Leer         read_sf()                            shapefile o GeoJSON
#   Filtrar      filter(substr(in1, 1, 2) == "50")    quedarse con Mendoza
#   Agrupar      group_by() + summarise()             departamentos -> regiones
#   Controlar    anti_join()                          nombres que no coinciden
#   Unir         left_join() desde el mapa            indicadores -> polígonos
#   Pintar       geom_sf(aes(fill = valor))           riesgo (tasas)
#   Círculos     st_point_on_surface() + size         carga (casos)
#   Interactivo  leaflet() + addPolygons()            explorar
#   En el tiempo facet_wrap(~ periodo)                un panel por período
# =============================================================================