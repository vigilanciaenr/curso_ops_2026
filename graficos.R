# =============================================================================
# 06_graficos_etmi.R
# Visualización de indicadores ETMI Plus con ggplot2
# =============================================================================
#
# Se corre DESPUÉS del script de indicadores: usa las tablas que ese script
# ya dejó creadas.
#
#  0. Paquetes y datos
#  1. Preparar los datos
#  2. APRENDER: un gráfico paso a paso
#  ---- desde acá, los gráficos del informe ----
#  3. Gráficos por departamento
#  4. Gráficos por mes
#  5. Gráficos por evento
#  6. Calidad de los datos: tabla semáforo de completitud
#  BONUS: un gráfico interactivo
#
# Trabaja con un año de datos (anio_analisis). 
#
# -----------------------------------------------------------------------------
# Marcas en el script
# -----------------------------------------------------------------------------
#   👀  mirar un paso del aprendizaje (sección 2). 
#   🔎  mirar una tabla intermedia, para revisar los números.
#   📊  un GRÁFICO del informe: este es el objeto que se llama desde nuestro informe en Quarto.
#   📋  una TABLA del informe.
#
# -----------------------------------------------------------------------------
# Índice de gráficos y tablas del informe (para copiar en el Quarto)
# -----------------------------------------------------------------------------
# Cómo se nombran:  graf_<evento>_<población>_<qué mide>_<desagregación>

#   evento:        sifilis, chagas, vih; "todos" si compara los tres
#   población:     emb (embarazadas), cg (congénito, niños)
#   qué mide:      prev (prevalencia), tasa, casos, casos_acum, estado_diag
#   desagregación: depto (por departamento), mes (por mes)

# Todos empiezan con graf_ (o tabla_): en RStudio, al escribir "graf_" el
# autocompletado muestra la lista completa.
#
#   📊 graf_sifilis_emb_prev_depto       3.1  Prevalencia materna de sífilis (S6) por departamento
#   📊 graf_chagas_emb_prev_depto        3.2  Prevalencia materna de Chagas (C2) por departamento
#   📊 graf_sifilis_cg_tasa_depto        3.3  Tasa de sífilis congénita (S1) por departamento
#   📊 graf_sifilis_emb_casos_mes        4.3  Embarazadas con sífilis por mes
#   📊 graf_chagas_emb_casos_mes         4.5  Embarazadas con Chagas por mes
#   📊 graf_vih_emb_casos_mes            4.6  Embarazadas con VIH por mes
#   📊 graf_sifilis_cg_casos_mes         4.7  Sífilis congénita confirmada por mes
#   📊 graf_chagas_cg_casos_mes          4.7b Chagas congénito confirmado por mes
#   📋 tabla_todos_cg_casos_anio         4.7c 3 Eventos: Casos congénitos confirmados en el año
#   📊 graf_todos_cg_casos_acum_mes      4.8  3 Eventos: Casos congénitos acumulados en el año
#   📊 graf_todos_cg_estado_diag         5.2  3 Eventos: Estado del diagnóstico de los niños
#   📋 tabla_completitud_semaforo        6.3  Completitud del registro (semáforo)
#   📊 graf_todos_cg_casos_acum_mes_interactivo   BONUS  Versión interactiva de 4.8



# =============================================================================


# 0. Paquetes y datos ----------------------------------------------------------

pacman::p_load(here, tidyverse, scales, gt)

# Con tus bases: correr el script de indicadores.
# Deja creados los parámetros (anio_analisis, provincia_analisis), los
# criterios (categorias_sf_emb, positivos_manual_vih...), las tablas del año
# (sf_emb, ch_cg, vih_cg...) y las tablas de indicadores (tasa_sf,
# prevalencia_ch_depto...).
# ⚠️ Poné el nombre y la carpeta de tu script de indicadores.
source(here("indicadores.R"))




# 1. Preparar los datos -------------------------------------------------------
#
# ggplot2 no calcula indicadores: dibuja los números que le damos. Por eso
# primero se arma una tabla con los números listos, y después se grafica.
#
# Lo que hay que cuidar al preparar los datos:

#   - Usar lo que ya calculó el script de indicadores, sin volver a calcular.

#   - Formato largo: una fila por cada cosa que se dibuja (una barra, un
#     punto). Cada columna es algo del gráfico: eje x, eje y, color.

#   - Los ceros tienen que estar en la tabla: un mes o un departamento sin
#     casos tiene que aparecer con 0, no faltar.

#   - Mirar la tabla antes de graficar. Si un gráfico se ve raro, el
#     problema casi siempre está en la tabla.


## 1.1 Renombrar las tablas de indicadores -------------------------------------
# Cada tabla del script de indicadores tiene sus propios nombres de columna
# (casos, tasa_x1000, prevalencia_pct...). Para poder juntarlas, les ponemos
# a todas los mismos nombres y una etiqueta que diga qué indicador es.
#   rename(nuevo = viejo) -> cambia el nombre de una columna
#   mutate(...)           -> agrega columnas nuevas
# Las tablas de sífilis y Chagas son por departamento (con una fila final
# "Total provincial"); las de VIH son solo provinciales.

s1 <- tasa_sf |>
  rename(n = casos, N = nacidos_vivos, valor = tasa_x1000) |>
  mutate(codigo = "S1", indicador = "Tasa de sífilis congénita", evento = "Sífilis")

s6 <- prevalencia_sf_depto |>
  rename(n = casos, N = nacidos_vivos, valor = prevalencia_pct) |>
  mutate(codigo = "S6", indicador = "Prevalencia materna de sífilis", evento = "Sífilis")

c2 <- prevalencia_ch_depto |>
  rename(n = casos, N = nacidos_vivos, valor = prevalencia_pct) |>
  mutate(codigo = "C2", indicador = "Prevalencia materna de Chagas", evento = "Chagas")

c5 <- tasa_ch_cg_depto |>
  rename(n = casos, N = nacidos_madre_positiva, valor = tasa_pct) |>
  mutate(codigo = "C5", indicador = "Tasa de Chagas congénito", evento = "Chagas")

v1 <- tmi_vih |>
  rename(n = casos, N = nacidos_madre_positiva, valor = tmi_pct) |>
  mutate(codigo = "V1", indicador = "Tasa de TMI del VIH", evento = "VIH",
         departamento_residencia = "Total provincial")

v19 <- prevalencia_vih |>
  rename(n = casos, N = nacidos_vivos, valor = prevalencia_pct) |>
  mutate(codigo = "V19", indicador = "Prevalencia materna del VIH", evento = "VIH",
         departamento_residencia = "Total provincial")


## 1.2 Juntar todo en una sola tabla ------------------------------------------
# bind_rows() pone una tabla debajo de la otra. Funciona porque, después de
# renombrar, todas tienen las mismas columnas.

indicadores <- bind_rows(s1, s6, c2, c5, v1, v19)

indicadores   # 🔎


## 1.3 Tema y colores para todos los gráficos ---------------------------------
# Un tema guardado en un objeto se suma igual que cualquier capa: + tema_etmi

tema_etmi <- theme_minimal(base_size = 12) +
  theme(
    plot.title            = element_text(face = "bold"),
    plot.title.position   = "plot",     # título alineado con el borde izquierdo
    plot.caption          = element_text(color = "grey40", hjust = 0),
    plot.caption.position = "plot",
    panel.grid.minor      = element_blank()
  )

# Una sola paleta para todo el script: gráficos y tabla semáforo.
# Son colores de una misma familia (ColorBrewer), pensados para combinar
# entre sí. Se definen una vez acá y después se usan por su nombre: si se
# quiere cambiar la paleta, se cambia solo en este lugar.
azul       <- "#2c7bb6"   # barras de un solo color y valores altos del gradiente
azul_claro <- "#abd9e9"   # valores bajos del gradiente
verde      <- "#1a9641"   # semáforo: completo
amarillo   <- "#fdae61"   # semáforo: parcial
rojo       <- "#d7191c"   # semáforo: crítico
gris       <- "#666666"   # un color neutro, para cuando hace falta un tercer color

meses_abrev <- c("Ene", "Feb", "Mar", "Abr", "May", "Jun",
                 "Jul", "Ago", "Sep", "Oct", "Nov", "Dic")




# 2. APRENDER: un gráfico paso a paso ------------------------------------------
#
# Esta sección es para aprender. Los objetos g_paso0 a g_paso8 (👀) NO van
# al informe: el gráfico terminado está en 3.1, armado completo, sin
# depender de esta sección. Se podría borrar la sección 2 entera y el resto
# del script seguiría funcionando.
#
# Un mismo gráfico en nueve pasos (0 a 8). En cada paso se cambia UNA cosa.
# Pregunta del gráfico: ¿en qué departamentos la prevalencia materna de
# sífilis es más alta?
#
# La gramática de gráficos:
#   ggplot(datos, aes(...))        -> qué datos y qué columna va en cada eje
#   + geom_...()                   -> con qué forma se dibujan
#   + scale_...(), labs(), theme() -> escalas, textos y aspecto
# Cada "+" agrega una capa. Un gráfico guardado en un objeto se puede
# seguir completando: g_paso2 <- g_paso1 + otra_capa

# Los datos: la prevalencia materna de sífilis (S6) por departamento.
# Se saca la fila "Total provincial": no es un departamento y aparecería
# como una barra más.

prev_depto_sf <- indicadores |>
  filter(codigo == "S6", departamento_residencia != "Total provincial")

prev_depto_sf   # 🔎


## Paso 0: el gráfico sin editar nada ------------------------------------------
# Funciona, pero: los nombres se pisan, el orden es alfabético, no se sabe
# qué es "valor", ni de qué año, ni de dónde salen los datos.

g_paso0 <- ggplot(prev_depto_sf, aes(x = departamento_residencia, y = valor)) +
  geom_col()

g_paso0   # 👀


## Paso 1: barras horizontales y ordenadas -------------------------------------
# - Horizontales (x = valor, y = departamento): los nombres se leen sin
#   girar la cabeza.
# - fct_reorder(departamento, valor): ordena los departamentos por su valor.
#   Ordenado, el gráfico responde la pregunta de un vistazo.

g_paso1 <- ggplot(prev_depto_sf,
                  aes(x = valor, y = fct_reorder(departamento_residencia, valor))) +
  geom_col(width = 0.7)

g_paso1   # 👀


## Paso 2: los valores en el eje x --------------------------------------------
# scale_x_continuous() ajusta el eje x:
#   n.breaks = 10 -> cuántas marcas (números) tiene el eje: unas 10.
#                    Por defecto ggplot pone pocas y no se sabe cuánto vale
#                    cada barra.
#   expand = expansion(mult = c(0, 0.05)) -> el margen a cada lado.
#                    Izquierda 0: las barras arrancan pegadas al eje, en el 0.
#                    Derecha 0.05: un poco de aire después de la barra más larga.

g_paso2 <- g_paso1 +
  scale_x_continuous(n.breaks = 10, expand = expansion(mult = c(0, 0.05)))

g_paso2   # 👀


## Paso 3: probar números al lado de las barras -------------------------------
# Es muy común escribir un número al lado de cada barra. Acá, n/N.
# hjust = -0.1 pone el texto apenas a la derecha de la barra.

g_paso3 <- g_paso2 +
  geom_text(aes(label = paste0("(", n, "/", N, ")")),
            hjust = -0.1, size = 3.2, color = "grey30")

g_paso3   # 👀


## Paso 4: sacar los números ----------------------------------------------------
# Los números llenan el gráfico de texto y el valor ya se lee en el eje x.
# Mejor sacarlos.
# En ggplot una capa se SUMA con "+", pero no se puede restar. Para sacar
# los números se vuelve al paso anterior, que no los tenía. Por eso conviene
# guardar cada paso en su propio objeto.

g_paso4 <- g_paso2

g_paso4   # 👀


## Paso 5: color con un propósito: un gradiente --------------------------------
# El color repite el valor: más oscuro = prevalencia más alta.
# - aes(fill = valor): el relleno depende del valor.
# - scale_fill_gradient(): de azul_claro (valores bajos) a azul (valores
#   altos), los colores definidos en 1.3. Un solo color en distintas
#   intensidades se lee mejor que muchos colores.
# - guide = "none": sin leyenda, porque el valor ya se lee en el eje x.

g_paso5 <- g_paso4 +
  aes(fill = valor) +
  scale_fill_gradient(low = azul_claro, high = azul, guide = "none")

g_paso5   # 👀


## Paso 6: textos que explican ------------------------------------------------
# - Título: la conclusión, no la descripción. ⚠️ Escribilo después de mirar
#   TUS datos.
# - Subtítulo: qué se mide, dónde y cuándo.
# - Ejes: el eje x dice qué mide; el eje y no hace falta (son departamentos).
# - Fuente: siempre.

g_paso6 <- g_paso5 +
  labs(
    title    = "TÍTULO CON LA CONCLUSIÓN: escribilo después de mirar el gráfico",
    subtitle = paste0("Prevalencia materna de sífilis por departamento. ",
                      provincia_analisis, ", ", anio_analisis),
    x = "Embarazadas con sífilis / nacidos vivos (%)", y = NULL,
    caption  = "Fuente: SNVS 2.0 y estadísticas vitales. (Calculado en base a nacidos vivos)"
  )

g_paso6   # 👀


## Paso 7: sacar lo que sobra ------------------------------------------------
# - tema_etmi: fondo blanco, menos líneas, título en negrita.
# - Sin las líneas de grilla horizontales. Las verticales quedan, porque
#   guían la vista hasta el eje x.

g_paso7 <- g_paso6 +
  tema_etmi +
  theme(panel.grid.major.y = element_blank())

g_paso7   # 👀


## Paso 8 (opcional): probar otros temas ---------------------------------------
# ggplot trae varios temas listos. Para probar uno, cambiá theme_classic()
# por cualquiera de estos:
#   theme_gray()      -> el predeterminado: fondo gris, grilla blanca
#   theme_bw()        -> fondo blanco, borde y grilla gris
#   theme_minimal()   -> sin borde ni fondo, solo grilla (la base de tema_etmi)
#   theme_classic()   -> ejes con línea, sin grilla
#   theme_light()     -> como bw, con líneas más finas
#   theme_linedraw()  -> líneas negras finas y marcadas
#   theme_dark()      -> fondo oscuro
#   theme_void()      -> sin ejes ni grilla (útil para mapas)
# Se parte del paso 6, que todavía no tiene tema.
# ⚠️ Un tema completo reemplaza a tema_etmi: se pierden el título en negrita
#    y los demás ajustes del paso 7.

g_paso8 <- g_paso6 +
  theme_classic()

g_paso8   # 👀




# =============================================================================
# DESDE ACÁ: GRÁFICOS Y TABLAS DEL INFORME (📊 y 📋)
# =============================================================================


# 3. Gráficos por departamento ------------------------------------------------
#
# El mismo diseño del paso 7, aplicado a cada indicador. Cada uno es un
# gráfico aparte, con su propio eje: no se comparan los largos de las barras
# de un gráfico con los de otro.
#
# Cada gráfico se arma completo, de principio a fin. Los datos entran con
# |> : escribir  datos |> ggplot(aes(...))  es lo mismo que
# ggplot(datos, aes(...)). Así el filtro y el gráfico quedan juntos.
#
# VIH no aparece: en el script de indicadores sus indicadores son
# provinciales, no por departamento.

# Chagas congénito (C5) tampoco: tiene muy pocos casos por departamento
# para un gráfico.


## 3.1 Prevalencia materna de sífilis por departamento (S6) -------------------
# Es el gráfico que se construyó paso a paso en la sección 2, ya terminado.

graf_sifilis_emb_prev_depto <- indicadores |>
  filter(codigo == "S6", departamento_residencia != "Total provincial") |>
  ggplot(aes(x = valor, y = fct_reorder(departamento_residencia, valor),
             fill = valor)) +
  geom_col(width = 0.7) +
  scale_x_continuous(n.breaks = 10, expand = expansion(mult = c(0, 0.05))) +
  scale_fill_gradient(low = azul_claro, high = azul, guide = "none") +
  labs(
    title    = "TÍTULO CON LA CONCLUSIÓN: escribilo después de mirar el gráfico",
    subtitle = paste0("Prevalencia materna de sífilis por departamento. ",
                      provincia_analisis, ", ", anio_analisis),
    x = "Embarazadas con sífilis / nacidos vivos (%)", y = NULL,
    caption  = "Fuente: SNVS 2.0 y estadísticas vitales. (Calculado en base a nacidos vivos)"
  ) +
  tema_etmi +
  theme(panel.grid.major.y = element_blank())

# 📊📊📊 GRÁFICO DEL INFORME 📊📊📊
graf_sifilis_emb_prev_depto


## 3.2 Prevalencia materna de Chagas por departamento (C2) --------------------

graf_chagas_emb_prev_depto <- indicadores |>
  filter(codigo == "C2", departamento_residencia != "Total provincial") |>
  ggplot(aes(x = valor, y = fct_reorder(departamento_residencia, valor),
             fill = valor)) +
  geom_col(width = 0.7) +
  scale_x_continuous(n.breaks = 10, expand = expansion(mult = c(0, 0.05))) +
  scale_fill_gradient(low = azul_claro, high = azul, guide = "none") +
  labs(
    title    = "TÍTULO CON LA CONCLUSIÓN: escribilo después de mirar el gráfico",
    subtitle = paste0("Prevalencia materna de Chagas por departamento. ",
                      provincia_analisis, ", ", anio_analisis),
    x = "Embarazadas con Chagas / nacidos vivos (%)", y = NULL,
    caption  = "Fuente: SNVS 2.0 y estadísticas vitales. (Calculado en base a nacidos vivos)"
  ) +
  tema_etmi +
  theme(panel.grid.major.y = element_blank())

# 📊📊📊 GRÁFICO DEL INFORME 📊📊📊
graf_chagas_emb_prev_depto


## 3.3 Tasa de sífilis congénita por departamento (S1) ------------------------

graf_sifilis_cg_tasa_depto <- indicadores |>
  filter(codigo == "S1", departamento_residencia != "Total provincial") |>
  ggplot(aes(x = valor, y = fct_reorder(departamento_residencia, valor),
             fill = valor)) +
  geom_col(width = 0.7) +
  scale_x_continuous(n.breaks = 10, expand = expansion(mult = c(0, 0.05))) +
  scale_fill_gradient(low = azul_claro, high = azul, guide = "none") +
  labs(
    title    = "TÍTULO CON LA CONCLUSIÓN: escribilo después de mirar el gráfico",
    subtitle = paste0("Tasa de sífilis congénita por departamento. ",
                      provincia_analisis, ", ", anio_analisis),
    x = "Casos de sífilis congénita por 1.000 nacidos vivos", y = NULL,
    caption  = "Fuente: SNVS 2.0 y estadísticas vitales."
  ) +
  tema_etmi +
  theme(panel.grid.major.y = element_blank())

# 📊📊📊 GRÁFICO DEL INFORME 📊📊📊
graf_sifilis_cg_tasa_depto




# 4. Gráficos por mes ---------------------------------------------------------
#
# Qué vamos a graficar: casos por mes, en embarazadas y en niños.
#
# Por qué por mes: tenemos un solo año de datos.
# Por qué casos y no tasas: las tasas se dividen por los nacidos vivos, y
# ese dato lo tenemos por año, no por mes.
# Qué fecha se usa: fecha_ref, que es la fecha de apertura. Muestra cuándo
# se notificó el caso, no cuándo ocurrió.


## 4.1 Marcar qué registros son caso ------------------------------------------
# Agregamos una columna a cada tabla:
#   caso -> TRUE si cuenta como caso
# Usamos los mismos criterios del script de indicadores, así los números
# coinciden con los indicadores. Cada evento tiene su propio criterio.

# Embarazadas
marcas_sf <- sf_emb |>
  mutate(caso = clasificacion_final %in% categorias_sf_emb)

marcas_ch <- ch_emb |>
  mutate(caso = clasificacion %in% categorias_ch_emb)

marcas_vih <- vih_emb |>
  mutate(caso = clasificacion %in% "Positivo" |
           clasificacion_manual_del_caso %in% positivos_manual_vih)

# Congénito
marcas_sf_cg <- sf_cg |>
  mutate(caso = clasificacion_final %in% "Confirmado")

marcas_ch_cg <- ch_cg |>
  mutate(caso = clasificacion %in% "Confirmado")

marcas_vih_cg <- vih_cg |>
  mutate(caso = clasificacion %in% "Positivo")



## 4.2 Sífilis: contar los casos por mes, paso a paso -------------------------
# - month() saca el número de mes de la fecha (1 = enero ... 12 = diciembre).
# - group_by(mes) + summarise(): una fila por mes.
# - sum() de una columna TRUE/FALSE cuenta los TRUE.
# - complete(mes = 1:12): si algún mes no tuvo casos, lo agrega con 0.
#   Sin esto, ese mes no aparecería en el gráfico.

mensual_sf <- marcas_sf |>
  mutate(mes = month(fecha_ref)) |>
  group_by(mes) |>
  summarise(casos = sum(caso), .groups = "drop") |>
  complete(mes = 1:12, fill = list(casos = 0))

mensual_sf   # 🔎


## 4.3 Embarazadas con sífilis por mes -----------------------------------------
# - geom_col(): una barra por mes.
# - scale_x_continuous(breaks = 1:12, labels = meses_abrev): en el eje x
#   aparecen los 12 meses con su nombre (Ene, Feb...) en lugar de 1, 2...
# - scale_y_continuous(breaks = breaks_pretty(n = 3)): pocas marcas en el
#   eje y, en números redondos.
# - theme(panel.grid.major.x = element_blank()): saca las líneas verticales;
#   quedan las horizontales, que ayudan a leer el valor en el eje y.

graf_sifilis_emb_casos_mes <- ggplot(mensual_sf, aes(x = mes, y = casos)) +
  geom_col(fill = azul, width = 0.7) +
  scale_x_continuous(breaks = 1:12, labels = meses_abrev) +
  scale_y_continuous(breaks = breaks_pretty(n = 3),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(
    title    = "Embarazadas con sífilis por mes",
    subtitle = paste0(provincia_analisis, ", ", anio_analisis),
    x = NULL, y = "Casos",
    caption  = "Fuente: SNVS 2.0. Mes de la fecha de apertura del caso."
  ) +
  tema_etmi +
  theme(panel.grid.major.x = element_blank())

# 📊📊📊 GRÁFICO DEL INFORME 📊📊📊
graf_sifilis_emb_casos_mes


## 4.4 Los demás eventos: la misma cuenta, como función -------------------------
# Para Chagas, VIH y sífilis congénita la cuenta es igual que en 4.2.
# En lugar de copiar el código tres veces, lo convertimos en una función:
#   - function(tabla) { ... } -> "tabla" es el hueco: la tabla que se le da
#   - adentro va el mismo código de 4.2, con "tabla" en lugar de marcas_sf
# Después se usa la función con cada tabla marcada.

contar_por_mes <- function(tabla) {
  tabla |>
    mutate(mes = month(fecha_ref)) |>
    group_by(mes) |>
    summarise(casos = sum(caso), .groups = "drop") |>
    complete(mes = 1:12, fill = list(casos = 0))
}

mensual_ch    <- contar_por_mes(marcas_ch)
mensual_vih   <- contar_por_mes(marcas_vih)
mensual_sf_cg <- contar_por_mes(marcas_sf_cg)
mensual_ch_cg <- contar_por_mes(marcas_ch_cg)

mensual_ch      # 🔎
mensual_vih     # 🔎
mensual_sf_cg   # 🔎
mensual_ch_cg   # 🔎

## 4.5 Embarazadas con Chagas por mes ------------------------------------------
# El mismo gráfico que 4.3. Cambian la tabla y el título.

graf_chagas_emb_casos_mes <- ggplot(mensual_ch, aes(x = mes, y = casos)) +
  geom_col(fill = azul, width = 0.7) +
  scale_x_continuous(breaks = 1:12, labels = meses_abrev) +
  scale_y_continuous(breaks = breaks_pretty(n = 3),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(
    title    = "Embarazadas con Chagas por mes",
    subtitle = paste0(provincia_analisis, ", ", anio_analisis),
    x = NULL, y = "Casos",
    caption  = "Fuente: SNVS 2.0. Mes de la fecha de apertura del caso."
  ) +
  tema_etmi +
  theme(panel.grid.major.x = element_blank())

# 📊📊📊 GRÁFICO DEL INFORME 📊📊📊
graf_chagas_emb_casos_mes


## 4.6 Embarazadas con VIH por mes ---------------------------------------------
# Con tan pocos casos por mes, las subidas y bajadas pueden ser azar: no
# conviene sacar conclusiones de un mes solo.

graf_vih_emb_casos_mes <- ggplot(mensual_vih, aes(x = mes, y = casos)) +
  geom_col(fill = azul, width = 0.7) +
  scale_x_continuous(breaks = 1:12, labels = meses_abrev) +
  scale_y_continuous(breaks = breaks_pretty(n = 3),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(
    title    = "Embarazadas con VIH por mes",
    subtitle = paste0(provincia_analisis, ", ", anio_analisis),
    x = NULL, y = "Casos",
    caption  = "Fuente: SNVS 2.0. Mes de la fecha de apertura del caso."
  ) +
  tema_etmi +
  theme(panel.grid.major.x = element_blank(),
        aspect.ratio = 0.25)

# 📊📊📊 GRÁFICO DEL INFORME 📊📊📊
graf_vih_emb_casos_mes


## 4.7 Sífilis congénita por mes -----------------------------------------------
# El mismo gráfico, con los casos confirmados de sífilis congénita.
# Va achatado (aspect.ratio) y con barras más angostas, igual que Chagas
# congénito en 4.7b, para que los dos se puedan comparar.
# VIH congénito tiene muy pocos casos en el año para graficarlo por mes:
# alcanza con el total (la tabla de 4.7c).

graf_sifilis_cg_casos_mes <- ggplot(mensual_sf_cg, aes(x = mes, y = casos)) +
  geom_col(fill = azul, width = 0.5) +
  scale_x_continuous(breaks = 1:12, labels = meses_abrev) +
  scale_y_continuous(breaks = breaks_pretty(n = 3),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(
    title    = "Casos confirmados de sífilis congénita por mes",
    subtitle = paste0(provincia_analisis, ", ", anio_analisis),
    x = NULL, y = "Casos",
    caption  = "Fuente: SNVS 2.0. Incluye probables confirmados por clasificación manual."
  ) +
  tema_etmi +
  theme(panel.grid.major.x = element_blank(),
        aspect.ratio = 0.25)

# 📊📊📊 GRÁFICO DEL INFORME 📊📊📊
graf_sifilis_cg_casos_mes



## 4.7b Chagas congénito por mes ---------------------------------------------
# Con pocos casos, un eje de 0 a 2 ocupa toda la altura y un solo caso
# parece una barra enorme. Para que no engañe:
# - aspect.ratio = 0.25: el panel es 4 veces más ancho que alto.
# - coord_cartesian(ylim = ...): el mismo eje y que sífilis congénita (4.7).
#   max() toma el mes con más casos de los dos eventos, así ninguna barra
#   queda cortada.
# - El subtítulo dice el total del año, para leerlo desde el principio.

graf_chagas_cg_casos_mes <- ggplot(mensual_ch_cg, aes(x = mes, y = casos)) +
  geom_col(fill = azul, width = 0.5) +
  scale_x_continuous(breaks = 1:12, labels = meses_abrev) +
  scale_y_continuous(breaks = breaks_pretty(n = 3),
                     expand = expansion(mult = c(0, 0.1))) +
  coord_cartesian(ylim = c(0, max(mensual_sf_cg$casos, mensual_ch_cg$casos))) +
  labs(
    title    = "Casos confirmados de Chagas congénito por mes",
    subtitle = paste0(sum(mensual_ch_cg$casos), " casos en el año. ",
                      provincia_analisis, ", ", anio_analisis,
                      ". Misma escala que sífilis congénita"),
    x = NULL, y = "Casos",
    caption  = "Fuente: SNVS 2.0."
  ) +
  tema_etmi +
  theme(panel.grid.major.x = element_blank(),
        aspect.ratio = 0.25)

# 📊📊📊 GRÁFICO DEL INFORME 📊📊📊
graf_chagas_cg_casos_mes


## 4.7c Casos congénitos confirmados en el año (tabla) --------------------------
# El total del año de los tres eventos, tomado de los indicadores.

tabla_todos_cg_casos_anio <- indicadores |>
  filter(codigo %in% c("S1", "C5", "V1"),
         departamento_residencia == "Total provincial") |>
  select(indicador, casos = n)

# 📋📋📋 TABLA DEL INFORME 📋📋📋
tabla_todos_cg_casos_anio


## 4.8 Los tres eventos congénitos: casos acumulados en el año (líneas) --------
# Otro tipo de gráfico: líneas en lugar de barras.
# Con pocos casos por mes, la curva ACUMULADA se lee mejor que los casos de
# cada mes: no salta, y muestra a qué ritmo crece el total de cada evento.
# Al final de cada línea queda el total del año.

# 1) Contar por mes con la función de 4.4, agregar el nombre del evento y
#    juntar las tres tablas.
#    - bind_rows(): pone las tres tablas una debajo de la otra.
#    - group_by(evento) + cumsum(): suma acumulada mes a mes, por separado
#      para cada evento.

acumulado_cg <- bind_rows(
  contar_por_mes(marcas_sf_cg)  |> mutate(evento = "Sífilis"),
  contar_por_mes(marcas_ch_cg)  |> mutate(evento = "Chagas"),
  contar_por_mes(marcas_vih_cg) |> mutate(evento = "VIH")
) |>
  group_by(evento) |>
  mutate(acumulados = cumsum(casos)) |>
  ungroup()

acumulado_cg   # 🔎

# 2) El gráfico.
#    - color = evento: una línea por evento, cada una con su color.
#    - geom_step(): dibuja una escalera; el total sube cuando aparecen casos.
#    - El nombre de cada evento va escrito al final de su línea, con su
#      total. Por eso no hace falta leyenda (guide = "none"). El texto va
#      en gris oscuro para que se lea aunque la línea sea clara.
#    - coord_cartesian(xlim = c(1, 14)): deja lugar a la derecha para los
#      nombres.

etiquetas_finales <- acumulado_cg |>
  filter(mes == 12)

graf_todos_cg_casos_acum_mes <- ggplot(acumulado_cg,
                                       aes(x = mes, y = acumulados, color = evento)) +
  geom_step(linewidth = 1, direction = "mid") +
  geom_point(data = etiquetas_finales, size = 2.5) +
  geom_text(data = etiquetas_finales,
            aes(label = paste0(evento, ": ", acumulados)),
            hjust = -0.15, size = 3.6, fontface = "bold", color = "grey20") +
  scale_color_manual(values = c("Sífilis" = azul, "Chagas" = gris, "VIH" = azul_claro),
                     guide = "none") +
  scale_x_continuous(breaks = 1:12, labels = meses_abrev) +
  scale_y_continuous(breaks = breaks_pretty(n = 5)) +
  coord_cartesian(xlim = c(1, 14)) +
  expand_limits(y = 0) +
  labs(
    title    = "Casos congénitos confirmados acumulados en el año",
    subtitle = paste0(provincia_analisis, ", ", anio_analisis),
    x = NULL, y = "Casos acumulados",
    caption  = "Fuente: SNVS 2.0. Mes de la fecha de apertura del caso."
  ) +
  tema_etmi +
  theme(panel.grid.major.x = element_blank())

# 📊📊📊 GRÁFICO DEL INFORME 📊📊📊
graf_todos_cg_casos_acum_mes


## 4.9 Serie por año (para cuando haya más de un año) --------------------------
# Es el mismo tipo de gráfico, con el año en lugar del mes. Necesita una
# tabla con una fila por año, que todavía no tenemos.




# 5. Gráficos por evento ------------------------------------------------------
#
# Un gráfico que compara los tres eventos congénitos: de los niños
# notificados en el año, cuántos están confirmados, cuántos siguen
# sospechosos o en estudio, y cuántos se descartaron.
# Ayuda a entender las tasas de transmisión: se calculan solo con los
# niños que tienen diagnóstico cerrado (confirmados y descartados). Si
# muchos siguen en estudio, la tasa se apoya en pocos niños y puede
# cambiar cuando se cierren los seguimientos.


## 5.1 Una misma clasificación para los tres eventos ---------------------------
# Cada tabla nombra distinto el resultado del niño:
#   sífilis: "Confirmado", "Probable", "Sin pruebas reactivas"
#   Chagas:  "Confirmado", "Descartado", "Sospechoso", "Sin laboratorio"
#   VIH:     "Positivo", "Negativo", y otros
# Para ponerlos en un mismo gráfico, los traducimos a tres categorías
# comunes con case_when(): "Confirmado", "Sospechoso / en estudio" y
# "Descartado". TRUE ~ ... quiere decir "todo lo demás".
# Después count(estado) cuenta cuántos niños hay en cada categoría.
# ⚠️ Revisá los valores de tus tablas: count(sf_cg, clasificacion_final),
#    count(ch_cg, clasificacion), count(vih_cg, clasificacion)

estado_sf <- sf_cg |>
  mutate(estado = case_when(
    clasificacion_final == "Confirmado"            ~ "Confirmado",
    clasificacion_final == "Sin pruebas reactivas" ~ "Descartado",
    TRUE                                           ~ "Sospechoso / en estudio"
  )) |>
  count(estado) |>
  mutate(evento = "Sífilis")

estado_ch <- ch_cg |>
  mutate(estado = case_when(
    clasificacion == "Confirmado" ~ "Confirmado",
    clasificacion == "Descartado" ~ "Descartado",
    TRUE                          ~ "Sospechoso / en estudio"
  )) |>
  count(estado) |>
  mutate(evento = "Chagas")

estado_vih <- vih_cg |>
  mutate(estado = case_when(
    clasificacion == "Positivo" ~ "Confirmado",
    clasificacion == "Negativo" ~ "Descartado",
    TRUE                        ~ "Sospechoso / en estudio"
  )) |>
  count(estado) |>
  mutate(evento = "VIH")

# Juntar los tres conteos y calcular el % dentro de cada evento.
# - group_by(evento): el % se calcula por separado para cada evento.
# - factor(estado, levels = ...): fija el orden de las categorías en el
#   gráfico (confirmados primero). Acá el orden importa para leerlo.

estado_cg <- bind_rows(estado_sf, estado_ch, estado_vih) |>
  group_by(evento) |>
  mutate(pct = n / sum(n)) |>
  ungroup() |>
  mutate(estado = factor(estado, levels = c("Confirmado",
                                            "Sospechoso / en estudio",
                                            "Descartado")))

estado_cg   # 🔎


## 5.2 El gráfico: barras apiladas al 100 % ------------------------------------
# - position_fill(): cada barra suma 100 %. Sirve para comparar
#   proporciones entre eventos con cantidades de niños muy distintas.
#   reverse = TRUE pone los tramos en el orden de la leyenda: los
#   confirmados a la izquierda.
# - geom_text() con position_fill(vjust = 0.5, ...): el % y la cantidad en el
#   centro de cada tramo. if_else(pct >= 0.05, ...) no escribe nada en los
#   tramos muy chicos, donde el texto no entra.
# - Los colores son los de la paleta (1.3).

graf_todos_cg_estado_diag <- ggplot(estado_cg, aes(x = n, y = evento, fill = estado)) +
  geom_col(position = position_fill(reverse = TRUE), width = 0.6) +
  geom_text(aes(label = if_else(pct >= 0.05,
                                paste0(percent(pct, accuracy = 1), " (", n, ")"), "")),
            position = position_fill(vjust = 0.5, reverse = TRUE), size = 3.3) +
  scale_fill_manual(values = c("Confirmado"              = azul,
                               "Sospechoso / en estudio" = azul_claro,
                               "Descartado"              = "grey85")) +
  scale_x_continuous(labels = percent, expand = expansion(mult = c(0, 0.02))) +
  labs(
    title    = "Estado del diagnóstico de los niños notificados",
    subtitle = paste0("% de niños de cada evento. ", provincia_analisis, ", ", anio_analisis),
    x = NULL, y = NULL, fill = NULL,
    caption  = paste("Fuente: SNVS 2.0. Sífilis: casos notificados de sífilis congénita.",
                     "Chagas y VIH: niños expuestos. Entre paréntesis: cantidad de niños.")
  ) +
  tema_etmi +
  theme(legend.position = "top", legend.justification = "left",
        panel.grid = element_blank())

# 📊📊📊 GRÁFICO DEL INFORME 📊📊📊
graf_todos_cg_estado_diag




# 6. Calidad de los datos: tabla semáforo de completitud ------------------------
#
# Una sola tabla que compara los tres eventos: para cada variable, el % de
# registros con dato en cada base. Así se ve qué datos faltan antes de
# confiar en un indicador.
#   - filas: las variables (las más incompletas arriba)
#   - columnas: las seis bases, agrupadas por evento
#   - color: verde, amarillo o rojo, según el % completo
#
# Se calcula sobre las bases como vienen del sistema, no sobre las tablas
# de indicadores.


## 6.1 Las seis bases y las variables a evaluar --------------------------------
# ⚠️ Poné los nombres de TUS objetos: las bases tal como se importaron,
#    antes de limpiarlas o pasarlas a una fila por caso.
# Los nombres de la lista ("Chagas_Embarazadas"...) van a ser las columnas
# de la tabla: el "_" separa evento y población.

tablas <- list(
  "Chagas_Embarazadas"  = ChEmbarazadas_curso,
  "Chagas_Niños"        = ChCongenito_curso,
  "Sífilis_Embarazadas" = SifilisEmbarazadas_curso,
  "Sífilis_Niños"       = SifilisCongenito_curso,
  "VIH_Embarazadas"     = VIHEmbarazadas_curso,
  "VIH_Niños"           = VIHCongenito_curso
)

# Las variables que importan para los indicadores.
# ⚠️ Con los nombres como quedan después de clean_names().
vars_clave <- c("sexo_legal", "grupo_etario_diagnostico",
                "departamento_residencia", "fecha_apertura", "fecha_consulta",
                "establecimiento_de_carga", "fecha_estudio", "tecnica", "resultado",
                "clasificacion_manual_del_caso", "tratamiento")

umbral_verde    <- 0.95
umbral_amarillo <- 0.80


## 6.2 Calcular la completitud --------------------------------------------------
# completitud_tabla() hace lo mismo que la tabla semáforo que ya tenés:
# pasa la base a formato largo y calcula, por variable, el % de celdas que
# no son NA ni vacías.

completitud_tabla <- function(base) {
  base |>
    select(any_of(vars_clave)) |>                  # any_of: las que existan
    mutate(across(everything(), as.character)) |>
    pivot_longer(everything(), names_to = "variable", values_to = "valor") |>
    mutate(valor = str_trim(valor)) |>
    group_by(variable) |>
    summarise(pct = sum(!is.na(valor) & valor != "") / n(), .groups = "drop")
}

# map() aplica la función a cada base de la lista.
# bind_rows(.id = "tabla") junta los resultados y usa el nombre de cada
# base de la lista como valor de la columna tabla.
completitud <- map(tablas, completitud_tabla) |>
  bind_rows(.id = "tabla")

completitud   # 🔎


## 6.3 La tabla semáforo --------------------------------------------------------
# Para gt la tabla tiene que estar en formato ANCHO: una columna por base.
#   - pivot_wider() pasa de largo a ancho.
#   - rowMeans() calcula el promedio de cada fila, para ordenar: las
#     variables más incompletas quedan arriba.

semaforo_ancho <- completitud |>
  pivot_wider(names_from = tabla, values_from = pct) |>
  mutate(promedio = rowMeans(across(-variable), na.rm = TRUE)) |>
  arrange(promedio) |>
  select(-promedio)

semaforo_ancho   # 🔎

# - tab_spanner_delim(delim = "_"): usa el "_" de los nombres de columna
#   ("Chagas_Embarazadas") para armar el encabezado en dos niveles: arriba
#   el evento, abajo la población.
# - fmt_percent(): escribe los valores como porcentaje.
# - data_color(method = "bin"): pinta cada celda según el tramo en que cae.
#   El color del texto (blanco o negro) lo elige gt solo, según el fondo.
#     de 0 a umbral_amarillo       -> rojo
#     de umbral_amarillo a verde   -> amarillo
#     de umbral_verde a 100 %      -> verde
# - sub_missing(): escribe "—" donde la variable no existe en esa base.

tabla_completitud_semaforo <- semaforo_ancho |>
  gt(locale = "es") |>
  tab_header(
    title    = "Completitud del registro por variable y evento",
    subtitle = "% de registros con dato. Arriba, las variables más incompletas"
  ) |>
  tab_spanner_delim(delim = "_") |>
  cols_label(variable = "Variable") |>
  fmt_percent(columns = -variable, decimals = 0) |>
  data_color(
    columns  = -variable,
    method   = "bin",
    bins     = c(0, umbral_amarillo, umbral_verde, 1.0001),
    palette  = c(rojo, amarillo, verde),     # los colores definidos en 1.3
    na_color = "grey90"
  ) |>
  sub_missing(missing_text = "—") |>
  tab_source_note(paste0(
    "Verde ≥ ", umbral_verde * 100, " %; amarillo ", umbral_amarillo * 100, "-",
    umbral_verde * 100, " %; rojo < ", umbral_amarillo * 100, " %. ",
    "Faltantes: NA, celdas vacías y celdas con espacios. —: la variable no está en esa base. ",
    "Fuente: SNVS 2.0."))

# 📋📋📋 TABLA DEL INFORME 📋📋📋
tabla_completitud_semaforo




# BONUS: un gráfico interactivo -----------------------------------------------
#
# Los gráficos de ggplot son imágenes fijas. Un gráfico interactivo se ve
# en el navegador o en el panel Viewer de RStudio: al pasar el mouse
# aparece el valor de cada punto, se pueden ocultar series haciendo clic en
# la leyenda y descargar la imagen o los datos.
#
# Rehacemos el gráfico de casos congénitos acumulados (4.8) con highcharter,
# un paquete que usa la biblioteca Highcharts.
# ⚠️ Solo se ve en informes HTML: en un Word o un PDF no funciona.


pacman::p_load(highcharter)

# 1) Los datos: highcharter recibe cada línea como un vector de números,
#    uno por mes. pull() saca la columna acumulados como vector.

serie_sf  <- acumulado_cg |> filter(evento == "Sífilis") |> pull(acumulados)
serie_ch  <- acumulado_cg |> filter(evento == "Chagas")  |> pull(acumulados)
serie_vih <- acumulado_cg |> filter(evento == "VIH")     |> pull(acumulados)

# 2) El gráfico. En highcharter las capas se encadenan con |> (no con +).
#    - highchart(): un gráfico vacío.
#    - hc_xAxis(categories = meses_abrev): los meses en el eje x.
#    - hc_add_series(): agrega una línea. step = "center" la dibuja en
#      escalera, como geom_step(). Los colores son los de la paleta (1.3).
#    - hc_yAxis(): el eje y; allowDecimals = FALSE porque son casos.
#    - hc_tooltip(shared = TRUE): al pasar el mouse por un mes, muestra los
#      tres eventos juntos.
#    - hc_exporting(): agrega un menú para descargar la imagen o los datos.

graf_todos_cg_casos_acum_mes_interactivo <- highchart() |>
  hc_chart(type = "line") |>
  hc_xAxis(categories = meses_abrev) |>
  hc_add_series(name = "Sífilis", data = serie_sf,  color = azul,       step = "center") |>
  hc_add_series(name = "Chagas",  data = serie_ch,  color = gris,       step = "center") |>
  hc_add_series(name = "VIH",     data = serie_vih, color = azul_claro, step = "center") |>
  hc_title(text = "Casos congénitos confirmados acumulados en el año",
           align = "left") |>
  hc_subtitle(text = paste0(provincia_analisis, ", ", anio_analisis),
              align = "left") |>
  hc_yAxis(title = list(text = "Casos acumulados"), min = 0, allowDecimals = FALSE) |>
  hc_tooltip(shared = TRUE) |>
  hc_credits(enabled = TRUE, text = "Fuente: SNVS 2.0. Mes de la fecha de apertura del caso.") |>
  hc_exporting(enabled = TRUE)

# 📊📊📊 GRÁFICO DEL INFORME (interactivo) 📊📊📊
graf_todos_cg_casos_acum_mes_interactivo