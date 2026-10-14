

# -------------------------------------------------------------------------
# Librerías ---------------------------------------------------------------
# -------------------------------------------------------------------------



pacman::p_load(
  rio,          # para importar datos
  here,         # para rutas relativas
  tidyverse,    # para manejo de datos y visualización
  lubridate,    # para formateo de columnas
  skimr,        # para obtener un resumen completo de la base
  janitor,      # para tablas de frecuencia y detección de duplicados
  naniar,        # para visualizar datos faltantes
  gt            # para tablas
)





# -------------------------------------------------------------------------
# Impotación de data sets -------------------------------------------------
# -------------------------------------------------------------------------



# Paso 1: listamos los archivos CSV y Excel que hay en la carpeta data.
#   pattern = "\\.(csv|xlsx)$" -> solo los que terminan en .csv o .xlsx
#   full.names = TRUE          -> con la ruta completa, para poder abrirlos
archivos <- list.files(here("data"), pattern = "\\.(csv)$", full.names = TRUE)



# Paso 2: importamos todos a la vez. Hay dos formas de hacerlo.

# a) Como objetos separados: cada archivo aparece en el Environment como un
#    objeto propio, con el nombre del archivo sin la extensión.
#    Precaución: los nombres de archivo no deben tener espacios ni empezar
#    con un número, porque se usan como nombres de objeto.

import_list(archivos) |>
  list2env(envir = .GlobalEnv)



# -------------------------------------------------------------------------
# Limpieza y normalización de datos CHAGAS --------------------------------
# -------------------------------------------------------------------------

#Exploracion data set------------------------------------------------------

# Gráfico con la cantidad de faltantes por variable:
gg_miss_var(ChCongenito_curso)

skim(ChCongenito_curso)




# Formateo Fechas-----------------------------------------------------------


cols_fecha <- c("Fecha Apertura", "Fecha consulta", "Fecha de toma de muestra")


a_fecha <- function(x) {
  if (inherits(x, "Date")) return(x)
  x <- str_sub(str_trim(as.character(x)), 1, 10)
  x_norm <- str_replace_all(x, "[/.]", "-")
  case_when(
    str_detect(x_norm, "^\\d{4}-\\d{1,2}-\\d{1,2}$") ~ ymd(x_norm, quiet = TRUE),
    str_detect(x_norm, "^\\d{1,2}-\\d{1,2}-\\d{4}$") ~ dmy(x_norm, quiet = TRUE),
    TRUE                                             ~ as.Date(NA)
  )
}

# Control ANTES de convertir
for (v in cols_fecha) {
  orig <- str_trim(as.character(ChCongenito_curso[[v]]))
  n_fallidas <- sum(orig != "" & !is.na(orig) & is.na(a_fecha(orig)))
  message(v, ": ", n_fallidas, " valores no interpretados")
}

ChCongenito_curso <- ChCongenito_curso %>%
  mutate(across(all_of(cols_fecha), a_fecha))

# Verificación
ChCongenito_curso %>%
  summarise(across(all_of(cols_fecha), list(clase = ~ class(.x)[1], n_NA = ~ sum(is.na(.x)))))





# -------------------------------------------------------------------------
# Calidad de los datos ----------------------------------------------------
# -------------------------------------------------------------------------



# Tabla semáforo de completitud por columna---------------------------------


datos <- ChCongenito_curso   # tu data frame

# Umbrales del semáforo (ajustalos a tu criterio)
umbral_verde    <- 0.95   # >= 95 %  -> verde
umbral_amarillo <- 0.80   # 80-95 %  -> amarillo; < 80 % -> rojo

# 1) Completitud por variable (NA, "" y espacios cuentan como faltante)
completitud <- map_dfr(names(ChCongenito_curso), function(v) {
  x     <- ChCongenito_curso[[v]]
  x_chr <- str_trim(as.character(x))
  
  n_total  <- length(x)
  n_na     <- sum(is.na(x))
  n_vacios <- sum(!is.na(x_chr) & x_chr == "")
  n_compl  <- n_total - n_na - n_vacios
  
  tibble(
    variable    = v,
    tipo        = class(x)[1],
    n_total     = n_total,
    n_NA        = n_na,
    n_vacios    = n_vacios,
    n_completos = n_compl,
    pct         = n_compl / n_total
  )
}) |>
  mutate(
    estado = case_when(
      pct >= umbral_verde    ~ "🟢 Completo",
      pct >= umbral_amarillo ~ "🟡 Parcial",
      TRUE                   ~ "🔴 Crítico"
    )
  ) |>
  arrange(pct)   # las columnas más incompletas arriba

# 2) Tabla semáforo
tabla_semaforo <- completitud |>
  gt() |>
  tab_header(
    title    = "Completitud del registro por variable",
    subtitle = paste0("Notificación de Chagas Congénito (n = ", nrow(datos), " registros)")
  ) |>
  cols_label(
    variable    = "Variable",
    tipo        = "Tipo",
    n_total     = "N total",
    n_NA        = "NA",
    n_vacios    = "Vacíos (\"\")",
    n_completos = "Completos",
    pct         = "% completo",
    estado      = "Estado"
  ) |>
  fmt_percent(columns = pct, decimals = 1) |>
  # Colores del semáforo
  tab_style(
    style     = list(cell_fill(color = "#C6EFCE"), cell_text(color = "#006100")),
    locations = cells_body(columns = c(pct, estado), rows = pct >= umbral_verde)
  ) |>
  tab_style(
    style     = list(cell_fill(color = "#FFEB9C"), cell_text(color = "#9C5700")),
    locations = cells_body(columns = c(pct, estado),
                           rows = pct >= umbral_amarillo & pct < umbral_verde)
  ) |>
  tab_style(
    style     = list(cell_fill(color = "#FFC7CE"), cell_text(color = "#9C0006")),
    locations = cells_body(columns = c(pct, estado), rows = pct < umbral_amarillo)
  ) |>
  tab_source_note(
    paste0("Criterio: verde ≥ ", umbral_verde * 100, "%, amarillo ≥ ",
           umbral_amarillo * 100, "%, rojo < ", umbral_amarillo * 100,
           "%. Se consideran faltantes NA, celdas vacías y solo espacios.")
  )

tabla_semaforo   # se muestra en el panel Viewer de RStudio

# 3) Exportar (opcional)
# gtsave(tabla_semaforo, "semaforo_completitud.html")
# gtsave(tabla_semaforo, "semaforo_completitud.png")   # requiere install.packages("webshot2")
# writexl::write_xlsx(completitud, "completitud.xlsx")




# Oportunidad de la notificación ------------------------------------------



# Umbrales de oportunidad en días (ajustalos al criterio de vigilancia que uses)
umbral_oportuno  <- 7    # <= 7 días   -> verde
umbral_aceptable <- 14   # 8-14 días   -> amarillo; > 14 -> rojo

# 1) Cálculo de la oportunidad (Fecha Apertura - fecha de referencia)
oportunidad <- ChCongenito_curso %>%
  mutate(
    fecha_referencia = coalesce(`Fecha consulta`, `Fecha de toma de muestra`),
    origen_referencia = case_when(
      !is.na(`Fecha consulta`)            ~ "Fecha consulta",
      !is.na(`Fecha de toma de muestra`)  ~ "Fecha de toma de muestra (reemplazo)",
      TRUE                                ~ "Sin fecha de referencia"
    ),
    dias_notificacion = as.numeric(`Fecha Apertura` - fecha_referencia),
    categoria = case_when(
      is.na(dias_notificacion)              ~ "Sin dato",
      dias_notificacion < 0                 ~ "Inconsistente (apertura anterior)",
      dias_notificacion <= umbral_oportuno  ~ "Oportuna",
      dias_notificacion <= umbral_aceptable ~ "Demorada",
      TRUE                                  ~ "Muy demorada"
    ),
    categoria = factor(categoria, levels = c("Oportuna", "Demorada", "Muy demorada",
                                             "Inconsistente (apertura anterior)", "Sin dato"))
  )







# 2) Opcional: una fila por caso (tu base tiene 391 filas pero 167 Id Evento caso distintos)
#    Si cada fila es una determinación del mismo caso, conviene medir por caso.
por_caso <- TRUE
if (por_caso) {
  oportunidad <- oportunidad %>%
    arrange(`Id Evento caso`, `Fecha Apertura`) %>%
    distinct(`Id Evento caso`, .keep_all = TRUE)
}

# 3) Resumen general
resumen <- oportunidad %>%
  count(categoria, .drop = FALSE) %>%
  mutate(pct = n / sum(n))

tabla_resumen <- resumen %>%
  gt() %>%
  tab_header(
    title    = "Oportunidad de la notificación",
    subtitle = "Días entre Fecha de Apertura y Fecha de consulta (o toma de muestra si falta)"
  ) %>%
  cols_label(categoria = "Categoría", n = "N", pct = "%") %>%
  fmt_percent(columns = pct, decimals = 1) %>%
  tab_style(list(cell_fill("#C6EFCE"), cell_text(color = "#006100")),
            cells_body(rows = categoria == "Oportuna")) %>%
  tab_style(list(cell_fill("#FFEB9C"), cell_text(color = "#9C5700")),
            cells_body(rows = categoria == "Demorada")) %>%
  tab_style(list(cell_fill("#FFC7CE"), cell_text(color = "#9C0006")),
            cells_body(rows = categoria %in% c("Muy demorada", "Inconsistente (apertura anterior)"))) %>%
  tab_style(list(cell_fill("#D9D9D9")),
            cells_body(rows = categoria == "Sin dato")) %>%
  tab_source_note(paste0("Oportuna: 0-", umbral_oportuno, " días; demorada: ",
                         umbral_oportuno + 1, "-", umbral_aceptable,
                         " días; muy demorada: > ", umbral_aceptable, " días."))

tabla_resumen

# 4) Estadísticos de los días de demora (solo valores válidos, >= 0)
oportunidad %>%
  filter(!is.na(dias_notificacion), dias_notificacion >= 0) %>%
  summarise(
    n       = n(),
    media   = mean(dias_notificacion),
    mediana = median(dias_notificacion),
    p25     = quantile(dias_notificacion, 0.25),
    p75     = quantile(dias_notificacion, 0.75),
    p90     = quantile(dias_notificacion, 0.90),
    max     = max(dias_notificacion)
  )

# 5) Semáforo por establecimiento de carga
por_establecimiento <- oportunidad %>%
  group_by(`Establecimiento de Carga`) %>%
  summarise(
    n_casos      = n(),
    mediana_dias = median(dias_notificacion[dias_notificacion >= 0], na.rm = TRUE),
    pct_oportuna = mean(categoria == "Oportuna"),
    pct_sin_dato = mean(categoria == "Sin dato"),
    .groups = "drop"
  ) %>%
  arrange(pct_oportuna)

tabla_establecimiento <- por_establecimiento %>%
  gt() %>%
  tab_header(title = "Oportunidad de la notificación por establecimiento de carga") %>%
  cols_label(`Establecimiento de Carga` = "Establecimiento", n_casos = "N casos",
             mediana_dias = "Mediana (días)", pct_oportuna = "% oportuna",
             pct_sin_dato = "% sin dato") %>%
  fmt_percent(columns = c(pct_oportuna, pct_sin_dato), decimals = 1) %>%
  fmt_number(columns = mediana_dias, decimals = 0) %>%
  tab_style(list(cell_fill("#C6EFCE"), cell_text(color = "#006100")),
            cells_body(columns = pct_oportuna, rows = pct_oportuna >= 0.80)) %>%
  tab_style(list(cell_fill("#FFEB9C"), cell_text(color = "#9C5700")),
            cells_body(columns = pct_oportuna, rows = pct_oportuna >= 0.50 & pct_oportuna < 0.80)) %>%
  tab_style(list(cell_fill("#FFC7CE"), cell_text(color = "#9C0006")),
            cells_body(columns = pct_oportuna, rows = pct_oportuna < 0.50))

tabla_establecimiento

# 6) Gráfico de distribución de la demora
oportunidad %>%
  filter(!is.na(dias_notificacion)) %>%
  ggplot(aes(dias_notificacion)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "white") +
  geom_vline(xintercept = c(umbral_oportuno, umbral_aceptable), linetype = "dashed") +
  labs(x = "Días entre consulta y apertura", y = "Casos",
       title = "Distribución de la demora en la notificación") +
  theme_minimal()






