# **<u>Proyecto de automatización de reportes en RStudio/Quarto</u>**

El presente repositorio tiene la función de contener las actividades prácticas del  **"Curso de automatización de reportes en R y Quarto para indicadores ETMI-Plus"** (2026).

En el repositorio encontrarán los archivos `.R` (R File) que contienen los scripts con los cuales trabajaremos en las clases y que tendrán que ir utilizando secuencialmente para alcanzar un reporte automatizado de indicadores ETMI-Plus.

El mismo está pensado para los siguientes eventos de notificación obligatoria en Argentina:

- VIH en embarazo
- VIH expuesto perinatal
- Sífilis en embarazadas
- Sífilis congénita
- Chagas crónico en embarazadas
- Chagas agudo congénito

Para garantizar la confidencialidad de los datos utilizados en el curso, no se suben los data sets en este repositorio. Pero se trata de reportes extraídos del SNVS 2.0, tienen esa estructura de columnas.

También encontrarán los materiales `.qmd` de Quarto que utilizaremos hacia el final del curso para renderizar nuestros reportes.


## Estructura del repositorio y flujo de trabajo

Los scripts están numerados para correrse en orden. Cada etapa toma lo que produjo la anterior:

```mermaid
flowchart LR
    A[1_Introducción e<br>importación] --> B[02.x Limpieza<br>por evento]
    B --> C[03.x Procesamiento<br>por evento]
    C --> D[procesamiento_general.R]
    D --> E[vinculacion.R]
    E --> F[indicadores.R]
    F --> G[graficos.R]
    G --> H[informe.qmd]
    H --> I[informe.html]
```

### Scripts

| Archivo | Etapa | Qué hace |
|---|---|---|
| `1_Introducción al lenguaje R e importación de ...` | Introducción | Primeros pasos en R (objetos, funciones, paquetes) e importación de las bases del SNVS 2.0. |
| `02.1_limpieza_chagas.R` | Limpieza | Depura la base de Chagas: nombres de variables, formatos de fecha, duplicados, valores faltantes e inconsistentes. |
| `02.2_limpieza_sifilis.R` | Limpieza | Lo mismo para la base de sífilis. |
| `02.3_limpieza_vih.R` | Limpieza | Lo mismo para la base de VIH. |
| `03.1_procesamiento_chagas.R` | Procesamiento | Clasifica los casos de Chagas (crónico en embarazadas y agudo congénito) y arma las variables que piden los indicadores. |
| `03.2_procesamiento_sifilis.R` | Procesamiento | Clasifica los casos de sífilis (en embarazadas y congénita) y arma sus variables. |
| `03.3_procesamiento_vih.R` | Procesamiento | Clasifica los casos de VIH (en embarazo y expuesto perinatal) y arma sus variables. |
| `procesamiento_general.R` | Integración | Junta las bases procesadas de los tres eventos en una estructura común. |
| `vinculacion.R` | Integración | Vincula los registros de personas gestantes con los de sus hijos/as para seguir la transmisión maternoinfantil. |
| `indicadores.R` | Análisis | Calcula los indicadores ETMI-Plus a partir de las bases integradas. |
| `graficos.R` | Visualización | Arma los gráficos, tablas y mapas del informe. |

### Reporte

| Archivo | Qué es |
|---|---|
| `informe.qmd` | Documento Quarto que reúne textos, indicadores y gráficos, y se renderiza como informe automatizado. |
| `informe.html` | El informe ya renderizado. |
| `estilos.css` | Hoja de estilos con el formato visual del informe HTML. |

### Carpetas y archivos de configuración

| Elemento | Qué contiene |
|---|---|
| `configuracion_inicial/` | Scripts de preparación del entorno, como la instalación y carga de paquetes. |
| `funciones/` | Funciones propias que se reutilizan en distintos scripts. |
| `imagenes/` | Logos e imágenes que se usan en el informe. |
| `mapas/` | Archivos geográficos para hacer los mapas provinciales y departamentales. |
| `curso_ops_2026.Rproj` | Archivo del proyecto de RStudio. Conviene abrir el repositorio desde acá para que las rutas relativas funcionen. |
| `.gitignore` | Indica qué archivos no se suben al repositorio, como las bases de datos, por confidencialidad. |

> **Nota:** muchos indicadores se adaptaron con fines pedagógicos según los datos disponibles. Lo importante es entender el flujo de trabajo (importar → limpiar → procesar → integrar → calcular → visualizar → reportar), para después adaptarlo a cada proyecto provincial.
