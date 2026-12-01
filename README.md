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

El repositorio está organizado en tres capas: **lo que se edita** (configuración), **lo que no se toca** (funciones) y **lo que se corre** (scripts de análisis). Así cada provincia puede adaptar el flujo a sus bases sin modificar las funciones.

```mermaid
flowchart TD
    CFG["⚙️ configuracion.R<br>diccionarios, columnas y criterios<br>(SE EDITA)"]
    FUN["🧰 funciones/<br>multirregistro → una fila por caso<br>clasificación por evento<br>(NO SE TOCA)"]

    A["1_Introducción<br>R e importación"] --> B["02.x Limpieza<br>por evento"]
    B --> C["03.x Procesamiento<br>por evento"]
    CFG -.source.-> C
    FUN -.source.-> C
    C --> V["vinculacion.R<br>embarazadas ↔ congénitos"]
    V --> I["indicadores.R<br>indicadores ETMI-Plus"]
    I --> G["graficos.R<br>ggplot2"]
    I --> M["mapas/<br>mapas provinciales"]
    G --> Q["informe.qmd → informe.html"]
    M --> Q
```

### 1. Configuración y funciones

| Archivo / carpeta | Qué es |
|---|---|
| `configuracion_inicial/configuracion.R` ⚠️ | **El único archivo que se edita.** Tiene, para cada evento (Chagas `_ch`, sífilis `_sf`, VIH `_vih`): diccionarios de técnicas y de resultados, columnas que se usan (caso, muestra, prueba, resultado, salida), fecha de referencia para los indicadores y criterios de clasificación. Solo crea objetos: no toca ningún dato. |
| `funciones/` | Funciones que se cargan con `source()` y **no se modifican**: `reordenar_por_caso()`, que pasa la base multirregistro del SNVS 2.0 (una fila por prueba) a **una fila por caso** y es la misma para los tres eventos, y las funciones de **clasificación**, una por evento porque cada uno tiene su propio criterio. |

### 2. Scripts de trabajo (en orden)

| Archivo | Qué hace |
|---|---|
| `1_Introducción al lenguaje R e importación de ...` | Primeros pasos en R e importación de las bases del SNVS 2.0. |
| `02.1_limpieza_chagas.R` · `02.2_limpieza_sifilis.R` · `02.3_limpieza_vih.R` | Limpieza de cada base (nombres de columnas, fechas) y revisión de la completitud de las variables. |
| `03.1_procesamiento_chagas.R` · `03.2_procesamiento_sifilis.R` · `03.3_procesamiento_vih.R` | Cargan la configuración y las funciones, pasan cada base a una fila por caso y clasifican los casos. Trabajan **en paralelo** la base de congénitos (`_cg`) y la de embarazadas (`_emb`), sin apilarlas. La clasificación queda en una tabla aparte. |
| `procesamiento_general.R` ⚠️ | Plantilla del proyecto grupal: los participantes completan el código, aplican las funciones y editan los diccionarios para su provincia. |
| `vinculacion.R` | Vincula los casos congénitos con las embarazadas a través del DNI del responsable a cargo, para seguir la transmisión maternoinfantil. |
| `indicadores.R` | Calcula los indicadores ETMI-Plus de VIH, sífilis y Chagas (tasa de transmisión maternoinfantil, coberturas de tamizaje, prevalencias maternas) a partir de la tabla por caso y la clasificación. Incluye los umbrales de semaforización. |
| `graficos.R` | Módulo de visualización con `ggplot2`: completitud de las bases, series temporales, comparación entre jurisdicciones y semaforización. Reutiliza lo calculado en `indicadores.R`. Los productos finales están marcados para encontrarlos fácil. |

### 3. Mapas y reporte

| Archivo / carpeta | Qué es |
|---|---|
| `mapas/` | Clase de mapas: indicadores por departamento y región sanitaria (ejemplo con Mendoza). |
| `imagenes/` | Imágenes que usa el informe. |
| `informe.qmd` | Documento Quarto que reúne los gráficos, mapas y tablas y, a la vez, muestra las partes y opciones de un archivo Quarto. |
| `informe.html` | El informe ya renderizado. |
| `estilos.css` | Estilos visuales del informe HTML. |
| `curso_ops_2026.Rproj` | Proyecto de RStudio: abrir el repositorio desde acá para que funcionen las rutas con `here()`. |
| `.gitignore` | Deja afuera del repositorio las bases de datos, por confidencialidad. |

### ¿Cómo adaptarlo a otra provincia?

Casi todo se ajusta en `configuracion.R`:

- **Técnicas o resultados con otro nombre:** se agregan al diccionario correspondiente. Lo de la izquierda tiene que coincidir exacto con la base.
- **Columnas distintas:** se suman o se sacan de las listas `cols_caso_*`.
- **Fecha de nacimiento (Chagas congénito):** si tu base la tiene, escribí el nombre de la columna en `col_fecha_nacimiento_ch`.
- **Fecha para los indicadores:** se cambia en `col_fecha_ref_*`.

> Muchos indicadores se adaptaron con fines pedagógicos según los datos disponibles. Lo importante es entender el flujo (importar → limpiar → una fila por caso → clasificar → vincular → calcular → visualizar → reportar) para después adaptarlo a cada proyecto provincial.
