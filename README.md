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


## Estructura del repositorio

El repositorio tiene dos tipos de archivos:

- **El flujo del informe:** configuración → funciones → indicadores → gráficos y mapas → informe Quarto. Es lo que se corre para obtener el reporte automatizado.
- **Los scripts de clase:** muestran paso a paso la limpieza y el procesamiento de cada evento. Sirven para entender qué hacen las funciones por dentro, pero el informe no los usa.

```mermaid
flowchart TD
    subgraph INF["📊 Flujo del informe"]
        CFG["⚙️ configuración<br>(SE EDITA)"] --> FUN["🧰 funciones/<br>(NO SE TOCA)"]
        FUN --> I["indicadores.R"]
        I --> G["graficos.R"]
        I --> M["mapas/"]
        G --> Q["informe.qmd → informe.html"]
        M --> Q
    end

    subgraph CLA["📚 Scripts de clase"]
        A["1_Introducción"] --> B["02.x Limpieza"]
        B --> C["03.x Procesamiento"]
        C --> V["vinculacion.R"]
    end
```

### 📊 Flujo del informe

| Archivo / carpeta | Qué es |
|---|---|
| `configuracion_inicial/` | **Lo único que se edita.** Para cada evento (Chagas `_ch`, sífilis `_sf`, VIH `_vih`) tiene los diccionarios de técnicas y resultados, las columnas que se usan, la fecha de referencia para los indicadores y los criterios de clasificación. Solo crea objetos: no toca ningún dato. |
| `funciones/` | Funciones que **no se modifican**: `reordenar_por_caso()`, que pasa la base multirregistro del SNVS 2.0 (una fila por prueba) a una fila por caso y sirve para los tres eventos, y las funciones de clasificación, una por evento. |
| `indicadores.R` | Calcula los indicadores ETMI-Plus de VIH, sífilis y Chagas a partir de la tabla por caso y la clasificación. |
| `graficos.R` | Visualizaciones con `ggplot2`: completitud, series temporales, comparación entre jurisdicciones y semaforización. |
| `mapas/` | Mapas de los indicadores por departamento y región sanitaria. Se cargan con `source("mapas/mapas.R")`. |
| `informe.qmd` | Documento Quarto que corre los scripts anteriores con `source()` y arma el informe con gráficos, mapas y tablas. También muestra las partes y opciones de un archivo Quarto. |
| `informe.html` | El informe renderizado. |
| `estilos.css` | Estilos visuales del informe HTML. |
| `imagenes/` | Imágenes que usa el informe. |

### 📚 Scripts de clase

Están numerados para seguirlos en orden durante el curso. Muestran a mano lo que en el flujo del informe hacen las funciones.

| Archivo | Qué muestra |
|---|---|
| `1_Introducción al lenguaje R e importación de ...` | Primeros pasos en R e importación de las bases del SNVS 2.0. |
| `02.1_limpieza_chagas.R` · `02.2_limpieza_sifilis.R` · `02.3_limpieza_vih.R` | Limpieza de cada base: nombres de columnas, fechas y completitud. |
| `03.1_procesamiento_chagas.R` · `03.2_procesamiento_sifilis.R` · `03.3_procesamiento_vih.R` | Paso de la base multirregistro a una fila por caso y clasificación de los casos, evento por evento. |
| `procesamiento_general.R` | Ejemplo de procesamiento de datos |
| `vinculacion.R` | Ejercicio exploratorio: cuántas embarazadas notificadas se corresponden con los hijos/as notificados. No se usa en el informe. |

### Otros archivos

| Archivo | Qué es |
|---|---|
| `curso_ops_2026.Rproj` | Proyecto de RStudio: abrir el repositorio desde acá para que funcionen las rutas. |
| `.gitignore` | Deja afuera las bases de datos, por confidencialidad. |

### ¿Cómo adaptarlo a otra provincia?

Casi todo se ajusta en el script de configuración:

- **Técnicas o resultados con otro nombre:** se agregan al diccionario. Lo de la izquierda tiene que coincidir exacto con la base.
- **Columnas distintas:** se suman o se sacan de las listas `cols_caso_*`.
- **Fecha de nacimiento (Chagas congénito):** si la base la tiene, se escribe el nombre de la columna en `col_fecha_nacimiento_ch`.
- **Fecha para los indicadores:** se cambia en `col_fecha_ref_*`.
