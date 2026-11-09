# Paquete de replicación: «Más allá del uptake»

Código del Trabajo de Fin de Máster «Más allá del uptake. Medir la salud sexual y reproductiva: lo que la cuantificación permite conocer y lo que invisibiliza» (Máster en Sociología Aplicada a los Problemas Sociales, Universidad Complutense de Madrid).

El script reproduce todas las tablas y figuras del trabajo, y las tablas del Anexo 4, a partir de los archivos originales de la Encuesta Demográfica y de Salud Familiar (ENDES) 2000 del INEI.

## Datos

Los microdatos no se incluyen en este repositorio. Son de acceso público y se descargan del portal de microdatos del INEI: (https://proyectos.inei.gob.pe/microdatos/).

Se necesitan cuatro archivos en formato SPSS (.sav), de los módulos 66, 67, 71 y 73 de la ENDES 2000:

- `rec0111.sav`
- `REC22312.sav`
- `REC84_91.sav`
- `REC567_1.sav`

Pueden estar en cualquier carpeta o subcarpeta. El script los busca dentro de la carpeta de datos que se le indique.

## Cómo ejecutarlo

Requisitos: R (4.3 o posterior; el trabajo se ejecutó con R 4.5.2) y los paquetes tidyverse, haven, lavaan (0.6-21), semTools, survey, sandwich, lmtest, openxlsx, officer y flextable.

```r
install.packages(c("tidyverse", "haven", "semTools", "survey", "sandwich", "lmtest",
                   "openxlsx", "officer", "flextable"))
install.packages("https://cran.r-project.org/src/contrib/Archive/lavaan/lavaan_0.6-21.tar.gz",
                 repos = NULL, type = "source")
```

```
Rscript TFM_completo.R <carpeta_de_datos> <carpeta_de_salidas>
```

- Sin argumentos, busca los datos en el Escritorio.
- Sin carpeta de salidas, las guarda en `<carpeta_de_datos>/Salidas`.
- La ejecución completa tarda unos minutos, sobre todo por los modelos de invarianza.

## Salidas

- `Resultados_ES.docx` y `Resultados_EN.docx`: todas las tablas, en español y en inglés.
- `tablas_ES.xlsx` y `tablas_EN.xlsx`: las mismas tablas en Excel.
- `Anexo4_tablas.docx` y `Anexo4_tablas.html`: las tablas del Anexo 4 del trabajo.
- `csv/`: cada tabla en un archivo CSV.
- `figuras/ES` y `figuras/EN`: las figuras.
- `summary_lavaan.txt`: la salida completa de los modelos de medida.
- En la consola: las cifras de la ecuación (7b), la versión parcial de la regla conjuntiva.

Todas las estimaciones están ponderadas con el peso muestral (V005). Las proporciones y regresiones incorporan además el diseño muestral complejo de la encuesta (conglomerados V021, estratos V022).

## Cita

Carpenter Achugar, M. (2026). *Más allá del uptake. Medir la salud sexual y reproductiva: lo que la cuantificación permite conocer y lo que invisibiliza* [Trabajo de Fin de Máster, Universidad Complutense de Madrid].
