# Replication package: "Beyond Uptake" / Paquete de replicación: «Más allá del uptake»

[English](#english) · [Español](#español)

---

## English

Code for the Master's thesis "Beyond Uptake. Measuring Sexual and Reproductive Health: What Quantification Makes Visible and What It Conceals" (*Más allá del uptake. Medir la salud sexual y reproductiva: lo que la cuantificación permite conocer y lo que invisibiliza*), Master's in Sociology Applied to Social Problems, Complutense University of Madrid.

The script reproduces every table and figure in the thesis, and the tables in Annex 4, from the original files of Peru's 2000 Demographic and Family Health Survey (ENDES), published by the National Institute of Statistics and Informatics (INEI).

### Data

The microdata are not included in this repository. They are publicly available from INEI's microdata portal: [https://www.gob.pe/institucion/inei/campa%C3%B1as/8604-encuesta-demografica-y-de-salud-familiar-endes].

Four SPSS (.sav) files are needed, from modules 66, 67, 71 and 73 of the ENDES 2000:

- `rec0111.sav`
- `REC22312.sav`
- `REC84_91.sav`
- `REC567_1.sav`

They can be in any folder or subfolder. The script searches for them inside the data folder you give it.

### How to run it

Requirements: R (4.3 or later; the thesis was run with R 4.5.2) and the packages tidyverse, haven, lavaan (0.6-21), semTools, survey, sandwich, lmtest, openxlsx, officer and flextable.

```r
install.packages(c("tidyverse", "haven", "semTools", "survey", "sandwich", "lmtest",
                   "openxlsx", "officer", "flextable"))
install.packages("https://cran.r-project.org/src/contrib/Archive/lavaan/lavaan_0.6-21.tar.gz",
                 repos = NULL, type = "source")
```

```
Rscript TFM_completo.R <data_folder> <output_folder>
```

- With no arguments, it looks for the data on the Desktop.
- With no output folder, it saves the outputs in `<data_folder>/Salidas`.
- A full run takes a few minutes, mostly because of the invariance models.

### Outputs

- `Resultados_EN.docx` and `Resultados_ES.docx`: all tables, in English and Spanish.
- `tablas_EN.xlsx` and `tablas_ES.xlsx`: the same tables in Excel.
- `Anexo4_tablas.docx` and `Anexo4_tablas.html`: the tables in Annex 4 of the thesis (in Spanish).
- `csv/`: each table as a CSV file.
- `figuras/EN` and `figuras/ES`: the figures, in English and Spanish.
- `summary_lavaan.txt`: full output of the measurement models.
- In the console: the figures for equation (7b), the partial version of the conjunctive rule.

All estimates are weighted with the survey's sample weight (V005). Proportions and regressions also account for the survey's complex sample design (clusters V021, strata V022).

### Citation

Carpenter Achugar, M. (2026). *Más allá del uptake. Medir la salud sexual y reproductiva: lo que la cuantificación permite conocer y lo que invisibiliza* [Master's thesis, Complutense University of Madrid] [Tentative, July, 2027].

---

## Español

Código del Trabajo de Fin de Máster «Más allá del uptake. Medir la salud sexual y reproductiva: lo que la cuantificación permite conocer y lo que invisibiliza» (Máster en Sociología Aplicada a los Problemas Sociales, Universidad Complutense de Madrid).

El script reproduce todas las tablas y figuras del trabajo, y las tablas del Anexo 4, a partir de los archivos originales de la Encuesta Demográfica y de Salud Familiar (ENDES) 2000 del INEI.

### Datos

Los microdatos no se incluyen en este repositorio. Son de acceso público y se descargan del portal de microdatos del INEI: [(https://www.gob.pe/institucion/inei/campa%C3%B1as/8604-encuesta-demografica-y-de-salud-familiar-endes)].

Se necesitan cuatro archivos en formato SPSS (.sav), de los módulos 66, 67, 71 y 73 de la ENDES 2000:

- `rec0111.sav`
- `REC22312.sav`
- `REC84_91.sav`
- `REC567_1.sav`

Pueden estar en cualquier carpeta o subcarpeta. El script los busca dentro de la carpeta de datos que se le indique.

### Cómo ejecutarlo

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

### Salidas

- `Resultados_ES.docx` y `Resultados_EN.docx`: todas las tablas, en español y en inglés.
- `tablas_ES.xlsx` y `tablas_EN.xlsx`: las mismas tablas en Excel.
- `Anexo4_tablas.docx` y `Anexo4_tablas.html`: las tablas del Anexo 4 del trabajo.
- `csv/`: cada tabla en un archivo CSV.
- `figuras/ES` y `figuras/EN`: las figuras, en español y en inglés.
- `summary_lavaan.txt`: la salida completa de los modelos de medida.
- En la consola: las cifras de la ecuación (7b), la versión parcial de la regla conjuntiva.

Todas las estimaciones están ponderadas con el peso muestral (V005). Las proporciones y regresiones incorporan además el diseño muestral complejo de la encuesta (conglomerados V021, estratos V022).

### Cita

Carpenter Achugar, M. (2026). *Más allá del uptake. Medir la salud sexual y reproductiva: lo que la cuantificación permite conocer y lo que invisibiliza* [Trabajo de Fin de Máster, Universidad Complutense de Madrid] [Tentativamente Julio, 2027].
