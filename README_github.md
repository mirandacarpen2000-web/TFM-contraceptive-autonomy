<div align="center">

# Beyond Uptake · Más allá del uptake

**Measuring sexual and reproductive health: what quantification makes visible and what it conceals**<br>
*Medir la salud sexual y reproductiva: lo que la cuantificación permite conocer y lo que invisibiliza*

![R](https://img.shields.io/badge/R-%E2%89%A5%204.3-276DC3?logo=r&logoColor=white)
![lavaan](https://img.shields.io/badge/lavaan-0.6--21-8A4FFF)
![survey](https://img.shields.io/badge/survey-complex%20design-2E8B57)
![Data](https://img.shields.io/badge/data-ENDES%202000%20%C2%B7%20INEI-E07A1F)
![Language](https://img.shields.io/badge/language-EN%20%C2%B7%20ES-555555)

Master's thesis · Trabajo de Fin de Máster<br>
Universidad Complutense de Madrid

[English](#english) · [Español](#español)

</div>

---

## English

Replication code for the Master's thesis *Beyond Uptake* (Master's in Sociology Applied to Social Problems, Complutense University of Madrid). A single R script reproduces every table and figure in the thesis, and the tables in Annex 4, from the original files of Peru's 2000 Demographic and Family Health Survey (ENDES).

> [!NOTE]
> Global family-planning indicators count whether women **use** contraception, not whether they **chose** to. Using Peru's Voluntary Surgical Contraception programme (AQV, 1996–2000) as a test case, this thesis asks how far contraceptive autonomy can be measured with data the Demographic and Health Surveys already collect, and what is lost in that quantification.

### What the script does

```mermaid
flowchart LR
    A[ENDES 2000<br>4 SPSS files] --> B[Merge and recode]
    B --> C[Informed Choice<br>CFA]
    B --> D[Decisional Authority<br>CFA]
    B --> E[Free Choice<br>formative index]
    C --> F[Measurement<br>invariance]
    C --> G[H3 · H4<br>weighted models]
    E --> G
    G --> H[Tables, figures<br>and Annex 4]
```

### Data

> [!IMPORTANT]
> The microdata are **not included** in this repository. They are publicly available from INEI's microdata portal: [link].

Four SPSS (.sav) files are needed, from modules 66, 67, 71 and 73 of the ENDES 2000: `rec0111.sav`, `REC22312.sav`, `REC84_91.sav` and `REC567_1.sav`. They can be in any folder or subfolder; the script searches for them inside the data folder you give it.

### How to run it

<details>
<summary><b>1. Install the packages</b> (click to expand)</summary>

Requirements: R (4.3 or later; the thesis was run with R 4.5.2).

```r
install.packages(c("tidyverse", "haven", "semTools", "survey", "sandwich", "lmtest",
                   "openxlsx", "officer", "flextable"))
install.packages("https://cran.r-project.org/src/contrib/Archive/lavaan/lavaan_0.6-21.tar.gz",
                 repos = NULL, type = "source")
```

</details>

**2. Run the script**

```
Rscript TFM_completo.R <data_folder> <output_folder>
```

- With no arguments, it looks for the data on the Desktop.
- With no output folder, it saves the outputs in `<data_folder>/Salidas`.
- A full run takes a few minutes, mostly because of the invariance models.

### Outputs

| Output | Content |
|---|---|
| `Resultados_EN.docx` · `Resultados_ES.docx` | All tables, in English and Spanish |
| `tablas_EN.xlsx` · `tablas_ES.xlsx` | The same tables in Excel |
| `Anexo4_tablas.docx` · `Anexo4_tablas.html` | The tables in Annex 4 of the thesis (in Spanish) |
| `figuras/EN` · `figuras/ES` | The figures, in English and Spanish |
| `csv/` | Each table as a CSV file |
| `summary_lavaan.txt` | Full output of the measurement models |

> [!TIP]
> All estimates are weighted with the survey's sample weight (V005). Proportions and regressions also account for the complex sample design (clusters V021, strata V022).

### Citation

Carpenter Achugar, M. (2026). *Más allá del uptake. Medir la salud sexual y reproductiva: lo que la cuantificación permite conocer y lo que invisibiliza* [Master's thesis, Complutense University of Madrid].

---

## Español

Código de replicación del Trabajo de Fin de Máster *Más allá del uptake* (Máster en Sociología Aplicada a los Problemas Sociales, Universidad Complutense de Madrid). Un único script de R reproduce todas las tablas y figuras del trabajo, y las tablas del Anexo 4, a partir de los archivos originales de la Encuesta Demográfica y de Salud Familiar (ENDES) 2000 del INEI.

> [!NOTE]
> Los indicadores globales de planificación familiar cuentan si las mujeres **usan** anticonceptivos, no si **eligieron** hacerlo. A partir del programa de Anticoncepción Quirúrgica Voluntaria (AQV, 1996–2000) en Perú, este trabajo pregunta hasta qué punto puede medirse la autonomía anticonceptiva con los datos que las Encuestas de Demografía y Salud ya producen, y qué se pierde en esa cuantificación.

### Qué hace el script

```mermaid
flowchart LR
    A[ENDES 2000<br>4 archivos SPSS] --> B[Fusión y recodificación]
    B --> C[Informed Choice<br>AFC]
    B --> D[Autoridad Decisional<br>AFC]
    B --> E[Free Choice<br>índice formativo]
    C --> F[Invarianza<br>de medición]
    C --> G[H3 · H4<br>modelos ponderados]
    E --> G
    G --> H[Tablas, figuras<br>y Anexo 4]
```

### Datos

> [!IMPORTANT]
> Los microdatos **no se incluyen** en este repositorio. Son de acceso público y se descargan del portal de microdatos del INEI: [enlace].

Se necesitan cuatro archivos en formato SPSS (.sav), de los módulos 66, 67, 71 y 73 de la ENDES 2000: `rec0111.sav`, `REC22312.sav`, `REC84_91.sav` y `REC567_1.sav`. Pueden estar en cualquier carpeta o subcarpeta; el script los busca dentro de la carpeta de datos que se le indique.

### Cómo ejecutarlo

<details>
<summary><b>1. Instalar los paquetes</b> (clic para desplegar)</summary>

Requisitos: R (4.3 o posterior; el trabajo se ejecutó con R 4.5.2).

```r
install.packages(c("tidyverse", "haven", "semTools", "survey", "sandwich", "lmtest",
                   "openxlsx", "officer", "flextable"))
install.packages("https://cran.r-project.org/src/contrib/Archive/lavaan/lavaan_0.6-21.tar.gz",
                 repos = NULL, type = "source")
```

</details>

**2. Ejecutar el script**

```
Rscript TFM_completo.R <carpeta_de_datos> <carpeta_de_salidas>
```

- Sin argumentos, busca los datos en el Escritorio.
- Sin carpeta de salidas, las guarda en `<carpeta_de_datos>/Salidas`.
- La ejecución completa tarda unos minutos, sobre todo por los modelos de invarianza.

### Salidas

| Salida | Contenido |
|---|---|
| `Resultados_ES.docx` · `Resultados_EN.docx` | Todas las tablas, en español y en inglés |
| `tablas_ES.xlsx` · `tablas_EN.xlsx` | Las mismas tablas en Excel |
| `Anexo4_tablas.docx` · `Anexo4_tablas.html` | Las tablas del Anexo 4 del trabajo |
| `figuras/ES` · `figuras/EN` | Las figuras, en español y en inglés |
| `csv/` | Cada tabla en un archivo CSV |
| `summary_lavaan.txt` | La salida completa de los modelos de medida |

> [!TIP]
> Todas las estimaciones están ponderadas con el peso muestral (V005). Las proporciones y regresiones incorporan además el diseño muestral complejo de la encuesta (conglomerados V021, estratos V022).

### Cita

Carpenter Achugar, M. (2026). *Más allá del uptake. Medir la salud sexual y reproductiva: lo que la cuantificación permite conocer y lo que invisibiliza* [Trabajo de Fin de Máster, Universidad Complutense de Madrid].
