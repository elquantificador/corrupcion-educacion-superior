# Ficha del artículo

Es el único lugar con datos propios del artículo; el README es igual en todos
los repositorios.

## Identificación

- **Título:** Corrupción y acceso a la educación superior pública: ¿centralizar el ingreso a universidades?
- **Descripción del repositorio:** Artículo del Quantificador sobre corrupción en ámbitos educativos.
- **Autoría:** Romina Estévez
- **Fecha de publicación:** 2023-07-30
- **Artículo publicado:** https://elquantificador.org/post/politica/2023-07-30-corrupcion-y-acceso-a-la-educacion-superior-publica-en-ecuador/
- **Categoría:** Política (el sitio también lo clasifica en Educación y en Valores y comportamiento)
- **Edición:** Febrero - Agosto 2023

## Estado

Publicado el 2023-07-30. El repositorio se adaptó a la estructura de la
plantilla en noviembre de 2026: `Rscript MASTER.R` corre de punta a punta y
reproduce las cifras de las figuras publicadas.

## Pregunta y alcance

El artículo pregunta cómo ha influido el sistema de ingreso a la universidad
pública (examen centralizado o ingreso descentralizado) en la corrupción en
ámbitos educativos en Ecuador. Usa las rondas 2004 a 2019 del Barómetro de las
Américas de LAPOP para estimar, con diseño muestral (UPM `upm`, estrato
`estratopri`, ponderador `weight1500`), el porcentaje de personas que pagaron
un soborno en escuelas o colegios en los últimos 12 meses (`exc16`) y el
porcentaje que considera justificable pagar un soborno (`ctol`). La unidad de
análisis son las personas encuestadas, con cobertura nacional.

## Requisitos

- R 4.5.2 (versión con la que se verificó la corrida de noviembre de 2026).
- Paquetes de R: dplyr, ggplot2, purrr, scales, survey, tidyverse. Las
  versiones usadas quedan en `outputs/tables/session_info.txt`.
- No se requieren pasos manuales: la base ya está en `data/raw/`.

## Fuentes de datos

| Fuente | Institución | Periodo | Acceso | Script |
|---|---|---|---|---|
| Barómetro de las Américas (AmericasBarometer), Ecuador, base preparada por LIDE | LAPOP (Latin American Public Opinion Project, Vanderbilt University), www.LapopSurveys.org | Rondas 2004, 2006, 2008, 2010, 2012, 2014, 2016 y 2019 | Descarga manual desde LAPOP Lab; no se redistribuye | `code/analysis/01_describe_coimas.R` |

Las bases del Barómetro de las Américas (AmericasBarometer) no se incluyen en
este repositorio. El acuerdo de uso de LAPOP Lab no permite distribuir,
compartir ni publicar los datos en ninguna forma; solo permite compartir el
código de replicación. Descárgalas gratis desde el sitio oficial de LAPOP Lab,
en el Center for Global Democracy de Vanderbilt University:
https://www.vanderbilt.edu/center-for-global-democracy/data/
Al entrar aceptas su acuerdo de uso. Toda publicación que use estos datos debe
incluir la nota: "These data were supplied by LAPOP Lab at Vanderbilt
University, which takes no responsibility for any interpretation of the data."

`data/raw/ab_04_19.csv` es el subconjunto de Ecuador, rondas 2004 a 2019
(17.992 filas), del archivo combinado de LAPOP (Grand Merge). Para
reproducirlo, descarga el Grand Merge desde el sitio de LAPOP Lab, filtra
Ecuador y las rondas 2004 a 2019 y guárdalo como `data/raw/ab_04_19.csv`.

## Salidas

- `outputs/graphs/grafico_pago_coimas.png`: porcentaje de personas que pagaron
  coimas en planteles educativos en los últimos 12 meses, por ronda, con
  intervalos de confianza del 95 % (primer gráfico del artículo).
- `outputs/graphs/grafico_pago_coimas_justificable.png`: porcentaje de
  personas que consideran justificable pagar un soborno, por ronda (segundo
  gráfico).
- `outputs/graphs/grafico_postulantes.png`: figura antigua; ningún script ni
  el texto la usan.
- `outputs/tables/session_info.txt`: registro de la corrida.

Las figuras de `article/images/` son las publicadas y el pipeline no las
sobrescribe. La corrida de noviembre de 2026 reproduce las cifras de esas
figuras y del texto (9,2 % en 2014 y cerca de 22 % en 2016 y 2019); solo
cambia el color del texto de los ejes, por la versión actual de ggplot2.

## Cambios al adaptar el repositorio

- `code/LAPOP.R` pasó a `code/analysis/01_describe_coimas.R`.
- `data/ab_04_19.csv` pasó a `data/raw/`; las figuras de `figures/` a
  `outputs/graphs/`; el informe `report/` (Rmd, HTML, Word y referencias) a
  `documentation/archive/report/`, sin cambios.
- En el script solo cambiaron las rutas, la instalación condicional de
  paquetes por `library()` (se quitó `here`, que no se usaba) y la descarga
  condicional de la base, que apuntaba a una URL que ya no existe.

## README anterior

Texto del README de este repositorio antes de adoptar el README estándar,
conservado sin cambios de contenido para no perder información.

### Corrupción y acceso a la educación superior pública: ¿centralizar el ingreso a universidades?

Este repositorio almacena todos los archivos necesarios para el análisis de la corrupción en el acceso a la educación superior en Ecuador utilizando la encuesta de LAPOP.

### Requisitos

- R (se recomienda usar RStudio).
- Paquetes de R que se instalarán automáticamente al ejecutar los scripts.
- Opcionalmente LaTeX para compilar el artículo en PDF.

### Como ejecutar el análisis

Se tienen dos opciones para replicar el análisis:

1. Clonar el repositorio utilizando Git y GitHub y ejecutar los scripts.

2. Descargar un archivo comprimido desde la página web del repositorio y ejecutar los scripts.

Para más información, consulta el [perfil de GitHub de la autora](https://github.com/RomiEstevez).
