# Analysis

## Propósito

Cálculos y figuras del artículo.

## Contenido

- `01_describe_coimas.R`: estima por ronda, con diseño muestral, el
  porcentaje que pagó coimas en planteles educativos (`exc16`) y el que
  considera justificable pagar coimas (`ctol`), y guarda las dos figuras.
- `02_export_observable_json.R`: repite las dos estimaciones con su
  intervalo de confianza y las escribe en `outputs/observable/` en JSON
  para la versión interactiva (Observable Plot) del artículo en el sitio de
  El Quantificador.

## Convención de nombres

`NN_describe_<tema>.R`.

## Dependencias

Lee `data/raw/ab_04_19.csv` y escribe en `outputs/graphs/`.
