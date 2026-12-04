# ============================================================
# Datos de los gráficos interactivos del artículo
# Author: Daniel Sánchez Pazmiño
# Purpose: Repetir las estimaciones ponderadas de 01_describe_coimas.R
#   (diseño muestral de LAPOP con upm, estratopri y weight1500) y escribir
#   los dos gráficos del artículo en JSON para Observable Plot en el sitio
#   de El Quantificador. Cada barra es un porcentaje con su intervalo de
#   confianza al 95% (estimación ± 1,96 errores estándar), igual que en las
#   figuras de R.
# Inputs:  data/raw/ab_04_19.csv
# Outputs: outputs/observable/grafico1.json, grafico2.json
# ============================================================

# 0. Setup ----

library(dplyr)
library(jsonlite)
library(stringr)
library(survey)

source_script <- "code/analysis/02_export_observable_json.R"
output_dir <- "outputs/observable"

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

lapop_source <- paste(
  "Fuente: El Barómetro de las Américas por el Proyecto de Opinión Pública",
  "de América Latina (LAPOP), www.LapopSurveys.org."
)

# 1. Read inputs ----

lapop <- read.csv("data/raw/ab_04_19.csv")

# 2. Prepare data ----

# exc16 trae el sí en tres grafías ("Yes", "Si" y "Sí" en latin1); el
# resto de respuestas que no son "No" queda como NA, como en el script de
# las figuras.

lapop <-
  lapop |>
  mutate(
    exc16 = case_when(
      exc16 %in% c("Yes", "Si", "Sí", "S\xed") ~ 1,
      exc16 == "No" ~ 0,
      TRUE ~ NA
    )
  )

lapop_design <- svydesign(
  ids = ~upm,
  strata = ~estratopri,
  weights = ~weight1500,
  nest = TRUE,
  na.action = "na.exclude",
  data = lapop
)

# 3. Calculate estimates ----

# svymean con na.rm = TRUE excluye a quien no respondió, igual que en
# 01_describe_coimas.R.

bribes <-
  svyby(
    formula = ~exc16,
    by = ~year,
    design = lapop_design,
    FUN = svymean,
    na.rm = TRUE,
    keep.names = FALSE
  ) |>
  rename(share = exc16)

justified <-
  svyby(
    formula = ~ctol,
    by = ~year,
    design = lapop_design,
    FUN = svymean,
    na.rm = TRUE,
    keep.names = FALSE
  ) |>
  rename(share = ctol)

# Porcentajes y límites del intervalo; el gráfico de coimas pinta de otro
# color las rondas desde 2012, tras el examen ENES de 2011.

bribes_data <-
  bribes |>
  mutate(
    year = as.character(year),
    value = round(100 * share, 4),
    low = round(100 * (share - 1.96 * se), 4),
    high = round(100 * (share + 1.96 * se), 4),
    color = if_else(as.numeric(year) >= 2012, "#2E5994", "#7bd9f2")
  ) |>
  select(year, value, low, high, color)

justified_data <-
  justified |>
  mutate(
    year = as.character(year),
    value = round(100 * share, 4),
    low = round(100 * (share - 1.96 * se), 4),
    high = round(100 * (share + 1.96 * se), 4)
  ) |>
  select(year, value, low, high)

# 4. Write outputs ----

chart_1 <- list(
  id = "coimas-2023-grafico1",
  kind = "bar-ci",
  config = list(
    x = "year", y = "value", low = "low", high = "high", color = "color",
    value_format = "percent_points",
    y_domain = c(0, 30), y_ticks = seq(0, 30, 10),
    marker = list(after = "2010", color = "#FFAC8E"),
    panels = list(list(
      # Etiqueta de annotate() en 01_describe_coimas.R, a la izquierda de
      # la línea entre 2010 y 2012 para no tapar la barra de 2012.
      notes = list(
        list(
          x_index = 3.5, y = 24.5, anchor = "end",
          label = "2011: se establece examen ENES"
        )
      )
    )),
    heading = list(
      title = "Pago de coimas en planteles educativos en Ecuador",
      subtitle = paste(
        "En los últimos 12 meses, ¿tuvo que pagar alguna coima/soborno",
        "en la escuela o colegio?"
      )
    ),
    source_note = str_squish(paste(
      "Las cifras representan el % de personas que pagaron coimas en",
      "planteles educativos en los últimos 12 meses, donde 0 significa que",
      "no hubo pago de sobornos y 1 que sí lo hubo. Las barras representan",
      "intervalos de confianza del 95% con errores ajustados por diseño",
      "muestral multietapa estratificado.", lapop_source
    ))
  ),
  source_script = source_script,
  data = bribes_data
)

chart_2 <- list(
  id = "coimas-2023-grafico2",
  kind = "bar-ci",
  config = list(
    x = "year", y = "value", low = "low", high = "high",
    bar_color = "#2E5994",
    value_format = "percent_points",
    y_domain = c(0, 30), y_ticks = seq(0, 30, 10),
    heading = list(
      title = "Pagar coimas es justificable",
      subtitle = paste(
        "¿Cree que como están las cosas a veces se justifica pagar una",
        "coima/soborno?"
      )
    ),
    source_note = str_squish(paste(
      "Las cifras representan el % de personas que consideran que a veces",
      "el pago de sobornos es justificable, donde 0 significa que no",
      "justifica y 1 que sí lo hace. Las barras representan intervalos de",
      "confianza del 95% con errores ajustados por diseño muestral",
      "multietapa estratificado.", lapop_source
    ))
  ),
  source_script = source_script,
  data = justified_data
)

write_json(
  chart_1,
  paste0(output_dir, "/grafico1.json"),
  auto_unbox = TRUE,
  pretty = TRUE,
  digits = NA
)

write_json(
  chart_2,
  paste0(output_dir, "/grafico2.json"),
  auto_unbox = TRUE,
  pretty = TRUE,
  digits = NA
)
