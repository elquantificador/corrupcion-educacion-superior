# ============================================================
# Reproducir el artículo
# Author: Romina Estévez
# Purpose: Ejecutar en orden los scripts de análisis desde la raíz del
#   repositorio. Ver el artículo es un paso aparte, documentado en
#   README.md.
# Inputs:  Los scripts de code/analysis y data/raw/ab_04_19.csv
# Outputs: outputs/graphs y outputs/tables/session_info.txt
# ============================================================

# 0. Setup ----

library(purrr)

pipeline_scripts <- c(
  "code/analysis/01_describe_coimas.R",
  "code/analysis/02_export_observable_json.R"
)

# 1. Run the pipeline ----

# Cada script corre en su propio entorno para que los objetos no pasen de
# un paso a otro; un stop() en cualquier script detiene la corrida.

walk(
  pipeline_scripts,
  \(pipeline_script) {
    source(pipeline_script, local = new.env(), encoding = "UTF-8")
  }
)

# 2. Write run record ----

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

writeLines(
  capture.output(sessionInfo()),
  "outputs/tables/session_info.txt"
)

message("Pipeline completo. Revisa outputs/.")
