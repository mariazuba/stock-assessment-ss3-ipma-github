# =========================================================
# Práctica 1 — Ejecutar un modelo SS3
# =========================================================

# ---------------------------------------------------------
# Objetivo de la práctica
# ---------------------------------------------------------
# En esta práctica aprenderemos a ejecutar un modelo de
# Stock Synthesis (SS3) utilizando dos métodos comunes:
#
# 1. ejecución desde la terminal del sistema operativo
# 2. ejecución desde R
#
# El objetivo es comprender cómo se lanza una corrida del
# modelo y qué archivos se generan durante la ejecución.
#
# Al finalizar esta práctica deberías ser capaz de:
# - identificar los archivos necesarios para ejecutar un modelo SS3
# - ejecutar el modelo desde una terminal
# - ejecutar el modelo desde R
# - reconocer los archivos de salida generados por SS3
#
# Utilizaremos el modelo de ejemplo "Simple" incluido en
# los ejemplos oficiales de SS3.

# =========================================================
# 1. Cargar librerías
# =========================================================

library(here)
library(r4ss)
library(dplyr)
library(ggplot2)
library(readr)
library(fs)
library(tidyr)

# =========================================================
# 2. Preparar carpeta de trabajo
# =========================================================

dir_create(here("Ejercicios", "dia_1"))

model <- "simple"

if (dir_exists(here("Ejercicios", "dia_1", model))) {
  dir_delete(here("Ejercicios", "dia_1", model))
}

file.copy(
  from = here("model_examples", model),
  to = here("Ejercicios", "dia_1"),
  recursive = TRUE
)



# ---------------------------------------------------------
# Preparar la carpeta del modelo
# ---------------------------------------------------------
# Antes de ejecutar SS3, debemos verificar que todos los
# archivos necesarios se encuentren en la misma carpeta.
#
# Los archivos mínimos son:
# - starter.ss
# - data.ss
# - control.ss
# - forecast.ss
# - el ejecutable de SS3 (ss3, ss3.exe o similar)

model_dir <- here("Ejercicios", "dia_1", model)
model_dir

# Revisar archivos de la carpeta del modelo
dir(model_dir)
# ---------------------------------------------------------
# Descargar el ejecutable de SS3
# ---------------------------------------------------------
# Podemos descargar automáticamente el ejecutable usando r4ss.
# Esto descargará el ejecutable correspondiente al sistema
# operativo dentro de la carpeta del modelo.

r4ss::get_ss3_exe(dir = model_dir)

# ---------------------------------------------------------
# Verificar la estructura de la carpeta
# ---------------------------------------------------------
# La carpeta del modelo debería contener los archivos de entrada
# y el ejecutable. Esta organización, una carpeta por modelo,
# es una práctica común en evaluación de stock porque facilita
# la reproducibilidad y la comparación entre escenarios.

fs::dir_tree(model_dir)

# También podemos listar los archivos con dir()
dir(model_dir)

# ---------------------------------------------------------
# Parte 1 — Ejecutar SS3 desde la terminal
# ---------------------------------------------------------
#

# ---------------------------------------------------------
# Parte 2 — Ejecutar SS3 desde R
# ---------------------------------------------------------
# En la práctica moderna muchas evaluaciones se ejecutan desde R,
# lo que permite integrar la ejecución del modelo con análisis,
# visualización y generación de reportes.

# Definir la carpeta del modelo
model_dir <-  here("Ejercicios", "dia_1", model)
model_dir

# Ejecutar el modelo desde R
# En Linux / Mac:
old_wd <- getwd()
setwd(model_dir)

# system("./ss3")

setwd(old_wd)

# En Windows normalmente bastará con:
old_wd <- getwd()
setwd(model_dir)

# system("ss3")

setwd(old_wd)

# ---------------------------------------------------------
# Leer algunos archivos generados
# ---------------------------------------------------------
dir(model_dir)

# Entre los archivos más importantes suelen estar:
# - Report.sso
# - warning.sso
# - ss.par
# - ss.std
# - covar.sso
# - ss_summary.sso
# - archivos *.ss_new

# ---------------------------------------------------------
# Parte 3 — Ejecutar SS3 desde R usando r4ss
# ---------------------------------------------------------
# La función run() de r4ss permite ejecutar el modelo desde R.


exe <- "ss3"

run( model_dir, exe = exe, skipfinished = FALSE,show_in_console = TRUE)

# ---------------------------------------------------------
# Leer el reporte
# ---------------------------------------------------------
rep <- SS_output(dir = model_dir, verbose = FALSE, printstats = TRUE)
names(rep)

# El bloque leído por r4ss corresponde al resumen automático de la corrida.
# Incluye información sobre:
# - versión de SS3 utilizada
# - tiempo de ejecución
# - advertencias
# - convergencia
# - componentes de la función objetivo
# - número de parámetros estimados
# - indicadores biológicos básicos
#
# Este resumen permite verificar rápidamente si la corrida fue
# exitosa antes de analizar los resultados en detalle.

SS_plots(rep)
