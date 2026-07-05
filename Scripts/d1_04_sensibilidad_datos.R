# =========================================================
# PRÁCTICA
# Explorar y comparar escenarios simples con r4ss
# =========================================================
# Objetivo:
# Leer, ejecutar y comparar distintos escenarios simples de SS3.
#
# La idea es evaluar cómo cambian los resultados del modelo
# cuando modificamos la información disponible en el archivo data.ss.
#
# Escenarios:
# 1. Modelo base: capturas + índice + tallas + edades
# 2. Catch only: capturas + supuesto de depleción
# 3. Catch-at-length: capturas + tallas
# 4. Catch-at-length-index: capturas + tallas + índice
# 5. Catch-at-age: capturas + edades + índice

# Utilizaremos como referencia los codigos modificados de la carpeta 
# model_examples/Escenarios_data
# =========================================================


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
# 2. Definir directorios de trabajo
# =========================================================

# Nombre del modelo original
model <- "simple"

# Nombre del ejecutable de Stock Synthesis
exe <- "ss3"

# Carpeta donde está el modelo original
dir_model <- here("model_examples", model)

# Carpeta raíz del ejercicio
dir_work <- here("Ejercicios", "dia_1")

# Carpeta donde se guardará el modelo base
dir_base_root <- file.path(dir_work, "base")

# Carpeta donde se guardarán los escenarios alternativos
dir_scenarios <- file.path(dir_work, "escenarios")

# Carpeta del modelo base copiado
dir_base <- file.path(dir_base_root, model)

# Carpetas de cada escenario
dir_catch <- file.path(dir_scenarios, "simple_catch_only")
dir_cat_len <- file.path(dir_scenarios, "simple_catch_at_length")
dir_cat_len_ind <- file.path(dir_scenarios, "simple_catch_at_length_index")
dir_cat_age <- file.path(dir_scenarios, "simple_catch_at_age")


# =========================================================
# 3. Crear estructura de carpetas
# =========================================================

dir_create(dir_base_root, recurse = TRUE)
dir_create(dir_scenarios, recurse = TRUE)
dir_create(dir_catch, recurse = TRUE)
dir_create(dir_cat_len, recurse = TRUE)
dir_create(dir_cat_len_ind, recurse = TRUE)
dir_create(dir_cat_age, recurse = TRUE)


# =========================================================
# 4. Copiar el modelo original al directorio base
# =========================================================
# Esto evita modificar directamente el modelo original.
# El modelo original queda como referencia y trabajamos sobre copias.

if (!dir_exists(dir_base) || length(dir_ls(dir_base, recurse = FALSE)) == 0) {
  
  file.copy(from = dir_model, to = dir_base_root, recursive = TRUE, overwrite = TRUE)
}


# =========================================================
# 5. MODELO BASE: simple
# =========================================================
# Este modelo contiene:
# - capturas
# - índice de abundancia
# - composiciones de talla
# - composiciones de edad
# =========================================================


# ---------------------------------------------------------
# 5.1 Leer archivos de entrada del modelo base
# ---------------------------------------------------------

dat <- SS_readdat(file = file.path(dir_base, "data.ss"), verbose = FALSE)

ctl <- SS_readctl(file = file.path(dir_base, "control.ss"),
                  use_datlist = TRUE,datlist = dat, verbose = FALSE)


# ---------------------------------------------------------
# 5.2 Ejecutar modelo base
# ---------------------------------------------------------
# Si no quieres correr el modelo cada vez, puedes comentar este bloque.

run(dir_base,exe = exe, skipfinished = FALSE,show_in_console = TRUE)

# ---------------------------------------------------------
# 5.3 Leer resultados del modelo base
# ---------------------------------------------------------
rep_base <- SS_output(dir = dir_base,verbose = FALSE,printstats = TRUE)

# ---------------------------------------------------------
# 5.4 Graficar resultados del modelo base
# ---------------------------------------------------------

SS_plots(rep_base)


# =========================================================
# 6. ESCENARIO 1: simple_catch_only
# =========================================================
# En este escenario se usa:
# - capturas
# - supuesto de depleción
#
# Se elimina:
# - índice de abundancia
# - composiciones de talla
# - composiciones de edad
#
# Las modificaciones se hacen manualmente en data.ss.
# =========================================================


# ---------------------------------------------------------
# 6.1 Copiar archivos del modelo base al escenario
# ---------------------------------------------------------

file_copy(path = dir_ls(dir_base, type = "file"),new_path = file.path(dir_catch,
    path_file(dir_ls(dir_base, type = "file"))), overwrite = TRUE)


# ---------------------------------------------------------
# 6.2 Leer archivos del escenario catch only
# ---------------------------------------------------------
# Antes de ejecutar, revisar que data.ss haya sido modificado.

dat_cat <- SS_readdat(file = file.path(dir_catch, "data.ss"),verbose = FALSE)

ctl_cat <- SS_readctl(file = file.path(dir_catch, "control.ss"),
                      use_datlist = TRUE,datlist = dat_cat,verbose = FALSE)

# ---------------------------------------------------------
# 6.3 Ejecutar escenario catch only
# ---------------------------------------------------------

run(dir_catch,exe = exe,skipfinished = FALSE, show_in_console = TRUE)

# ---------------------------------------------------------
# 6.4 Leer resultados del escenario catch only
# ---------------------------------------------------------

rep_ES1 <- SS_output(dir = dir_catch,verbose = FALSE,printstats = TRUE)

# ---------------------------------------------------------
# 6.5 Graficar resultados del escenario catch only
# ---------------------------------------------------------

SS_plots(rep_ES1)

# ---------------------------------------------------------
# 6.6 Comparar modelo base vs escenario catch only
# ---------------------------------------------------------

mod.sum <- SSsummarize(list(rep_base, rep_ES1))

SSplotComparisons(summaryoutput = mod.sum,legendlabels = c(
    "simple base","simple catch only"),
  subplots = c(1, 3, 4, 5, 6, 7, 8, 9, 10, 13, 14),
  plot = TRUE,print = TRUE,png = FALSE,pdf = FALSE)


# =========================================================
# 7. ESCENARIO 2: simple_catch_at_length
# =========================================================
# En este escenario se usa:
# - capturas
# - composiciones de talla
#
# Se elimina:
# - índice de abundancia
# - composiciones de edad
#
# Las modificaciones se hacen manualmente en data.ss.
# =========================================================


# ---------------------------------------------------------
# 7.1 Copiar archivos del modelo base al escenario
# ---------------------------------------------------------

file_copy(path = dir_ls(dir_base, type = "file"),
  new_path = file.path(dir_cat_len,
    path_file(dir_ls(dir_base, type = "file"))),
  overwrite = TRUE)


# ---------------------------------------------------------
# 7.2 Leer archivos del escenario catch-at-length
# ---------------------------------------------------------

dat_catlen <- SS_readdat( file = file.path(dir_cat_len, "data.ss"), verbose = FALSE)

ctl_catlen <- SS_readctl( file = file.path(dir_cat_len, "control.ss"),
                          use_datlist = TRUE, datlist = dat_catlen, verbose = FALSE)

# ---------------------------------------------------------
# 7.3 Ejecutar escenario catch-at-length
# ---------------------------------------------------------

run(dir_cat_len,exe = exe,skipfinished = FALSE,show_in_console = TRUE)

# ---------------------------------------------------------
# 7.4 Leer resultados del escenario catch-at-length
# ---------------------------------------------------------

rep_ES2 <- SS_output( dir = dir_cat_len, verbose = FALSE, printstats = TRUE)

# ---------------------------------------------------------
# 7.5 Graficar resultados del escenario catch-at-length
# ---------------------------------------------------------

SS_plots(rep_ES2)

# ---------------------------------------------------------
# 7.6 Comparar modelo base, escenario 1 y escenario 2
# ---------------------------------------------------------

mod.sum <- SSsummarize(list(rep_base, rep_ES1, rep_ES2))

SSplotComparisons(summaryoutput = mod.sum, legendlabels = c(
    "simple base",
    "simple catch only",
    "simple catch-at-length"),
  subplots = c(1, 3, 4, 5, 6, 7, 8, 9, 10, 13, 14),
  plot = TRUE, print = TRUE,png = FALSE, pdf = FALSE)


# =========================================================
# 8. ESCENARIO 3: simple_catch_at_length_index
# =========================================================
# En este escenario se usa:
# - capturas
# - composiciones de talla
# - índice de abundancia
#
# Se elimina:
# - composiciones de edad
#
# Las modificaciones se hacen manualmente en data.ss.
# =========================================================


# ---------------------------------------------------------
# 8.1 Copiar archivos del modelo base al escenario
# ---------------------------------------------------------

file_copy(path = dir_ls(dir_base, type = "file"),
  new_path = file.path(dir_cat_len_ind,
    path_file(dir_ls(dir_base, type = "file"))), overwrite = TRUE)


# ---------------------------------------------------------
# 8.2 Leer archivos del escenario catch-at-length + index
# ---------------------------------------------------------

dat_catlenind <- SS_readdat(file = file.path(dir_cat_len_ind, "data.ss"), verbose = FALSE)

ctl_catlenind <- SS_readctl(file = file.path(dir_cat_len_ind, "control.ss"),
  use_datlist = TRUE, datlist = dat_catlenind, verbose = FALSE)


# ---------------------------------------------------------
# 8.3 Ejecutar escenario catch-at-length + index
# ---------------------------------------------------------

run(dir_cat_len_ind,exe = exe,skipfinished = FALSE, show_in_console = TRUE)

# ---------------------------------------------------------
# 8.4 Leer resultados del escenario catch-at-length + index
# ---------------------------------------------------------

rep_ES3 <- SS_output(dir = dir_cat_len_ind,verbose = FALSE,printstats = TRUE)

# ---------------------------------------------------------
# 8.5 Graficar resultados del escenario catch-at-length + index
# ---------------------------------------------------------

SS_plots(rep_ES3)

# ---------------------------------------------------------
# 8.6 Comparar modelo base y escenarios 1, 2 y 3
# ---------------------------------------------------------

mod.sum <- SSsummarize(list(rep_base, rep_ES1, rep_ES2, rep_ES3))

SSplotComparisons(summaryoutput = mod.sum,legendlabels = c(
    "simple base",
    "simple catch only",
    "simple catch-at-length",
    "simple catch-at-length & index"),
  subplots = c(1, 3, 4, 5, 6, 7, 8, 9, 10, 13, 14),
  plot = TRUE,print = TRUE,png = FALSE, pdf = FALSE)


# =========================================================
# 9. ESCENARIO 4: simple_catch_at_age
# =========================================================
# En este escenario se usa:
# - capturas
# - composiciones de edad
#
# Se elimina:
# - índice de abundancia
# - composiciones de talla
#
# Las modificaciones se hacen manualmente en data.ss.
# =========================================================


# ---------------------------------------------------------
# 9.1 Copiar archivos del modelo base al escenario
# ---------------------------------------------------------

file_copy(path = dir_ls(dir_base, type = "file"),
  new_path = file.path(
    dir_cat_age, path_file(dir_ls(dir_base, type = "file")) ),
  overwrite = TRUE)


# ---------------------------------------------------------
# 9.2 Leer archivos del escenario catch-at-age
# ---------------------------------------------------------

dat_catage <- SS_readdat(file = file.path(dir_cat_age, "data.ss"),
  verbose = FALSE)

ctl_catage <- SS_readctl(file = file.path(dir_cat_age, "control.ss"),
                         use_datlist = TRUE,datlist = dat_catage,verbose = FALSE)


# ---------------------------------------------------------
# 9.3 Ejecutar escenario catch-at-age
# ---------------------------------------------------------

run(dir_cat_age,exe = exe, skipfinished = FALSE,show_in_console = TRUE)


# ---------------------------------------------------------
# 9.4 Leer resultados del escenario catch-at-age
# ---------------------------------------------------------

rep_ES4 <- SS_output( dir = dir_cat_age,verbose = FALSE, printstats = TRUE)


# ---------------------------------------------------------
# 9.5 Graficar resultados del escenario catch-at-age
# ---------------------------------------------------------

SS_plots(rep_ES4)


# ---------------------------------------------------------
# 9.6 Comparación final de todos los escenarios
# ---------------------------------------------------------

mod.sum <- SSsummarize(list(rep_base, rep_ES1, rep_ES2, rep_ES3, rep_ES4))

SSplotComparisons(summaryoutput = mod.sum,
  legendlabels = c(
    "simple base",
    "simple catch only",
    "simple catch-at-length",
    "simple catch-at-length & index",
    "simple catch-at-age" ),
  subplots = c(1, 3, 4, 5, 6, 7, 8, 9, 10),
  plot = TRUE, print = TRUE,png = FALSE,pdf = FALSE)


# =========================================================
# 10. Interpretación general
# =========================================================
# Cada escenario representa una forma distinta de informar el modelo.
#
# Al eliminar o incorporar datos en data.ss, cambian las estimaciones de:
# - biomasa
# - reclutamiento
# - mortalidad por pesca
#
# Las capturas informan la extracción.
# Los índices ayudan a escalar la abundancia.
# Las composiciones de talla o edad informan la estructura de la población.
# =========================================================