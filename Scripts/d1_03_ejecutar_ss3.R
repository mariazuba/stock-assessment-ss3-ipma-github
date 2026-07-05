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
rep <- SS_output(dir = model_dir, verbose = FALSE)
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
## Ejercicio — Debugging de modelos SS3

# En esta actividad trabajaremos con cinco modelos modificados. Cada carpeta contiene uno o más errores frecuentes en SS3.
# 
# El objetivo no es corregirlos inmediatamente, sino aprender a:
#   
#   - ejecutar el modelo;
# - leer el mensaje de error;
# - identificar si el problema está en `starter.ss`, `data.ss`, `control.ss` o `forecast.ss`;
# - proponer una solución;
# - volver a ejecutar el modelo corregido.
# 
# La carpeta de trabajo es:
#   
#   ```{r}
debug_dir <- here::here("model_examples", "Debugging")

fs::dir_tree(debug_dir)

dest_dir  <- here::here("Ejercicios", "dia_1", "Debugging")

# Crear carpeta destino si no existe
fs::dir_create(here::here("Ejercicios", "dia_1"))

# Si ya existe, eliminarla (para evitar conflictos)
if (fs::dir_exists(dest_dir)) {
  fs::dir_delete(dest_dir)
}

# Copiar carpeta completa
fs::dir_copy(path = debug_dir, new_path = dest_dir)


model1<-paste0(dest_dir,"/simple_01")
model2<-paste0(dest_dir,"/simple_02")
model3<-paste0(dest_dir,"/simple_03")
model4<-paste0(dest_dir,"/simple_04")
model5<-paste0(dest_dir,"/simple_05")


r4ss::get_ss3_exe(dir = model1)
exe <- "ss3.exe"

run( model1, exe = exe, skipfinished = FALSE,show_in_console = TRUE)
run( model3, exe = exe, skipfinished = FALSE,show_in_console = TRUE)



rep_base <- SS_output(dir = model_dir, verbose = FALSE)
rep_model1 <- SS_output(dir = model1, verbose = FALSE)
rep_model3 <- SS_output(dir = model3, verbose = FALSE, printstats = TRUE)


SS_plots(rep_base)
SS_plots(rep_model1)

model_com <- r4ss::SSsummarize(list(rep_base,rep_model1))

dir_fig <- here("Ejercicios", "dia_1","fig")
dir.create(dir_fig)

mod_labels <- c("mod edades y long", "mod long")

SSplotComparisons(summaryoutput = model_com,
                  subplots = 2,
                  legendlabels = mod_labels,
                  plotdir = dir_fig,
                  print = T,
                  png=T,
                  plot = T)


# # MODELO 2
 dat_model2 <- SS_readdat(file = file.path(model2, "data.ss"),verbose = FALSE)
 ctl_model2 <- SS_readctl(file = file.path(model2, "control.ss"),
                          datlist = dat_model2, use_datlist = TRUE, verbose = FALSE)

survey_edit <- read_csv(here("Ejercicios", "dia_1", "Debugging","data_csv", "index_data.csv"), show_col_types = FALSE)

lencomp_edit <- read_csv(here("Ejercicios", "dia_1", "Debugging","data_csv", "lencomp_data.csv"), show_col_types = FALSE)

agecomp_edit <- read_csv(here("Ejercicios", "dia_1", "Debugging","data_csv", "agecomp_data.csv"), show_col_types = FALSE)


dat_model2$CPUE <-survey_edit
SS_writedat(datlist = dat_model2,
  outfile = file.path(model_dir, "data_modified.ss"),
  overwrite = TRUE,
  verbose = FALSE)


run(model2, exe = exe, skipfinished = FALSE,show_in_console = TRUE)

rep_model2 <- SS_output(dir = model2, verbose = FALSE)

SSplotIndices(rep_model1, subplots = 2)







# ---------------------------------------------------------
# Preguntas guía
# ---------------------------------------------------------

# Para cada modelo responde:
#
# 1. ¿El modelo corre o se detiene?
# 2. ¿En qué momento se detiene?
# 3. ¿Qué mensaje aparece en la consola?
# 4. ¿Se genera warning.sso?
# 5. ¿Se genera Report.sso?
# 6. ¿Qué archivo parece estar relacionado con el problema?
# 7. ¿Qué cambio propones para corregirlo?
# 8. Después de corregirlo, ¿el modelo corre correctamente?
