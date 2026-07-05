# =========================================================
# Práctica — Visualización de resultados de SS3
# =========================================================

# ---------------------------------------------------------
# Objetivo
# ---------------------------------------------------------
# Aprender a:
# - explorar resultados de un modelo SS3 con r4ss;
# - generar el visor HTML;
# - seleccionar gráficos relevantes;
# - interpretar patrones generales;
# - detectar posibles problemas de ajuste.
#
# La idea no es mirar todos los gráficos, sino aprender a
# pensar como evaluador.

# ---------------------------------------------------------
# 1. Cargar librerías
# ---------------------------------------------------------

library(here)
library(r4ss)
library(fs)
library(dplyr)

# ---------------------------------------------------------
# 2. Preparar carpeta de trabajo
# ---------------------------------------------------------

dir_create(here("Ejercicios", "dia_2"))

model <- "simple"

dir_original <- here("model_examples", model)
dir_practica <- here("Ejercicios", "dia_2", model)

if (dir_exists(dir_practica)) {
  dir_delete(dir_practica)
}

file.copy(
  from = dir_original,
  to = here("Ejercicios", "dia_2"),
  recursive = TRUE)

model_dir <- dir_practica

model_dir

dir_tree(model_dir)

# ---------------------------------------------------------
# 3. Descargar/verificar ejecutable SS3
# ---------------------------------------------------------
# Ejecutar solo si el modelo no tiene ejecutable.

# r4ss::get_ss3_exe(dir = model_dir)

# En Windows normalmente:
exe <- "ss3.exe"

# En Linux/Mac normalmente:
# exe <- "ss3"

# ---------------------------------------------------------
# 4. Ejecutar SS3 desde R usando r4ss
# ---------------------------------------------------------

r4ss::run(
  dir = model_dir,
  exe = exe,
  skipfinished = FALSE,
  show_in_console = TRUE
)

# ---------------------------------------------------------
# 5. Leer resultados
# ---------------------------------------------------------

replist <- SS_output(
  dir = model_dir,
  verbose = TRUE
)

names(replist)

# ---------------------------------------------------------
# 6. Generar visor HTML y gráficos generales
# ---------------------------------------------------------
# Esto genera una carpeta plots/ dentro del modelo.

SS_plots(replist)

# Verificar carpeta de gráficos

plots_dir <- file.path(model_dir, "plots")

dir_tree(plots_dir)

# ---------------------------------------------------------
# 7. Abrir visor HTML
# ---------------------------------------------------------
# Buscar archivos HTML generados por r4ss.

html_files <- dir(
  plots_dir,
  pattern = "\\.html$",
  full.names = TRUE
)

html_files

# Abrir el primer visor HTML disponible.
# En RStudio normalmente esto abre el navegador/visor.

if (length(html_files) > 0) {
  browseURL(html_files[1])
}

# ---------------------------------------------------------
# 8. Exploración general
# ---------------------------------------------------------
# Preguntas guía:
#
# - ¿Qué secciones aparecen en el visor?
# - ¿Qué tipo de información contienen los gráficos?
# - ¿Cómo está organizada la información?
# - ¿Qué gráficos mirarías primero?
#
# Objetivo:
# Obtener una visión general antes de entrar en detalles.

# ---------------------------------------------------------
# 9. Datos de entrada
# ---------------------------------------------------------

SSplotData(
  replist,
  subplot = 2
)

# Preguntas:
#
# - ¿Qué datos informan el modelo?
# - ¿Qué flotas o índices aparecen?
# - ¿Existen limitaciones evidentes?
# - ¿Hay años con pocos datos?

# ---------------------------------------------------------
# 10. Capturas
# ---------------------------------------------------------

SSplotCatch(
  replist,
  subplot = 2
)

# Preguntas:
#
# - ¿Cómo evolucionan las capturas?
# - ¿Hay cambios bruscos?
# - ¿Hay años con capturas muy altas o muy bajas?
# - ¿La historia de capturas parece coherente?

# ---------------------------------------------------------
# 11. Índices de abundancia
# ---------------------------------------------------------

SSplotIndices(
  replist,
  subplots = 2
)

# Preguntas:
#
# - ¿El modelo reproduce bien los índices?
# - ¿Hay años con mal ajuste?
# - ¿Todos los índices muestran patrones similares?
# - ¿Algún índice parece tener mucho ruido?

# ---------------------------------------------------------
# 12. Composiciones de talla
# ---------------------------------------------------------

SSplotComps(
  replist,
  subplots = 21
)

# Preguntas:
#
# - ¿El modelo reproduce la forma general de las distribuciones?
# - ¿Hay sesgos sistemáticos?
# - ¿El modelo sobrestima o subestima ciertas tallas?
# - ¿Las composiciones aportan información clara?

# ---------------------------------------------------------
# 13. Series de tiempo
# ---------------------------------------------------------

# Reclutamiento

SSplotTimeseries(
  replist,
  subplot = 11
)

# Preguntas:
#
# - ¿El reclutamiento es estable o variable?
# - ¿Existen años de reclutamiento especialmente alto o bajo?
# - ¿El patrón parece realista?

# Biomasa reproductora

SSplotTimeseries(
  replist,
  subplot = 7
)

# Preguntas:
#
# - ¿La biomasa reproductora aumenta o disminuye?
# - ¿Existen cambios abruptos?
# - ¿La dinámica parece coherente con las capturas?

# ---------------------------------------------------------
# 14. Explotación
# ---------------------------------------------------------

SSplotCatch(
  replist,
  subplot = 9
)

# Preguntas:
#
# - ¿Cómo cambia la explotación en el tiempo?
# - ¿Es coherente con la tendencia de biomasa?
# - ¿Hay períodos de mayor presión pesquera?

# ---------------------------------------------------------
# 15. Revisar advertencias
# ---------------------------------------------------------

warning_file <- file.path(model_dir, "warning.sso")

if (file_exists(warning_file)) {
  warnings_txt <- readLines(warning_file, warn = FALSE)
  warnings_txt
}

# Preguntas:
#
# - ¿Hay advertencias?
# - ¿Son notas informativas o problemas importantes?
# - ¿Alguna advertencia cambia tu interpretación del modelo?


# ---------------------------------------------------------
# 17. Preguntas finales
# ---------------------------------------------------------
#
# - ¿El modelo es coherente entre datos y estimaciones?
# - ¿Qué gráficos generan más dudas?
# - ¿Dónde podría haber problemas de ajuste?
# - ¿Qué revisarías antes de usar este modelo para asesoramiento?
# - ¿Confiarías en este modelo? ¿Por qué?

# ---------------------------------------------------------
# 18. Reflexión final
# ---------------------------------------------------------
#
# El visor HTML es una herramienta de exploración.
# No reemplaza la interpretación científica.
#
# El análisis real comienza cuando:
# - seleccionamos gráficos relevantes;
# - interpretamos los resultados en conjunto;
# - contrastamos estimaciones con datos;
# - revisamos advertencias;
# - evaluamos si la dinámica estimada es biológicamente razonable.
#
# Un evaluador no interpreta gráficos de forma aislada:
# interpreta la coherencia del modelo completo.