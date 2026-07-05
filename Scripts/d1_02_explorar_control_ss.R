# =========================================================
# Práctica 2 — Explorar el archivo control.ss con r4ss
# =========================================================

# Objetivo:
# Explorar la estructura del archivo control.ss del modelo de ejemplo "Simple"
# usando r4ss, identificar sus componentes principales, revisar los supuestos
# biológicos y pesqueros del modelo, exportar algunas tablas y escribir una
# versión modificada del archivo control.

# =========================================================
# 1. Cargar librerías
# =========================================================

library(here)
library(r4ss)
library(dplyr)
library(readr)
library(fs)
library(stringr)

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

model_dir <- here("Ejercicios", "dia_1", model)
model_dir

# Revisar archivos de la carpeta del modelo
dir(model_dir)

# Crear carpetas auxiliares
dir_create(here("Ejercicios", "dia_1", "outputs", model))
dir_create(here("Ejercicios", "dia_1", "outputs", model, "control"))
dir_create(here("Ejercicios", "dia_1", "outputs", model, "control", "csv"))

# =========================================================
# 3. Leer data.ss para apoyar la interpretación de control.ss
# =========================================================

# Leer data.ss ayuda a interpretar nombres de flota, número de flotas, etc.
dat <- SS_readdat(
  file = file.path(model_dir, "data.ss"),
  verbose = FALSE
)

fleetinfo_tbl <- dat$fleetinfo %>%
  mutate(fleet = row_number()) %>%
  select(fleet, type, fleetname)

fleetinfo_tbl

# =========================================================
# 4. Leer control.ss
# =========================================================

ctl <- SS_readctl(
  file = file.path(model_dir, "control.ss"),
  datlist = dat,
  use_datlist = TRUE,
  verbose = FALSE
)

# Revisar qué contiene el objeto leído
names(ctl)

# Nota:
# No todos los modelos SS3 tienen exactamente la misma estructura interna
# en control.ss. Algunos componentes pueden variar según la configuración
# del modelo: sexos, patrones de crecimiento, selectividad, bloques,
# parámetros variables en el tiempo, etc.

# =========================================================
# 5. Estructura general del modelo en control.ss
# =========================================================

# Revisar algunos elementos básicos si están presentes
if ("nblock_patterns" %in% names(ctl)) ctl$nblock_patterns
if ("N_GP" %in% names(ctl)) ctl$N_GP
if ("N_platoons" %in% names(ctl)) ctl$N_platoons
if ("natM_type" %in% names(ctl)) ctl$natM_type
if ("GrowthModel" %in% names(ctl)) ctl$GrowthModel
if ("maturity_option" %in% names(ctl)) ctl$maturity_option
if ("parameter_offset_approach" %in% names(ctl)) ctl$parameter_offset_approach

# =========================================================
# 6. Tabla principal de parámetros
# =========================================================

# En r4ss, gran parte de los parámetros del control se almacenan en ctl$MG_parms,
# ctl$SR_parms, ctl$Q_parms y ctl$size_selex_parms / ctl$age_selex_parms
# dependiendo de la versión y de la estructura del archivo.

# Revisar qué objetos relacionados con parámetros existen
grep("parm|parms|selex|SR|Q|MG", names(ctl), value = TRUE)

# ---------------------------------------------------------
# 6.1 Parámetros de biología / crecimiento / M
# ---------------------------------------------------------

if ("MG_parms" %in% names(ctl) && !is.null(ctl$MG_parms)) {
  mg_parms <- ctl$MG_parms
  mg_parms
} else {
  mg_parms <- NULL
}

# ---------------------------------------------------------
# 6.2 Parámetros stock-recruitment
# ---------------------------------------------------------

if ("SR_parms" %in% names(ctl) && !is.null(ctl$SR_parms)) {
  sr_parms <- ctl$SR_parms
  sr_parms
} else {
  sr_parms <- NULL
}

# ---------------------------------------------------------
# 6.3 Parámetros de capturabilidad
# ---------------------------------------------------------

if ("Q_parms" %in% names(ctl) && !is.null(ctl$Q_parms)) {
  q_parms <- ctl$Q_parms
  q_parms
} else {
  q_parms <- NULL
}

# ---------------------------------------------------------
# 6.4 Parámetros de selectividad por talla
# ---------------------------------------------------------

if ("size_selex_parms" %in% names(ctl) && !is.null(ctl$size_selex_parms)) {
  size_selex_parms <- ctl$size_selex_parms
  size_selex_parms
} else {
  size_selex_parms <- NULL
}

# ---------------------------------------------------------
# 6.5 Parámetros de selectividad por edad
# ---------------------------------------------------------

if ("age_selex_parms" %in% names(ctl) && !is.null(ctl$age_selex_parms)) {
  age_selex_parms <- ctl$age_selex_parms
  age_selex_parms
} else {
  age_selex_parms <- NULL
}

# =========================================================
# 7. Explorar supuestos principales del modelo
# =========================================================

# ---------------------------------------------------------
# 7.1 Mortalidad natural
# ---------------------------------------------------------

if (!is.null(mg_parms)) {
  natm_rows <- grep("NatM", rownames(mg_parms), ignore.case = TRUE)
  natm_tbl <- mg_parms[natm_rows, , drop = FALSE]
  natm_tbl
}

# ---------------------------------------------------------
# 7.2 Crecimiento
# ---------------------------------------------------------

if (!is.null(mg_parms)) {
  growth_rows <- grep("L_at_Amin|L_at_Amax|VonBert_K|CV_young|CV_old",
                      rownames(mg_parms), ignore.case = TRUE)
  growth_tbl <- mg_parms[growth_rows, , drop = FALSE]
  growth_tbl
}

# ---------------------------------------------------------
# 7.3 Relación stock-reclutamiento
# ---------------------------------------------------------

if ("SR_function" %in% names(ctl)) ctl$SR_function

if (!is.null(sr_parms)) {
  sr_tbl <- sr_parms
  sr_tbl
}

# ---------------------------------------------------------
# 7.4 Reclutamientos anuales
# ---------------------------------------------------------

if ("recdev_phase" %in% names(ctl)) ctl$recdev_phase
if ("recdev_start" %in% names(ctl)) ctl$recdev_start
if ("recdev_end" %in% names(ctl)) ctl$recdev_end
if ("do_recdev" %in% names(ctl)) ctl$do_recdev

# ---------------------------------------------------------
# 7.5 Información de F
# ---------------------------------------------------------

if ("F_ballpark" %in% names(ctl)) ctl$F_ballpark
if ("F_method" %in% names(ctl)) ctl$F_method
if ("maxF" %in% names(ctl)) ctl$maxF
if ("F_iter" %in% names(ctl)) ctl$F_iter

# ---------------------------------------------------------
# 7.6 Configuración de q
# ---------------------------------------------------------

if ("Q_options" %in% names(ctl) && !is.null(ctl$Q_options)) {
  q_options <- as.data.frame(ctl$Q_options)
  
  if ("fleet" %in% names(q_options)) {
    q_options <- q_options %>%
      left_join(fleetinfo_tbl, by = "fleet")
  }
  
  q_options
}

# ---------------------------------------------------------
# 7.7 Selectividad
# ---------------------------------------------------------

if ("size_selex_types" %in% names(ctl)) ctl$size_selex_types
if ("age_selex_types" %in% names(ctl)) ctl$age_selex_types

# =========================================================
# 8. Preparar tablas resumidas para exportación
# =========================================================

# ---------------------------------------------------------
# 8.1 MG parameters con nombre de parámetro como columna
# ---------------------------------------------------------

if (!is.null(mg_parms)) {
  mg_tbl <- mg_parms %>%
    as.data.frame() %>%
    tibble::rownames_to_column(var = "parameter")
  
  mg_tbl
}

# ---------------------------------------------------------
# 8.2 SR parameters con nombre de parámetro como columna
# ---------------------------------------------------------

if (!is.null(sr_parms)) {
  sr_tbl <- sr_parms %>%
    as.data.frame() %>%
    tibble::rownames_to_column(var = "parameter")
  
  sr_tbl
}

# ---------------------------------------------------------
# 8.3 Q parameters con nombre de parámetro como columna
# ---------------------------------------------------------

if (!is.null(q_parms)) {
  q_tbl <- q_parms %>%
    as.data.frame() %>%
    tibble::rownames_to_column(var = "parameter")
  
  q_tbl
}

# ---------------------------------------------------------
# 8.4 Selectividad por talla con nombre de parámetro como columna
# ---------------------------------------------------------

if (!is.null(size_selex_parms)) {
  size_selex_tbl <- size_selex_parms %>%
    as.data.frame() %>%
    tibble::rownames_to_column(var = "parameter")
  
  size_selex_tbl
}

# ---------------------------------------------------------
# 8.5 Selectividad por edad con nombre de parámetro como columna
# ---------------------------------------------------------

if (!is.null(age_selex_parms)) {
  age_selex_tbl <- age_selex_parms %>%
    as.data.frame() %>%
    tibble::rownames_to_column(var = "parameter")
  
  age_selex_tbl
}

# =========================================================
# 9. Exportar tablas a CSV
# =========================================================

if (exists("mg_tbl")) {
  write_csv(
    mg_tbl,
    here("Ejercicios", "dia_1", "outputs", model, "control", "csv", "MG_parms.csv")
  )
}

if (exists("sr_tbl")) {
  write_csv(
    sr_tbl,
    here("Ejercicios", "dia_1", "outputs", model, "control", "csv", "SR_parms.csv")
  )
}

if (exists("q_tbl")) {
  write_csv(
    q_tbl,
    here("Ejercicios", "dia_1", "outputs", model, "control", "csv", "Q_parms.csv")
  )
}

if (exists("size_selex_tbl")) {
  write_csv(
    size_selex_tbl,
    here("Ejercicios", "dia_1", "outputs", model, "control", "csv", "size_selex_parms.csv")
  )
}

if (exists("age_selex_tbl")) {
  write_csv(
    age_selex_tbl,
    here("Ejercicios", "dia_1", "outputs", model, "control", "csv", "age_selex_parms.csv")
  )
}

if (exists("q_options")) {
  write_csv(
    q_options,
    here("Ejercicios", "dia_1", "outputs", model, "control", "csv", "Q_options.csv")
  )
}

# =========================================================
# 10. Leer una tabla modificada desde CSV
# =========================================================

# Ejemplo: leer una versión editada de los parámetros de crecimiento y biología
if (file_exists(here("Ejercicios", "dia_1", "outputs", model, "control", "csv", "MG_parms.csv"))) {
  
  mg_edit <- read_csv(
    here("Ejercicios", "dia_1", "outputs", model, "control", "csv", "MG_parms.csv"),
    show_col_types = FALSE
  )
  
  mg_edit
}

# =========================================================
# 11. Reemplazar un componente del objeto ctl
# =========================================================

ctl_mod <- ctl

# Si se leyó una tabla modificada, volver a convertirla en data.frame
# usando la columna parameter como nombres de fila
if (exists("mg_edit")) {
  
  mg_edit_df <- as.data.frame(mg_edit)
  rownames(mg_edit_df) <- mg_edit_df$parameter
  mg_edit_df$parameter <- NULL
  
  ctl_mod$MG_parms <- mg_edit_df
}

# =========================================================
# 12. Escribir un nuevo control.ss
# =========================================================

SS_writectl(
  ctllist = ctl_mod,
  outfile = file.path(model_dir, "control_modified.ss"),
  overwrite = TRUE,
  verbose = FALSE
)

# Comprobar que el archivo fue creado
dir(model_dir)

# =========================================================
# 13. Resumen interpretativo rápido
# =========================================================

# Ejemplos de interpretación que se pueden revisar manualmente:
#
# - NatM_type:
#   0 suele indicar una mortalidad natural constante por patrón biológico.
#
# - GrowthModel:
#   1 corresponde al crecimiento von Bertalanffy con L1 y L2.
#
# - Maturity_option:
#   1 corresponde normalmente a una madurez logística en longitud.
#
# - SR_function:
#   3 corresponde al modelo Beverton-Holt estándar.
#
# - F_method:
#   3 indica un esquema híbrido para F.
#
# - Q_options y Q_parms:
#   definen la estructura y estimación de la capturabilidad de índices.
#
# - Size and age selectivity:
#   permiten identificar qué tipo de curva de selectividad usa cada flota.

# =========================================================
# 14. Comentarios finales
# =========================================================

# En esta práctica exploramos la estructura del archivo control.ss leído con r4ss,
# identificando sus componentes principales:
# - parámetros de mortalidad natural
# - crecimiento
# - madurez 
# - relación stock-reclutamiento
# - reclutamiento anual
# - capturabilidad
# - selectividad por talla y edad
#
# Además, vimos cómo exportar tablas a CSV, volver a leerlas en R
# y generar una nueva versión del archivo control.