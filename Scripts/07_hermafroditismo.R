# ============================================================
# 07_hermafroditismo_v2.R
# Construyendo el modelo hermafrodita desde el modelo simple
# Curso SS3 — IEO/CSIC 2026
#
# Objetivo: modificar paso a paso el modelo "simple" para
#           incorporar hermafroditismo protándrico
#           (macho → hembra, opción -1 en SS3).
#
# Contexto biológico:
#   En especies protándricas los individuos nacen como machos
#   y se convierten en hembras al alcanzar cierta edad/talla.
#   Ejemplos: besugo (Pagellus bogaraveo), dorada (Sparus aurata),
#   centolla en algunas poblaciones.
#   El timing y la intensidad del cambio de sexo son parámetros
#   del modelo que SS3 estima o fija según los datos disponibles.
#
# Diferencias entre simple y simple_hermafrodita (resultado final):
#   control.ss:
#     1. Activar opción de hermafroditismo (-1) + 2 líneas auxiliares
#     2. Fijar crecimiento masculino (phase 4 → -4)
#     3. Agregar 3 parámetros Herm_* (inflexión, pendiente, asíntota)
#   starter.ss:
#     4. init_values_src: 1 → 0 (no usar ss3.par del modelo simple)
#
# Los alumnos construyen los cambios uno a uno y verifican
# que el modelo converge al final.
# ============================================================

library(here)
library(r4ss)
library(ggplot2)
library(dplyr)
library(patchwork)

exe     <- "ss3"
dir_fig <- here("fig")

# ============================================================
# PASO 0 — Clonar el modelo simple en un directorio nuevo
# ============================================================
# Trabajamos sobre una copia para no tocar el original.

dir_simple <- here("model_examples", "simple")
dir_herma  <- here("model_examples", "simple_herma")

if (!dir.exists(dir_herma)) dir.create(dir_herma)

archivos <- c("data.ss", "control.ss", "forecast.ss", "starter.ss")
invisible(lapply(archivos, function(f) {
  file.copy(file.path(dir_simple, f),
            file.path(dir_herma,  f),
            overwrite = TRUE)
}))

# Copiar ejecutable
exe_path <- file.path(dir_simple, exe)
if (file.exists(exe_path)) {
  file.copy(exe_path, file.path(dir_herma, exe), overwrite = TRUE)
} else {
  r4ss::get_ss3_exe(dir = dir_herma)
}

cat("Directorio de trabajo:", dir_herma, "\n")


# ============================================================
# PASO 1 — starter.ss: deshabilitar init_values_src
# ============================================================
# Problema: el archivo ss3.par del modelo simple tiene 54
# parámetros. El modelo hermafrodita tendrá 84 (más los Herm_*
# y el cambio de sexo). Si SS3 intenta leer el .par viejo,
# falla con error de dimensión.
#
# Solución: init_values_src = 0 → SS3 usa los INIT del control.ss
#

strt_lines <- readLines(file.path(dir_herma, "starter.ss"))  # leer starter.ss como vector de strings (1 elemento por línea)
idx_init   <- grep("init_values_src", strt_lines)             # encontrar el número de línea que contiene "init_values_src"
cat("Antes:", strt_lines[idx_init], "\n")                     # imprimir el contenido de esa línea antes del cambio

strt_lines[idx_init] <- sub("^1", "0", strt_lines[idx_init]) # reemplazar el "1" inicial de esa línea por "0"
# sub() reemplaza solo la 1ra coincidencia
# "^1" = el "1" debe estar al inicio de la línea (evita reemplazar otros "1")

cat("Después:", strt_lines[idx_init], "\n")                   # imprimir la línea ya modificada para verificar

writeLines(strt_lines, file.path(dir_herma, "starter.ss"))    # escribir el vector completo de vuelta al archivo
# (sobreescribe starter.ss con el cambio aplicado)


# ============================================================
# PASO 2 — control.ss: activar opción de hermafroditismo
# ============================================================
# La opción de hermafroditismo se lee en la sección de biología
# del control.ss:
#
#   0  → ninguno (modelo simple)
#   1  → hembra → macho (protoginia, ej: mero)
#  -1  → macho → hembra (protandria, ej: besugo)
#
# Cuando la opción es != 0, SS3 espera dos líneas adicionales:
#   Hermaphro_season.first_age  (-1 = todas las estaciones)
#   fraction_of_maleSSB_added_to_total_SSB
#     (0 = solo hembras contribuyen a SSB, lo más habitual)
#
# PREGUNTA: ¿por qué en protandria ponemos fraction_of_maleSSB = 0?
# ¿Qué cambiaría en SSB si fuera 0.5?

ctl_lines <- readLines(file.path(dir_herma, "control.ss"))

idx_herma <- grep("hermaphroditism option", ctl_lines)
cat("Antes:\n", ctl_lines[idx_herma], "\n")

# Cambiar opción 0 → -1
ctl_lines[idx_herma] <- sub("^0 #_hermaphroditism", "-1 #_hermaphroditism",
                             ctl_lines[idx_herma])

# Insertar las dos líneas auxiliares inmediatamente después
ctl_lines <- append(
  ctl_lines,
  c("-1 # Hermaphro_season.first_age (seas=-1 means all seasons; first_age must be 0 to 9)",
    "0 # fraction_of_maleSSB_added_to_total_SSB"),
  after = idx_herma
)

cat("Después:\n",
    ctl_lines[idx_herma], "\n",
    ctl_lines[idx_herma + 1], "\n",
    ctl_lines[idx_herma + 2], "\n")


# ============================================================
# PASO 3 — control.ss: fijar crecimiento masculino
# ============================================================
# En el modelo simple los parámetros de crecimiento masculino
# (L_at_Amax_Mal y VonBert_K_Mal) se ESTIMAN (phase = 4).
#
# En el modelo hermafrodita los fijamos (phase = -4) porque:
#   - Los machos son la fase juvenil → menos datos de talla
#   - Hay confusión de identifiabilidad con los parámetros Herm_*
#   - La asignación de individuos a sexo ya la maneja la función
#     de transición, no el crecimiento diferencial
#
# PREGUNTA: ¿en qué situación querríamos estimar el crecimiento
# masculino en un modelo protándrico?

# Cambiar phase 4 → -4 solo en las líneas de machos (Mal)
# Patrón: líneas con "Mal_GP_1" que tienen " 4 " como phase
idx_mal_amax <- grep("L_at_Amax_Mal_GP_1", ctl_lines)
idx_mal_k    <- grep("VonBert_K_Mal_GP_1", ctl_lines)

for (idx in c(idx_mal_amax, idx_mal_k)) {
  cat("Antes:", ctl_lines[idx], "\n")
  # El phase es el 7mo campo numérico; en estos parámetros es " 4 "
  # Reemplazamos " 4 0 0 0 0 0 0 0 #" → " -4 0 0 0 0 0 0 0 #"
  ctl_lines[idx] <- sub("\\b4\\b( 0 0 0 0 0 0 0 #)", "-4\\1", ctl_lines[idx])
  cat("Después:", ctl_lines[idx], "\n")
}
# NOta
# fijar el crecimiento masculino (phase negativo) es una decisión de parsimonia 
# — se le dice al modelo "confía en los parámetros Herm_* para explicar 
# la estructura de sexos, no en un crecimiento diferencial que no puedes estimar bien".

# ============================================================
# PASO 4 — control.ss: agregar parámetros de hermafroditismo
# ============================================================
# SS3 espera 3 parámetros bajo el bloque "# Hermaphroditism":
#
#   Herm_Infl_age_GP_1   — edad de inflexión (50% transición)
#   Herm_stdev_GP_1      — pendiente de la curva logística
#                          (negativo → curva ascendente macho→hembra)
#   Herm_asymptote_GP_1  — fracción máxima que cambia de sexo
#
# La función de transición es logística:
#   P(transición | edad) = asíntota / (1 + exp(-stdev * (edad - infl)))
#
# Valores iniciales usados aquí (igual que simple_hermafrodita):
#   Infl = 15 años, stdev = -0.5, asíntota = 0.40 (40% transiciona)
#
# Todos en phase negativo → fijos. Se pueden activar para estimación
# si hay datos de razón de sexos por edad/talla.
#
# PREGUNTA: si stdev fuera positivo, ¿qué forma tendría la curva?
# ¿Tendría sentido biológico?

herm_parms <- c(
  " 1 40 15 15 5 0 -2 0 0 0 0 0 0 0 # Herm_Infl_age_GP_1",
  " -50 -0.01 -0.5 -0.5 5 0 -3 0 0 0 0 0 0 0 # Herm_stdev_GP_1",
  " 0 1 0.40 0.40 0.5 0 -2 0 0 0 0 0 0 0 # Herm_asymptote_GP_1"
)

# Insertar después del comentario "# Hermaphroditism"
idx_herm_block <- grep("^# Hermaphroditism$", ctl_lines)
if (length(idx_herm_block) == 0) {
  stop("No se encontró '# Hermaphroditism' en control.ss — revisar el archivo")
}

cat("Insertando parámetros Herm_* después de línea", idx_herm_block,
    ":", ctl_lines[idx_herm_block], "\n")

ctl_lines <- append(ctl_lines, herm_parms, after = idx_herm_block)

# Verificar inserción
cat("\nContexto alrededor del bloque Hermaphroditism:\n")
print(ctl_lines[(idx_herm_block):(idx_herm_block + 4)])


# ============================================================
# GUARDAR control.ss modificado
# ============================================================

writeLines(ctl_lines, file.path(dir_herma, "control.ss"))
cat("\ncontrol.ss guardado en:", dir_herma, "\n")


# ============================================================
# PASO 5 — Correr el modelo
# ============================================================
# Antes de correr: verificar que los 4 cambios están en su lugar.
# Comando de diagnóstico rápido:

n_herma_lines <- sum(grepl("hermaphroditism|Herm_", ctl_lines))
cat("Líneas con hermafroditismo en control.ss:", n_herma_lines,
    "(esperado: >= 5)\n")

r4ss::run(
  dir             = dir_herma,
  exe             = exe,
  skipfinished    = FALSE,
  show_in_console = TRUE
)

# ============================================================
# PASO 6 — Verificar convergencia
# ============================================================

rep_herma  <- SS_output(dir = dir_herma, 
                        verbose = FALSE, 
                        printstats = FALSE)
rep_simple <- SS_output(dir = dir_simple, 
                        verbose = FALSE, 
                        printstats = FALSE)

cat(sprintf(
  "\nGradiente — herma: %.2e | simple: %.2e\n",
  rep_herma$maximum_gradient_component,
  rep_simple$maximum_gradient_component
))

# Objetivo: gradiente < 0.001
# Si el gradiente es alto, revisar:
#   1. ¿Se eliminó el ss3.par del modelo simple del directorio herma?
#   2. ¿init_values_src = 0 en starter.ss?
#   3. ¿Los parámetros Herm_* tienen valores iniciales razonables?

# Eliminar ss3.par si existe (puede interferir)
par_file <- file.path(dir_herma, "ss3.par")
if (file.exists(par_file)) {
  file.remove(par_file)
  cat("ss3.par eliminado — re-correr si el gradiente es alto\n")
}

# ============================================================
# PASO 7 — Visualizar la función de transición de sexo
# ============================================================
# subplot 31 = probabilidad de transición de sexo por edad
# subplot 32 = sex ratio acumulado por edad

SSplotBiology(rep_herma, subplots = 31)
SSplotBiology(rep_herma, subplots = 32)
# PREGUNTA: ¿qué forma tendría esta curva si Herm_asymptote = 1?
# ¿Qué implicaría biológicamente para la estructura de la población?

# ============================================================
# PASO 8 — Comparar SSB, reclutamiento y F con el modelo simple
# ============================================================


# 6. Comparación de SSB -------------------------------------------------------
ssb_df <- dplyr::bind_rows(
  rep_simple$timeseries |>
    dplyr::select(Yr, SpawnBio) |>
    dplyr::mutate(Modelo = "Simple"),
  rep_herma$timeseries |>
    dplyr::select(Yr, SpawnBio) |>
    dplyr::mutate(Modelo = "Simple Hermafrodita")
)

p_ssb <- ggplot(ssb_df, aes(x = Yr, y = SpawnBio, colour = Modelo)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c("Simple" = "#2271B2",
                                 "Simple Hermafrodita" = "#D55E00")) +
  labs(
    title    = "Biomasa Desovante (SSB)",
    subtitle = "Comparación simple vs simple_hermafrodita",
    x        = "Año",
    y        = "SSB (t)",
    colour   = NULL
  ) +
  theme_bw() +
  theme(
    panel.grid.minor = element_blank(),
    legend.position  = "bottom",
    text             = element_text(size = 11)
  )

# 7. Comparación de Reclutamiento ---------------------------------------------
recr_df <- dplyr::bind_rows(
  rep_simple$timeseries |>
    dplyr::select(Yr, Recruit_0) |>
    dplyr::mutate(Modelo = "Simple"),
  rep_herma$timeseries |>
    dplyr::select(Yr, Recruit_0) |>
    dplyr::mutate(Modelo = "Simple Hermafrodita")
)

p_recr <- ggplot(recr_df, aes(x = Yr, y = Recruit_0 / 1e3, colour = Modelo)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c("Simple" = "#2271B2",
                                 "Simple Hermafrodita" = "#D55E00")) +
  labs(
    title  = "Reclutamiento (edad 0)",
    x      = "Año",
    y      = "Reclutas (×10³)",
    colour = NULL
  ) +
  theme_bw() +
  theme(
    panel.grid.minor = element_blank(),
    legend.position  = "bottom",
    text             = element_text(size = 11)
  )

# 8. Mortalidad por pesca (F) -------------------------------------------------
f_df <- dplyr::bind_rows(
  rep_simple$timeseries |>
    dplyr::select(Yr, F_value = `F:_1`) |>
    dplyr::mutate(Modelo = "Simple"),
  rep_herma$timeseries |>
    dplyr::select(Yr, F_value = `F:_1`) |>
    dplyr::mutate(Modelo = "Simple Hermafrodita")
) |>
  dplyr::filter(!is.na(F_value))

p_f <- ggplot(f_df, aes(x = Yr, y = F_value, colour = Modelo)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c("Simple" = "#2271B2",
                                 "Simple Hermafrodita" = "#D55E00")) +
  labs(
    title  = "Mortalidad por pesca (F)",
    x      = "Año",
    y      = "F (año⁻¹)",
    colour = NULL
  ) +
  theme_bw() +
  theme(
    panel.grid.minor = element_blank(),
    legend.position  = "bottom",
    text             = element_text(size = 11)
  )

# Panel combinado SSB + Reclutamiento + F -------------------------------------
panel_comp <- (p_ssb + p_recr + p_f) +
  plot_annotation(
    theme = theme(plot.title = element_text(size = 14, face = "bold"))
  )

print(panel_comp)
ggsave(
  file.path(dir_fig, "herma_v2_comparacion_ssb_recr_F.png"),
  panel_comp,
  width  = 9,
  height = 12,
  dpi    = 200
)


# ============================================================
# PASO 9 — Puntos de referencia y verificación vs. referencia
# ============================================================

# 11. Tabla de puntos de referencia -------------------------------------------
get_refpts <- function(rep, label) {
  derived <- rep$derived_quants
  tibble::tibble(
    Modelo    = label,
    SSB_0     = derived[derived$Label == "SSB_unfished",   "Value"],
    SSB_MSY   = derived[derived$Label == "SSB_MSY",        "Value"],
    F_MSY     = derived[derived$Label == "annF_MSY",       "Value"],
    MSY       = derived[derived$Label == "Dead_Catch_MSY", "Value"],
    Depletion = derived[derived$Label == "Bratio_2011",    "Value"]
  )
}

refpts_table <- dplyr::bind_rows(
  get_refpts(rep_simple, "Simple"),
  get_refpts(rep_herma,  "Simple Hermafrodita")
)

print(refpts_table)

# 12. Diferencia relativa en SSB_0 y MSY --------------------------------------
dif_ssb0 <- (refpts_table$SSB_0[2] - refpts_table$SSB_0[1]) /
              refpts_table$SSB_0[1] * 100
dif_msy  <- (refpts_table$MSY[2]   - refpts_table$MSY[1]) /
              refpts_table$MSY[1]   * 100

cat(sprintf(
  "\nDiferencia relativa — SSB_0: %+.1f%%  |  MSY: %+.1f%%\n",
  dif_ssb0, dif_msy
))

# ============================================================
# EJERCICIO OPCIONAL — Invertir el mecanismo: protoginia (hembra → macho)
# ============================================================
# Protandria  (actual):  opción -1  → machos nacen y transicionan a hembras
# Protoginia  (inverso): opción  1  → hembras nacen y transicionan a machos
#
# Solo cambia una línea en control.ss — todo lo demás es idéntico.
# Los parámetros Herm_* describen la misma curva logística en ambos casos.

dir_proto <- here("model_examples", "simple_protoginia")
if (!dir.exists(dir_proto)) dir.create(dir_proto)

# Copiar desde el herma ya modificado (ya tiene los Herm_* y growth fijo)
archivos <- c("data.ss", "control.ss", "forecast.ss", "starter.ss")
invisible(lapply(archivos, function(f) {
  file.copy(file.path(dir_herma, f), file.path(dir_proto, f), overwrite = TRUE)
}))
file.copy(file.path(dir_herma, exe), file.path(dir_proto, exe), overwrite = TRUE)

# Cambiar opción -1 → 1
ctl2 <- readLines(file.path(dir_proto, "control.ss"))
idx  <- grep("hermaphroditism option", ctl2)
ctl2[idx] <- sub("^-1 #_hermaphroditism", "1 #_hermaphroditism", ctl2[idx])
writeLines(ctl2, file.path(dir_proto, "control.ss"))

# Correr
r4ss::run(dir = dir_proto, 
          exe = exe, 
          skipfinished = FALSE, 
          show_in_console = TRUE)

rep_proto <- SS_output(dir = dir_proto, verbose = FALSE, printstats = FALSE)

# Comparar SSB: simple vs protandria vs protoginia
ssb_3 <- dplyr::bind_rows(
  rep_simple$timeseries |> dplyr::select(Yr, SpawnBio) |> dplyr::mutate(Modelo = "Simple"),
  rep_herma$timeseries  |> dplyr::select(Yr, SpawnBio) |> dplyr::mutate(Modelo = "Protandria (♂→♀)"),
  rep_proto$timeseries  |> dplyr::select(Yr, SpawnBio) |> dplyr::mutate(Modelo = "Protoginia (♀→♂)")
)

ggplot(ssb_3, aes(x = Yr, y = SpawnBio, colour = Modelo)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c("Simple"           = "grey40",
                                 "Protandria (♂→♀)" = "#2271B2",
                                 "Protoginia (♀→♂)" = "#D55E00")) +
  labs(title = "SSB — simple vs. protandria vs. protoginia",
       x = "Año", y = "SSB (t)", colour = NULL) +
  theme_bw() +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom")

# SSplotBiology para ver la función de transición invertida
SSplotBiology(rep_proto, subplots = c(31, 32))

# PREGUNTA: ¿por qué la SSB cambia entre protandria y protoginia
# si los parámetros Herm_* son idénticos?
# Pista: piensa en quién contribuye a SSB en cada caso
# y qué sexo es el "reproductivamente activo" en cada opción.
