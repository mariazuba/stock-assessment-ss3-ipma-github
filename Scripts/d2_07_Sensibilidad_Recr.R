# =========================================================
# PRACTICA DE SENSIBILIDAD - RECLUTAMIENTO (SS3)
# =========================================================
#
# ANTES DE EJECUTAR ESTE SCRIPT:
#
# 1. Crear la estructura de carpetas:
#    Ejercicios/dia_2/base/Simple
#    Ejercicios/dia_2/escenarios/Simple_SR_Ricker
#    Ejercicios/dia_2/escenarios/Simple_SR_Hockey
#    Ejercicios/dia_2/escenarios/Simple_SR_BH_flattop
#    Ejercicios/dia_2/escenarios/Simple_sigmaR_low
#    Ejercicios/dia_2/escenarios/Simple_sigmaR_high
#    Ejercicios/dia_2/escenarios/Simple_steepness_low_fixed
#    Ejercicios/dia_2/escenarios/Simple_bias_recommended
#
# 2. Copiar el modelo "Simple" en:
#    - base/Simple
#    - cada carpeta de escenarios
#
# 3. Modificar manualmente los archivos control.ss:
#
#    ➤ Escenario Ricker:
#       - Cambiar SR_function de 3 a 2
#
#    ➤ Escenario Hockey-stick:
#       - Cambiar SR_function de 3 a 5
#       - Revisar el bloque de parámetros de reclutamiento
#
#    ➤ Escenario Beverton-Holt flattop:
#       - Cambiar SR_function de 3 a 6
#
#    ➤ Escenario sigmaR bajo:
#       - Cambiar SR_sigmaR de 0.6 a 0.48
#
#    ➤ Escenario sigmaR alto:
#       - Cambiar SR_sigmaR de 0.6 a 0.72
#
#    ➤ Escenario steepness bajo fijo:
#       - Cambiar SR_BH_steep a 0.4
#       - Cambiar PHASE de SR_BH_steep a -4
#
#    ➤ Escenario bias adjustment recomendado:
#       - Reemplazar el bloque de bias adjustment por el recomendado
#         por SS_fitbiasramp()
#
# 4. Guardar los cambios antes de ejecutar este script
#
# =========================================================


# =========================================================
# Cargar librerías
# =========================================================

library(here)
library(r4ss)
library(dplyr)
library(ggplot2)
library(readr)
library(fs)
library(tidyr)
library(tibble)


# =========================================================
# Definir directorios
# =========================================================

model <- "Simple"

dir_model <- here("model_examples", model)

dir_work <- here("Ejercicios", "dia_2")

dir_base_root <- file.path(dir_work, "base")
dir_scenarios <- file.path(dir_work, "escenarios")

dir_base <- file.path(dir_base_root, model)

dir_sr_ricker  <- file.path(dir_scenarios, "Simple_SR_Ricker")
dir_sr_hockey  <- file.path(dir_scenarios, "Simple_SR_Hockey")
dir_sr_flattop <- file.path(dir_scenarios, "Simple_SR_BH_flattop")
dir_sigma_low  <- file.path(dir_scenarios, "Simple_sigmaR_low")
dir_sigma_high <- file.path(dir_scenarios, "Simple_sigmaR_high")
dir_steep_low  <- file.path(dir_scenarios, "Simple_steepness_low_fixed")
dir_bias_rec   <- file.path(dir_scenarios, "Simple_bias_recommended")


# =========================================================
# Crear estructura de carpetas
# =========================================================

dir_create(dir_base_root, recurse = TRUE)
dir_create(dir_scenarios, recurse = TRUE)
dir_create(dir_sr_ricker, recurse = TRUE)
dir_create(dir_sr_hockey, recurse = TRUE)
dir_create(dir_sr_flattop, recurse = TRUE)
dir_create(dir_sigma_low, recurse = TRUE)
dir_create(dir_sigma_high, recurse = TRUE)
dir_create(dir_steep_low, recurse = TRUE)
dir_create(dir_bias_rec, recurse = TRUE)


# =========================================================
# Preparar el modelo base
# =========================================================

if (!dir_exists(dir_base) || length(dir_ls(dir_base, recurse = FALSE)) == 0) {
  file.copy(
    from = dir_model,
    to = dir_base_root,
    recursive = TRUE,
    overwrite = TRUE
  )
}


# =========================================================
# Leer modelo base
# =========================================================

dat <- SS_readdat(
  file = file.path(dir_base, "data.ss"),
  verbose = FALSE
)

ctl <- SS_readctl(
  file = file.path(dir_base, "control.ss"),
  use_datlist = TRUE,
  datlist = dat,
  verbose = FALSE
)

ctl$SR_function
ctl$SR_parms


# =========================================================
# Copiar escenarios
# =========================================================

if (length(dir_ls(dir_sr_ricker, recurse = FALSE)) == 0) {
  file_copy(
    path = dir_ls(dir_base, type = "file"),
    new_path = file.path(dir_sr_ricker, path_file(dir_ls(dir_base, type = "file"))),
    overwrite = TRUE
  )
}

if (length(dir_ls(dir_sr_hockey, recurse = FALSE)) == 0) {
  file_copy(
    path = dir_ls(dir_base, type = "file"),
    new_path = file.path(dir_sr_hockey, path_file(dir_ls(dir_base, type = "file"))),
    overwrite = TRUE
  )
}

if (length(dir_ls(dir_sr_flattop, recurse = FALSE)) == 0) {
  file_copy(
    path = dir_ls(dir_base, type = "file"),
    new_path = file.path(dir_sr_flattop, path_file(dir_ls(dir_base, type = "file"))),
    overwrite = TRUE
  )
}

if (length(dir_ls(dir_sigma_low, recurse = FALSE)) == 0) {
  file_copy(
    path = dir_ls(dir_base, type = "file"),
    new_path = file.path(dir_sigma_low, path_file(dir_ls(dir_base, type = "file"))),
    overwrite = TRUE
  )
}

if (length(dir_ls(dir_sigma_high, recurse = FALSE)) == 0) {
  file_copy(
    path = dir_ls(dir_base, type = "file"),
    new_path = file.path(dir_sigma_high, path_file(dir_ls(dir_base, type = "file"))),
    overwrite = TRUE
  )
}

if (length(dir_ls(dir_steep_low, recurse = FALSE)) == 0) {
  file_copy(
    path = dir_ls(dir_base, type = "file"),
    new_path = file.path(dir_steep_low, path_file(dir_ls(dir_base, type = "file"))),
    overwrite = TRUE
  )
}

if (length(dir_ls(dir_bias_rec, recurse = FALSE)) == 0) {
  file_copy(
    path = dir_ls(dir_base, type = "file"),
    new_path = file.path(dir_bias_rec, path_file(dir_ls(dir_base, type = "file"))),
    overwrite = TRUE
  )
}


# =========================================================
# Leer escenarios
# =========================================================

dat_ricker <- SS_readdat(
  file = file.path(dir_sr_ricker, "data.ss"),
  verbose = FALSE
)

ctl_ricker <- SS_readctl(
  file = file.path(dir_sr_ricker, "control.ss"),
  use_datlist = TRUE,
  datlist = dat_ricker,
  verbose = FALSE
)

dat_hockey <- SS_readdat(
  file = file.path(dir_sr_hockey, "data.ss"),
  verbose = FALSE
)

ctl_hockey <- SS_readctl(
  file = file.path(dir_sr_hockey, "control.ss"),
  use_datlist = TRUE,
  datlist = dat_hockey,
  verbose = FALSE
)

dat_flattop <- SS_readdat(
  file = file.path(dir_sr_flattop, "data.ss"),
  verbose = FALSE
)

ctl_flattop <- SS_readctl(
  file = file.path(dir_sr_flattop, "control.ss"),
  use_datlist = TRUE,
  datlist = dat_flattop,
  verbose = FALSE
)

dat_sigma_low <- SS_readdat(
  file = file.path(dir_sigma_low, "data.ss"),
  verbose = FALSE
)

ctl_sigma_low <- SS_readctl(
  file = file.path(dir_sigma_low, "control.ss"),
  use_datlist = TRUE,
  datlist = dat_sigma_low,
  verbose = FALSE
)

dat_sigma_high <- SS_readdat(
  file = file.path(dir_sigma_high, "data.ss"),
  verbose = FALSE
)

ctl_sigma_high <- SS_readctl(
  file = file.path(dir_sigma_high, "control.ss"),
  use_datlist = TRUE,
  datlist = dat_sigma_high,
  verbose = FALSE
)

dat_steep_low <- SS_readdat(
  file = file.path(dir_steep_low, "data.ss"),
  verbose = FALSE
)

ctl_steep_low <- SS_readctl(
  file = file.path(dir_steep_low, "control.ss"),
  use_datlist = TRUE,
  datlist = dat_steep_low,
  verbose = FALSE
)

dat_bias_rec <- SS_readdat(
  file = file.path(dir_bias_rec, "data.ss"),
  verbose = FALSE
)

ctl_bias_rec <- SS_readctl(
  file = file.path(dir_bias_rec, "control.ss"),
  use_datlist = TRUE,
  datlist = dat_bias_rec,
  verbose = FALSE
)

ctl_ricker$SR_function
ctl_ricker$SR_parms

ctl_hockey$SR_function
ctl_hockey$SR_parms

ctl_flattop$SR_function
ctl_flattop$SR_parms

ctl_sigma_low$SR_parms
ctl_sigma_high$SR_parms
ctl_steep_low$SR_parms
ctl_bias_rec$SR_parms


# =========================================================
# Ejecutar modelos
# =========================================================

# r4ss::get_ss3_exe(dir = dir_base)
# r4ss::get_ss3_exe(dir = dir_sr_ricker)
# r4ss::get_ss3_exe(dir = dir_sr_hockey)
# r4ss::get_ss3_exe(dir = dir_sr_flattop)
# r4ss::get_ss3_exe(dir = dir_sigma_low)
# r4ss::get_ss3_exe(dir = dir_sigma_high)
# r4ss::get_ss3_exe(dir = dir_steep_low)
# r4ss::get_ss3_exe(dir = dir_bias_rec)

exe <- "ss3"

run(dir_base,       exe = exe, skipfinished = FALSE)
run(dir_sr_ricker,  exe = exe, skipfinished = FALSE)
run(dir_sr_hockey,  exe = exe, skipfinished = FALSE)
run(dir_sr_flattop, exe = exe, skipfinished = FALSE)
run(dir_sigma_low,  exe = exe, skipfinished = FALSE)
run(dir_sigma_high, exe = exe, skipfinished = FALSE)
run(dir_steep_low,  exe = exe, skipfinished = FALSE)
run(dir_bias_rec,   exe = exe, skipfinished = FALSE)


# =========================================================
# Leer outputs
# =========================================================

rep_base <- SS_output(dir = dir_base, verbose = FALSE)
rep_ricker <- SS_output(dir = dir_sr_ricker, verbose = FALSE)
rep_hockey <- SS_output(dir = dir_sr_hockey, verbose = FALSE)
rep_flattop <- SS_output(dir = dir_sr_flattop, verbose = FALSE)
rep_sigma_low <- SS_output(dir = dir_sigma_low, verbose = FALSE)
rep_sigma_high <- SS_output(dir = dir_sigma_high, verbose = FALSE)
rep_steep_low <- SS_output(dir = dir_steep_low, verbose = FALSE)
rep_bias_rec <- SS_output(dir = dir_bias_rec, verbose = FALSE)


# =========================================================
# Series temporales
# =========================================================

ts_base <- rep_base$timeseries %>%
  filter(Era == "TIME") %>%
  select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
  mutate(Model = "Base BH")

ts_ricker <- rep_ricker$timeseries %>%
  filter(Era == "TIME") %>%
  select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
  mutate(Model = "Ricker")

ts_hockey <- rep_hockey$timeseries %>%
  filter(Era == "TIME") %>%
  select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
  mutate(Model = "Hockey-stick")

ts_flattop <- rep_flattop$timeseries %>%
  filter(Era == "TIME") %>%
  select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
  mutate(Model = "BH flattop")

ts_sigma_low <- rep_sigma_low$timeseries %>%
  filter(Era == "TIME") %>%
  select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
  mutate(Model = "sigmaR bajo")

ts_sigma_high <- rep_sigma_high$timeseries %>%
  filter(Era == "TIME") %>%
  select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
  mutate(Model = "sigmaR alto")

ts_steep_low <- rep_steep_low$timeseries %>%
  filter(Era == "TIME") %>%
  select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
  mutate(Model = "steepness bajo fijo")

ts_bias_rec <- rep_bias_rec$timeseries %>%
  filter(Era == "TIME") %>%
  select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
  mutate(Model = "bias recomendado")

ts_all <- bind_rows(
  ts_base,
  ts_ricker,
  ts_hockey,
  ts_flattop,
  ts_sigma_low,
  ts_sigma_high,
  ts_steep_low,
  ts_bias_rec
)


# =========================================================
# Biomasa desovante
# =========================================================

ggplot(ts_all, aes(x = Yr, y = SpawnBio, color = Model)) +
  geom_line(linewidth = 1.2) +
  theme_minimal() +
  labs(
    title = "Biomasa desovante",
    x = "Año",
    y = "SpawnBio"
  )


# =========================================================
# Reclutamiento
# =========================================================

ggplot(ts_all, aes(x = Yr, y = Recruit_0, color = Model)) +
  geom_line(linewidth = 1.2) +
  theme_minimal() +
  labs(
    title = "Reclutamiento",
    x = "Año",
    y = "Recruit_0"
  )


# =========================================================
# Mortalidad por pesca
# =========================================================

ggplot(ts_all, aes(x = Yr, y = `F:_1`, color = Model)) +
  geom_line(linewidth = 1.2) +
  theme_minimal() +
  labs(
    title = "Mortalidad por pesca",
    x = "Año",
    y = "F"
  )


# =========================================================
# Comparación conjunta
# =========================================================

ts_long <- ts_all %>%
  pivot_longer(
    cols = c(Bio_all, SpawnBio, Recruit_0, `F:_1`),
    names_to = "Indicator",
    values_to = "Value"
  ) %>%
  mutate(
    Indicator = recode(
      Indicator,
      Bio_all = "Biomasa total",
      SpawnBio = "Biomasa desovante",
      Recruit_0 = "Reclutamiento",
      `F:_1` = "Mortalidad por pesca"
    )
  )

ggplot(ts_long, aes(x = Yr, y = Value, color = Model)) +
  geom_line(linewidth = 1.1) +
  facet_wrap(~Indicator, scales = "free_y", ncol = 2) +
  theme_minimal() +
  labs(
    title = "Comparación de resultados principales",
    x = "Año",
    y = NULL
  )


# =========================================================
# Resumen
# =========================================================

summary_compare <- ts_all %>%
  group_by(Model) %>%
  summarise(
    Bio_all = mean(Bio_all, na.rm = TRUE),
    SpawnBio = mean(SpawnBio, na.rm = TRUE),
    Recruit = mean(Recruit_0, na.rm = TRUE),
    F = mean(`F:_1`, na.rm = TRUE)
  )

summary_compare


# =========================================================
# Métricas simples de ajuste
# =========================================================

get_metrics <- function(rep, model_name) {
  
  ll_total <- rep$likelihoods_used["TOTAL", "values"]
  
  tibble(
    Model = model_name,
    Max_gradient = rep$maximum_gradient,
    N_parameters = rep$N_estimated_parameters,
    Likelihood_total = ll_total,
    AIC = 2 * rep$N_estimated_parameters + 2 * ll_total
  )
}

metrics_compare <- bind_rows(
  get_metrics(rep_base, "Base BH"),
  get_metrics(rep_ricker, "Ricker"),
  get_metrics(rep_hockey, "Hockey-stick"),
  get_metrics(rep_flattop, "BH flattop"),
  get_metrics(rep_sigma_low, "sigmaR bajo"),
  get_metrics(rep_sigma_high, "sigmaR alto"),
  get_metrics(rep_steep_low, "steepness bajo fijo"),
  get_metrics(rep_bias_rec, "bias recomendado")
)

metrics_compare


# =========================================================
# Curvas stock-recluta
# =========================================================

sr_base <- rep_base$recruit %>%
  select(Yr, SpawnBio, exp_recr, pred_recr) %>%
  mutate(Model = "Base BH")

sr_ricker <- rep_ricker$recruit %>%
  select(Yr, SpawnBio, exp_recr, pred_recr) %>%
  mutate(Model = "Ricker")

sr_hockey <- rep_hockey$recruit %>%
  select(Yr, SpawnBio, exp_recr, pred_recr) %>%
  mutate(Model = "Hockey-stick")

sr_flattop <- rep_flattop$recruit %>%
  select(Yr, SpawnBio, exp_recr, pred_recr) %>%
  mutate(Model = "BH flattop")

sr_steep <- rep_steep_low$recruit %>%
  select(Yr, SpawnBio, exp_recr, pred_recr) %>%
  mutate(Model = "steepness bajo fijo")

sr_all <- bind_rows(
  sr_base,
  sr_ricker,
  sr_hockey,
  sr_flattop,
  sr_steep
)

ggplot(sr_all, aes(x = SpawnBio, y = exp_recr, color = Model, linetype = Model)) +
  geom_line(linewidth = 1.2) +
  theme_minimal() +
  labs(
    title = "Curvas stock-recluta por escenario",
    x = "Biomasa desovante",
    y = "Reclutamiento esperado"
  )


# =========================================================
# Desvíos de reclutamiento
# =========================================================

dev_base <- rep_base$recruit %>%
  select(Yr, dev) %>%
  mutate(Model = "Base BH")

dev_sigma_low <- rep_sigma_low$recruit %>%
  select(Yr, dev) %>%
  mutate(Model = "sigmaR bajo")

dev_sigma_high <- rep_sigma_high$recruit %>%
  select(Yr, dev) %>%
  mutate(Model = "sigmaR alto")

dev_bias <- rep_bias_rec$recruit %>%
  select(Yr, dev) %>%
  mutate(Model = "bias recomendado")

dev_all <- bind_rows(
  dev_base,
  dev_sigma_low,
  dev_sigma_high,
  dev_bias
)

ggplot(dev_all, aes(x = Yr, y = dev, color = Model)) +
  geom_hline(yintercept = 0, linetype = 2) +
  geom_line(linewidth = 1) +
  theme_minimal() +
  labs(
    title = "Desvíos de reclutamiento",
    x = "Año",
    y = "Recruitment deviation"
  )


# =========================================================
# Diagnóstico de desvíos de reclutamiento
# =========================================================

SSplotRecdevs(rep_base, subplots = 3)
SSplotRecdevs(rep_sigma_low, subplots = 3)
SSplotRecdevs(rep_sigma_high, subplots = 3)
SSplotRecdevs(rep_bias_rec, subplots = 3)


# =========================================================
# Bias adjustment
# =========================================================

bias_base <- rep_base$recruit %>%
  select(Yr, biasadjuster) %>%
  mutate(Type = "Base")

bias_rec <- rep_bias_rec$recruit %>%
  select(Yr, biasadjuster) %>%
  mutate(Type = "Bias recomendado")

bias_all <- bind_rows(bias_base, bias_rec)

ggplot(bias_all, aes(x = Yr, y = biasadjuster, linetype = Type)) +
  geom_line(linewidth = 1.2, color = "black") +
  geom_point(
    data = subset(bias_all, Type == "Bias recomendado"),
    size = 2,
    shape = 1,
    color = "black"
  ) +
  scale_linetype_manual(
    values = c("Base" = 2, "Bias recomendado" = 1)
  ) +
  scale_y_continuous(
    limits = c(0, 1.05),
    breaks = seq(0, 1, by = 0.2),
    expand = c(0, 0)
  ) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    legend.position = "top",
    legend.title = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5)
  ) +
  labs(
    title = "Bias adjustment",
    x = "Año",
    y = "Bias adjuster"
  )


# =========================================================
# Gráficos stock-recluta de r4ss
# =========================================================

SSplotSpawnrecruit(rep_base, subplots = 2)
SSplotSpawnrecruit(rep_ricker, subplots = 2)
SSplotSpawnrecruit(rep_hockey, subplots = 2)
SSplotSpawnrecruit(rep_flattop, subplots = 2)
SSplotSpawnrecruit(rep_steep_low, subplots = 2)


# =========================================================
# Sensibilidad relativa Cope y Gertseva
# =========================================================

modelos_sens <- SSsummarize(
  biglist = list(
    rep_base,
    rep_ricker,
    rep_hockey,
    rep_flattop,
    rep_sigma_low,
    rep_sigma_high,
    rep_steep_low,
    rep_bias_rec
  )
)

nombres_modelos <- c(
  "Base BH",
  "Ricker",
  "Hockey-stick",
  "BH flattop",
  "sigmaR bajo",
  "sigmaR alto",
  "steepness bajo fijo",
  "bias recomendado"
)

dir_sensi <- file.path(dir_work, "sensibilidad_reclutamiento")
dir_create(dir_sensi, recurse = TRUE)

SS_Sensi_plot(
  model.summaries = modelos_sens,
  dir = dir_sensi,
  current.year = max(rep_base$timeseries$Yr),
  mod.names = nombres_modelos,
  sensi_xlab = "Escenarios de sensibilidad"
)


# =========================================================
# Incertidumbre de steepness
# =========================================================

steep <- rep_base$estimated_non_dev_parameters %>%
  rownames_to_column("Parameter") %>%
  filter(Parameter == "SR_BH_steep")

steep

steep_uncertainty <- steep %>%
  mutate(
    CV = Parm_StDev / Value,
    Lower_95 = Value - 1.96 * Parm_StDev,
    Upper_95 = Value + 1.96 * Parm_StDev
  )

steep_uncertainty

steep %>%
  select(Parameter, Value, Parm_StDev, Prior, Pr_SD, Pr_type, Pr_Like, Gradient)


# =========================================================
# Interpretación general
# =========================================================
#
# Sensibilidad estructural:
# - Ricker
# - Hockey-stick
# - BH flattop
#
# Sensibilidad paramétrica:
# - sigmaR bajo
# - sigmaR alto
# - steepness bajo fijo
# - bias adjustment recomendado
#
# Nota importante:
# En el escenario de steepness bajo, el parámetro debe quedar fijo.
# Si steepness se sigue estimando, el modelo puede volver a un valor
# similar al caso base y la curva Beverton-Holt puede no cambiar claramente.
#
# Para evaluar la incertidumbre de steepness conviene revisar:
# - error estándar
# - gradiente
# - cercanía al prior
# - contribución del prior a la likelihood
# - perfil de likelihood
#
# =========================================================