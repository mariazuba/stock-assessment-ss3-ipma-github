# =========================================================
# PRACTICA DE SENSIBILIDAD - SELECTIVIDAD POR TALLA (SS3)
# =========================================================
#
# ANTES DE EJECUTAR ESTE SCRIPT:
#
# 1. Crear la estructura de carpetas:
#    Ejercicios/dia_2/base/Simple
#    Ejercicios/dia_2/escenarios/Simple_Sel_dlogis
#    Ejercicios/dia_2/escenarios/Simple_Sel_dnorm
#    Ejercicios/dia_2/escenarios/Simple_Sel_spline
#
# 2. Copiar el modelo "Simple" en:
#    - base/Simple
#    - escenarios/Simple_Sel_dlogis
#    - escenarios/Simple_Sel_dnorm
#    - escenarios/Simple_Sel_spline
#
# 3. Modificar manualmente los archivos control.ss:
#
#    ➤ Escenario double logistic:
#       - Cambiar Pattern de FISHERY de 1 a 9
#       - Reemplazar los 2 parámetros de selectividad por 6 parámetros
#
#    ➤ Escenario double normal con plateau:
#       - Cambiar Pattern de FISHERY de 1 a 22
#       - Reemplazar los 2 parámetros de selectividad por 4 parámetros
#
#    ➤ Escenario spline:
#       - Cambiar Pattern de FISHERY de 1 a 27
#       - Cambiar Special de 0 a 5
#       - Reemplazar los 2 parámetros de selectividad por 13 líneas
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

dir_seldl  <- file.path(dir_scenarios, "Simple_Sel_dlogis")
dir_seldn  <- file.path(dir_scenarios, "Simple_Sel_dnorm")
dir_selspl <- file.path(dir_scenarios, "Simple_Sel_spline")


# =========================================================
# Crear estructura de carpetas
# =========================================================

dir_create(dir_base_root, recurse = TRUE)
dir_create(dir_scenarios, recurse = TRUE)
dir_create(dir_seldl, recurse = TRUE)
dir_create(dir_seldn, recurse = TRUE)
dir_create(dir_selspl, recurse = TRUE)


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

ctl$size_selex_types
ctl$size_selex_parms
ctl$age_selex_types
ctl$age_selex_parms


# =========================================================
# Copiar escenarios
# =========================================================

if (length(dir_ls(dir_seldl, recurse = FALSE)) == 0) {
  file_copy(
    path = dir_ls(dir_base, type = "file"),
    new_path = file.path(
      dir_seldl,
      path_file(dir_ls(dir_base, type = "file"))
    ),
    overwrite = TRUE
  )
}

if (length(dir_ls(dir_seldn, recurse = FALSE)) == 0) {
  file_copy(
    path = dir_ls(dir_base, type = "file"),
    new_path = file.path(
      dir_seldn,
      path_file(dir_ls(dir_base, type = "file"))
    ),
    overwrite = TRUE
  )
}

if (length(dir_ls(dir_selspl, recurse = FALSE)) == 0) {
  file_copy(
    path = dir_ls(dir_base, type = "file"),
    new_path = file.path(
      dir_selspl,
      path_file(dir_ls(dir_base, type = "file"))
    ),
    overwrite = TRUE
  )
}


# =========================================================
# Leer escenarios
# =========================================================

dat_dl <- SS_readdat(
  file = file.path(dir_seldl, "data.ss"),
  verbose = FALSE
)

ctl_dl <- SS_readctl(
  file = file.path(dir_seldl, "control.ss"),
  use_datlist = TRUE,
  datlist = dat_dl,
  verbose = FALSE
)

dat_dn <- SS_readdat(
  file = file.path(dir_seldn, "data.ss"),
  verbose = FALSE
)

ctl_dn <- SS_readctl(
  file = file.path(dir_seldn, "control.ss"),
  use_datlist = TRUE,
  datlist = dat_dn,
  verbose = FALSE
)

dat_spl <- SS_readdat(
  file = file.path(dir_selspl, "data.ss"),
  verbose = FALSE
)

ctl_spl <- SS_readctl(
  file = file.path(dir_selspl, "control.ss"),
  use_datlist = TRUE,
  datlist = dat_spl,
  verbose = FALSE
)

ctl_dl$size_selex_types
ctl_dl$size_selex_parms

ctl_dn$size_selex_types
ctl_dn$size_selex_parms

ctl_spl$size_selex_types
ctl_spl$size_selex_parms


# =========================================================
# Ejecutar modelos
# =========================================================

# r4ss::get_ss3_exe(dir = dir_base)
# r4ss::get_ss3_exe(dir = dir_seldl)
# r4ss::get_ss3_exe(dir = dir_seldn)
# r4ss::get_ss3_exe(dir = dir_selspl)

exe <- "ss3"

run(dir_base,  exe = exe, skipfinished = FALSE, show_in_console = TRUE)
run(dir_seldl, exe = exe, skipfinished = FALSE, show_in_console = TRUE)
run(dir_seldn, exe = exe, skipfinished = FALSE,show_in_console = TRUE)
run(dir_selspl, exe = exe, skipfinished = FALSE, show_in_console = TRUE)


# =========================================================
# Leer outputs
# =========================================================

rep_base  <- SS_output(dir = dir_base,  verbose = FALSE)
rep_dl    <- SS_output(dir = dir_seldl, verbose = FALSE)
rep_dn    <- SS_output(dir = dir_seldn, verbose = FALSE)
rep_spl   <- SS_output(dir = dir_selspl, verbose = FALSE)


# =========================================================
# Selectividad por talla
# =========================================================

sel_base <- rep_base$sizeselex %>%
  filter(Factor == "Lsel", Sex == 1) %>%
  pivot_longer(
    cols = matches("^[0-9]+"),
    names_to = "Length",
    values_to = "Selex"
  ) %>%
  mutate(
    Length = as.numeric(Length),
    Model = "Logística"
  )

sel_dl <- rep_dl$sizeselex %>%
  filter(Factor == "Lsel", Sex == 1) %>%
  pivot_longer(
    cols = matches("^[0-9]+"),
    names_to = "Length",
    values_to = "Selex"
  ) %>%
  mutate(
    Length = as.numeric(Length),
    Model = "Double logistic"
  )

sel_dn <- rep_dn$sizeselex %>%
  filter(Factor == "Lsel", Sex == 1) %>%
  pivot_longer(
    cols = matches("^[0-9]+"),
    names_to = "Length",
    values_to = "Selex"
  ) %>%
  mutate(
    Length = as.numeric(Length),
    Model = "Double normal"
  )

sel_spl <- rep_spl$sizeselex %>%
  filter(Factor == "Lsel", Sex == 1) %>%
  pivot_longer(
    cols = matches("^[0-9]+"),
    names_to = "Length",
    values_to = "Selex"
  ) %>%
  mutate(
    Length = as.numeric(Length),
    Model = "Spline"
  )

sel_all <- bind_rows(sel_base, sel_dl, sel_dn, sel_spl)

sel_plot <- sel_all %>%
  filter(!is.na(Selex)) %>%
  mutate(
    Fleet = factor(
      Fleet,
      levels = c(1, 2, 3),
      labels = c("FISHERY", "SURVEY1", "SURVEY2")
    )
  )

year_show <- 2001

ggplot(sel_plot %>% filter(Yr == year_show),
       aes(x = Length, y = Selex, color = Model)) +
  geom_line(linewidth = 1.3) +
  facet_wrap(~Fleet) +
  theme_minimal() +
  labs(
    title = paste("Selectividad por talla en", year_show),
    x = "Talla",
    y = "Selectividad"
  )


# =========================================================
# Selectividad solo para FISHERY
# =========================================================

ggplot(sel_plot %>% filter(Yr == year_show, Fleet == "FISHERY"),
       aes(x = Length, y = Selex, color = Model)) +
  geom_line(linewidth = 1.4) +
  theme_minimal() +
  labs(
    title = paste("Selectividad por talla - FISHERY -", year_show),
    x = "Talla",
    y = "Selectividad"
  )


# =========================================================
# Series temporales
# =========================================================

ts_base <- rep_base$timeseries %>%
  filter(Era == "TIME") %>%
  select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
  mutate(Model = "Logística")

ts_dl <- rep_dl$timeseries %>%
  filter(Era == "TIME") %>%
  select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
  mutate(Model = "Double logistic")

ts_dn <- rep_dn$timeseries %>%
  filter(Era == "TIME") %>%
  select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
  mutate(Model = "Double normal")

ts_spl <- rep_spl$timeseries %>%
  filter(Era == "TIME") %>%
  select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
  mutate(Model = "Spline")

ts_all <- bind_rows(ts_base, ts_dl, ts_dn, ts_spl)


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
  get_metrics(rep_base, "Logística"),
  get_metrics(rep_dl, "Double logistic"),
  get_metrics(rep_dn, "Double normal"),
  get_metrics(rep_spl, "Spline")
)

metrics_compare


# =========================================================
# Talla media observada y ajustada
# =========================================================

calc_mean_length <- function(df, model_name) {
  df %>%
    filter(
      Fleet %in% c(1, 2),
      Used == "yes",
      Sex == 1
    ) %>%
    group_by(Fleet, Yr) %>%
    summarise(
      mean_obs = sum(Bin * Obs, na.rm = TRUE) / sum(Obs, na.rm = TRUE),
      mean_exp = sum(Bin * Exp, na.rm = TRUE) / sum(Exp, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(Model = model_name)
}

meanlen_base <- calc_mean_length(rep_base$lendbase, "Logística")
meanlen_dl   <- calc_mean_length(rep_dl$lendbase, "Double logistic")
meanlen_dn   <- calc_mean_length(rep_dn$lendbase, "Double normal")
meanlen_spl  <- calc_mean_length(rep_spl$lendbase, "Spline")

obs_mean <- meanlen_base %>%
  transmute(Fleet, Yr, Model = "Observado", mean = mean_obs)

pred_mean <- bind_rows(
  meanlen_base,
  meanlen_dl,
  meanlen_dn,
  meanlen_spl
) %>%
  transmute(Fleet, Yr, Model, mean = mean_exp)

meanlen_plot <- bind_rows(obs_mean, pred_mean) %>%
  mutate(
    Fleet = factor(
      Fleet,
      levels = c(1, 2),
      labels = c("FISHERY", "SURVEY1")
    )
  )

ggplot() +
  geom_point(
    data = meanlen_plot %>% filter(Model == "Observado"),
    aes(x = Yr, y = mean),
    size = 2,
    color = "black"
  ) +
  geom_line(
    data = meanlen_plot %>% filter(Model != "Observado"),
    aes(x = Yr, y = mean, color = Model),
    linewidth = 1
  ) +
  facet_wrap(~Fleet, scales = "free_y") +
  theme_bw() +
  labs(
    title = "Talla media observada y ajustada",
    x = "Año",
    y = "Talla media",
    color = "Modelo"
  )