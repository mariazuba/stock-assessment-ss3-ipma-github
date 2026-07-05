# =========================================================
# PRACTICA DE SENSIBILIDAD - SELECTIVIDAD VARIABLE EN EL TIEMPO (SS3)
# =========================================================
#
# ANTES DE EJECUTAR ESTE SCRIPT:
#
# 1. Crear estructura de carpetas:
#
#    Ejercicios/dia_2/base/Simple
#    Ejercicios/dia_2/escenarios/Simple_Sel_log_var
#    Ejercicios/dia_2/escenarios/Simple_Sel_log_blk
#    Ejercicios/dia_2/escenarios/Simple_Sel_log_rwalk
#
# 2. Copiar el modelo "Simple" en:
#
#    - base/Simple
#    - escenarios/Simple_Sel_log_var
#    - escenarios/Simple_Sel_log_blk
#    - escenarios/Simple_Sel_log_rwalk
#
# 3. Modificar manualmente los archivos control.ss:
#
#    ➤ Selectividad variable:
#       - Activar time-varying selex en AUTOGEN
#       - Cambiar Block a valores negativos: -1, -2, -3
#       - Incluir timevary selex parameters
#       - Incluir deviation vectors for timevary parameters
#
#    ➤ Selectividad por bloques:
#       - Activar time-varying selex en AUTOGEN
#       - Definir 2 block patterns
#       - Activar Block = 1 para FISHERY
#       - Activar Block = 2 para SURVEY1
#       - Usar Blk_Fxn = 2
#       - Definir parámetros de bloque
#
#    ➤ Selectividad random walk:
#       - Activar time-varying selex en AUTOGEN
#       - Usar use_dev = 3 en Size_inflection_FISHERY
#       - Definir dev_se y rho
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

dir_selvar   <- file.path(dir_scenarios, "Simple_Sel_log_var")
dir_selblk   <- file.path(dir_scenarios, "Simple_Sel_log_blk")
dir_selrwalk <- file.path(dir_scenarios, "Simple_Sel_log_rwalk")


# =========================================================
# Crear estructura de carpetas
# =========================================================

dir_create(dir_base_root, recurse = TRUE)
dir_create(dir_scenarios, recurse = TRUE)

dir_create(dir_selvar, recurse = TRUE)
dir_create(dir_selblk, recurse = TRUE)
dir_create(dir_selrwalk, recurse = TRUE)


# =========================================================
# Preparar modelo base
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
ctl$age_selex_types
ctl$size_selex_parms
ctl$age_selex_parms


# =========================================================
# Copiar escenarios desde modelo base
# =========================================================

if (length(dir_ls(dir_selvar, recurse = FALSE)) == 0) {
  file_copy(
    path = dir_ls(dir_base, type = "file"),
    new_path = file.path(dir_selvar, path_file(dir_ls(dir_base, type = "file"))),
    overwrite = TRUE
  )
}

if (length(dir_ls(dir_selblk, recurse = FALSE)) == 0) {
  file_copy(
    path = dir_ls(dir_base, type = "file"),
    new_path = file.path(dir_selblk, path_file(dir_ls(dir_base, type = "file"))),
    overwrite = TRUE
  )
}

if (length(dir_ls(dir_selrwalk, recurse = FALSE)) == 0) {
  file_copy(
    path = dir_ls(dir_base, type = "file"),
    new_path = file.path(dir_selrwalk, path_file(dir_ls(dir_base, type = "file"))),
    overwrite = TRUE
  )
}


# =========================================================
# Leer escenarios modificados
# =========================================================

dat_selvar <- SS_readdat(
  file = file.path(dir_selvar, "data.ss"),
  verbose = FALSE
)

ctl_selvar <- SS_readctl(
  file = file.path(dir_selvar, "control.ss"),
  use_datlist = TRUE,
  datlist = dat_selvar,
  verbose = FALSE
)

dat_selblk <- SS_readdat(
  file = file.path(dir_selblk, "data.ss"),
  verbose = FALSE
)

ctl_selblk <- SS_readctl(
  file = file.path(dir_selblk, "control.ss"),
  use_datlist = TRUE,
  datlist = dat_selblk,
  verbose = FALSE
)

dat_selrwalk <- SS_readdat(
  file = file.path(dir_selrwalk, "data.ss"),
  verbose = FALSE
)

ctl_selrwalk <- SS_readctl(
  file = file.path(dir_selrwalk, "control.ss"),
  use_datlist = TRUE,
  datlist = dat_selrwalk,
  verbose = FALSE
)


# =========================================================
# Revisar configuración de selectividad
# =========================================================

ctl_selvar$time_vary_auto_generation
ctl_selvar$size_selex_parms
ctl_selvar$size_selex_parms_tv

ctl_selblk$N_Block_Designs
ctl_selblk$blocks_per_pattern
ctl_selblk$time_vary_auto_generation
ctl_selblk$size_selex_parms
ctl_selblk$size_selex_parms_tv

ctl_selrwalk$time_vary_auto_generation
ctl_selrwalk$size_selex_parms
ctl_selrwalk$size_selex_parms_tv


# =========================================================
# Ejecutar modelos
# =========================================================

# r4ss::get_ss3_exe(dir = dir_base)
# r4ss::get_ss3_exe(dir = dir_selvar)
# r4ss::get_ss3_exe(dir = dir_selblk)
# r4ss::get_ss3_exe(dir = dir_selrwalk)

exe <- "ss3"

run(dir_base,     exe = exe, skipfinished = FALSE)
run(dir_selvar,   exe = exe, skipfinished = FALSE)
run(dir_selblk,   exe = exe, skipfinished = FALSE)
run(dir_selrwalk, exe = exe, skipfinished = FALSE)


# =========================================================
# Leer outputs
# =========================================================

rep_base <- SS_output(
  dir = dir_base,
  verbose = FALSE,
  printstats = FALSE
)

rep_selvar <- SS_output(
  dir = dir_selvar,
  verbose = FALSE,
  printstats = FALSE
)

rep_selblk <- SS_output(
  dir = dir_selblk,
  verbose = FALSE,
  printstats = FALSE
)

rep_selrwalk <- SS_output(
  dir = dir_selrwalk,
  verbose = FALSE,
  printstats = FALSE
)


# =========================================================
# Función para extraer selectividad por talla
# =========================================================

extract_selex <- function(rep, model_name) {
  
  rep$sizeselex %>%
    filter(Factor == "Lsel", Sex == 1) %>%
    pivot_longer(
      cols = -c(Factor, Fleet, Yr, Sex, Label),
      names_to = "Length",
      values_to = "Selex"
    ) %>%
    mutate(
      Length = as.numeric(Length),
      Fleet = factor(
        Fleet,
        levels = c(1, 2, 3),
        labels = c("FISHERY", "SURVEY1", "SURVEY2")
      ),
      Model = model_name
    ) %>%
    arrange(Model, Fleet, Yr, Length)
}


# =========================================================
# Selectividad por talla
# =========================================================

sel_base_long  <- extract_selex(rep_base,     "Base")
sel_var_long   <- extract_selex(rep_selvar,   "SelVar")
sel_blk_long   <- extract_selex(rep_selblk,   "SelBlock")
sel_rwalk_long <- extract_selex(rep_selrwalk, "SelrWalk")

sel_all <- bind_rows(
  sel_base_long,
  sel_var_long,
  sel_blk_long,
  sel_rwalk_long
)

years_show <- min(sel_all$Yr, na.rm = TRUE):2000


# =========================================================
# Gráfico selectividad - modelo base
# =========================================================

ggplot(
  sel_base_long %>% filter(Yr %in% years_show),
  aes(x = Length, y = Selex, color = factor(Yr),
      group = interaction(Fleet, Yr))
) +
  geom_line(linewidth = 0.5) +
  facet_wrap(~Fleet) +
  labs(
    title = "Selectivity at length (Base model)",
    x = "Length",
    y = "Selectivity",
    color = "Year"
  ) +
  theme_bw()


# =========================================================
# Gráfico selectividad - selectividad variable
# =========================================================

ggplot(
  sel_var_long %>% filter(Yr %in% years_show),
  aes(x = Length, y = Selex, color = factor(Yr),
      group = interaction(Fleet, Yr))
) +
  geom_line(linewidth = 0.5) +
  facet_wrap(~Fleet) +
  labs(
    title = "Selectivity at length (Logística variable)",
    x = "Length",
    y = "Selectivity",
    color = "Year"
  ) +
  theme_bw()


# =========================================================
# Gráfico selectividad - bloques fijos
# =========================================================

ggplot(
  sel_blk_long %>% filter(Yr %in% years_show),
  aes(x = Length, y = Selex, color = factor(Yr),
      group = interaction(Fleet, Yr))
) +
  geom_line(linewidth = 0.5) +
  facet_wrap(~Fleet) +
  labs(
    title = "Selectivity at length (Logística bloques fijos)",
    x = "Length",
    y = "Selectivity",
    color = "Year"
  ) +
  theme_bw()


# =========================================================
# Gráfico selectividad - random walk
# =========================================================

ggplot(
  sel_rwalk_long %>% filter(Yr %in% years_show),
  aes(x = Length, y = Selex, color = factor(Yr),
      group = interaction(Fleet, Yr))
) +
  geom_line(linewidth = 0.5) +
  facet_wrap(~Fleet) +
  labs(
    title = "Selectivity at length (Random walk model)",
    x = "Length",
    y = "Selectivity",
    color = "Year"
  ) +
  theme_bw()


# =========================================================
# Comparar selectividad en años seleccionados
# =========================================================

years_compare <- c(1971, 1985, 1986, 2000)

ggplot(
  sel_all %>% filter(Yr %in% years_compare),
  aes(x = Length, y = Selex, color = Model,
      group = interaction(Model, Yr))
) +
  geom_line(linewidth = 1) +
  facet_grid(Fleet ~ Yr) +
  labs(
    title = "Comparación de selectividad por talla en años seleccionados",
    x = "Length",
    y = "Selectivity",
    color = "Model"
  ) +
  theme_bw()


# =========================================================
# Extraer series temporales
# =========================================================

extract_ts <- function(rep, model_name) {
  
  rep$timeseries %>%
    filter(Era == "TIME") %>%
    select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
    mutate(Model = model_name)
}

ts_base <- extract_ts(rep_base, "Base")
ts_selvar <- extract_ts(rep_selvar, "SelVar")
ts_selblk <- extract_ts(rep_selblk, "SelBlock")
ts_selrwalk <- extract_ts(rep_selrwalk, "SelrWalk")

ts_all <- bind_rows(
  ts_base,
  ts_selvar,
  ts_selblk,
  ts_selrwalk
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
# Resumen numérico simple
# =========================================================

summary_compare <- ts_all %>%
  group_by(Model) %>%
  summarise(
    mean_Bio_all = mean(Bio_all, na.rm = TRUE),
    mean_SpawnBio = mean(SpawnBio, na.rm = TRUE),
    mean_Recruit = mean(Recruit_0, na.rm = TRUE),
    mean_F = mean(`F:_1`, na.rm = TRUE),
    .groups = "drop"
  )

summary_compare


# =========================================================
# Métricas de ajuste
# =========================================================

get_model_metrics <- function(rep, model_name) {
  
  ll_total <- rep$likelihoods_used["TOTAL", "values"]
  
  ll_components <- rep$likelihoods_used |>
    rownames_to_column("Component") |>
    select(Component, values) |>
    pivot_wider(
      names_from = Component,
      values_from = values
    )
  
  aic_calc <- 2 * rep$N_estimated_parameters + 2 * ll_total
  
  base <- tibble(
    Model = model_name,
    Converged = ifelse(rep$maximum_gradient < 0.001, "OK", "Check"),
    Max_gradient = rep$maximum_gradient,
    Likelihood_total = ll_total,
    N_parameters = rep$N_estimated_parameters,
    AIC = aic_calc
  )
  
  bind_cols(base, ll_components)
}

tab_comp <- bind_rows(
  get_model_metrics(rep_base, "Base"),
  get_model_metrics(rep_selvar, "SelVar"),
  get_model_metrics(rep_selblk, "SelBlock"),
  get_model_metrics(rep_selrwalk, "SelrWalk")
)

tab_comp

tab_comp_wide <- tab_comp %>%
  mutate(across(-Model, as.character)) %>%
  pivot_longer(
    cols = -Model,
    names_to = "Metric",
    values_to = "Value"
  ) %>%
  pivot_wider(
    names_from = Model,
    values_from = Value
  )

tab_comp_wide


# =========================================================
# Talla media observada y ajustada
# =========================================================

calc_mean_length_comp <- function(df, model_name) {
  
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

meanlen_base <- calc_mean_length_comp(rep_base$lendbase, "Base")
meanlen_var <- calc_mean_length_comp(rep_selvar$lendbase, "SelVar")
meanlen_blk <- calc_mean_length_comp(rep_selblk$lendbase, "SelBlock")
meanlen_rwalk <- calc_mean_length_comp(rep_selrwalk$lendbase, "SelrWalk")

obs_mean <- meanlen_base %>%
  transmute(
    Fleet,
    Yr,
    Model = "Observed",
    mean = mean_obs
  )

pred_mean <- bind_rows(
  meanlen_base,
  meanlen_var,
  meanlen_blk,
  meanlen_rwalk
) %>%
  transmute(
    Fleet,
    Yr,
    Model,
    mean = mean_exp
  )

plot_df <- bind_rows(obs_mean, pred_mean) %>%
  mutate(
    Fleet = factor(
      Fleet,
      levels = c(1, 2),
      labels = c("FISHERY", "SURVEY1")
    )
  )

ggplot() +
  geom_point(
    data = plot_df %>% filter(Model == "Observed"),
    aes(x = Yr, y = mean),
    size = 2,
    color = "black"
  ) +
  geom_line(
    data = plot_df %>% filter(Model != "Observed"),
    aes(x = Yr, y = mean, color = Model),
    linewidth = 1
  ) +
  facet_wrap(~Fleet, scales = "free_y") +
  labs(
    x = "Year",
    y = "Mean length",
    title = "Observed mean length versus fitted mean length",
    color = "Model"
  ) +
  theme_bw()


# =========================================================
# Interpretación sugerida
# =========================================================
#
# Revisar:
#
# - si el modelo converge;
# - si los cambios en selectividad son razonables;
# - si la biomasa, el reclutamiento y F cambian de forma coherente;
# - si los bloques generan saltos demasiado abruptos;
# - si el random walk produce una trayectoria más estable;
# - si las tallas medias ajustadas siguen razonablemente las observaciones.
#
# Una estructura temporal más flexible no implica necesariamente un mejor modelo.
# El modelo puede converger numéricamente, pero generar resultados biológicamente
# poco plausibles si los cambios de selectividad no están respaldados por los datos.
# =========================================================