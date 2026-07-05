# =========================================================
# PRACTICA DE SENSIBILIDAD - MORTALIDAD NATURAL (SS3)
# =========================================================
#
# ANTES DE EJECUTAR ESTE SCRIPT:
#
# 1. Crear la estructura de carpetas:
#    Ejercicios/dia_2/base/Simple
#    Ejercicios/dia_2/escenarios/Simple_Lorenzen
#    Ejercicios/dia_2/escenarios/Simple_AgeSpecific
#
# 2. Copiar el modelo "Simple" en:
#    - base/Simple
#    - escenarios/Simple_Lorenzen
#    - escenarios/Simple_AgeSpecific
#
# 3. Modificar manualmente los archivos control.ss:
#
#    ➤ Escenario Lorenzen:
#       - Cambiar natM_type = 2
#       - Definir Lorenzen_refage (ej. 5)
#
#    ➤ Escenario Age-specific:
#       - Cambiar natM_type = 3
#       - Definir vector de M por edad (0–40)
#       - Incluir dos filas: hembras y machos
#       - Comentar parámetros NatM en #_growth_parms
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

# =========================================================
# Definir directorios
# =========================================================

model <- "Simple"

dir_model <- here("model_examples", model)

dir_work <- here("Ejercicios", "dia_2")

dir_base_root <- file.path(dir_work, "base")
dir_scenarios <- file.path(dir_work, "escenarios")

dir_base <- file.path(dir_base_root, model)

dir_lorenzen <- file.path(dir_scenarios, "Simple_Lorenzen")
dir_agespec  <- file.path(dir_scenarios, "Simple_AgeSpecific")

# =========================================================
# Crear estructura de carpetas
# =========================================================

dir_create(dir_base_root, recurse = TRUE)
dir_create(dir_scenarios, recurse = TRUE)
dir_create(dir_lorenzen, recurse = TRUE)
dir_create(dir_agespec, recurse = TRUE)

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

ctl$natM_type
ctl$MG_parms["NatM_p_1_Fem_GP_1", ]
ctl$MG_parms["NatM_p_1_Mal_GP_1", ]

# =========================================================
# Copiar escenarios
# =========================================================

if (length(dir_ls(dir_lorenzen, recurse = FALSE)) == 0) {
  file_copy(
    path = dir_ls(dir_base, type = "file"),
    new_path = file.path(
      dir_lorenzen,
      path_file(dir_ls(dir_base, type = "file"))
    ),
    overwrite = TRUE
  )
}

if (length(dir_ls(dir_agespec, recurse = FALSE)) == 0) {
  file_copy(
    path = dir_ls(dir_base, type = "file"),
    new_path = file.path(
      dir_agespec,
      path_file(dir_ls(dir_base, type = "file"))
    ),
    overwrite = TRUE
  )
}

# =========================================================
# Leer escenarios
# =========================================================

dat_lor <- SS_readdat(
  file = file.path(dir_lorenzen, "data.ss"),
  verbose = FALSE
)

ctl_lor <- SS_readctl(
  file = file.path(dir_lorenzen, "control.ss"),
  use_datlist = TRUE,
  datlist = dat_lor,
  verbose = FALSE
)

dat_age <- SS_readdat(
  file = file.path(dir_agespec, "data.ss"),
  verbose = FALSE
)

ctl_age <- SS_readctl(
  file = file.path(dir_agespec, "control.ss"),
  use_datlist = TRUE,
  datlist = dat_age,
  verbose = FALSE
)

ctl_lor$natM_type
ctl_lor$Lorenzen_refage

ctl_age$natM_type
ctl_age$natM

# =========================================================
# Ejecutar modelos
# =========================================================

# r4ss::get_ss3_exe(dir = dir_base)
# r4ss::get_ss3_exe(dir = dir_lorenzen)
# r4ss::get_ss3_exe(dir = dir_agespec)

exe <- "ss3"

run(dir_base, exe = exe, skipfinished = FALSE)
run(dir_lorenzen, exe = exe, skipfinished = FALSE)
run(dir_agespec, exe = exe, skipfinished = FALSE)

# =========================================================
# Leer outputs
# =========================================================

rep_base <- SS_output(dir = dir_base, verbose = FALSE)
rep_lor  <- SS_output(dir = dir_lorenzen, verbose = FALSE)
rep_age  <- SS_output(dir = dir_agespec, verbose = FALSE)

# =========================================================
# M-at-age
# =========================================================

M_base <- rep_base$M_at_age %>%
  pivot_longer(cols = matches("^[0-9]+$"),
               names_to = "Age", values_to = "M") %>%
  mutate(Age = as.numeric(Age), Model = "Constante")

M_lor <- rep_lor$M_at_age %>%
  pivot_longer(cols = matches("^[0-9]+$"),
               names_to = "Age", values_to = "M") %>%
  mutate(Age = as.numeric(Age), Model = "Lorenzen")

M_age <- rep_age$M_at_age %>%
  pivot_longer(cols = matches("^[0-9]+$"),
               names_to = "Age", values_to = "M") %>%
  mutate(Age = as.numeric(Age), Model = "Age-specific")

M_all <- bind_rows(M_base, M_lor, M_age)

M_plot <- M_all %>% filter(!is.na(M))

ggplot(M_plot %>% filter(Yr == 1980),
       aes(x = Age, y = M, color = Model)) +
  geom_line(linewidth = 1.3) +
  theme_minimal() +
  labs(title = "Mortalidad natural por edad",
       x = "Edad", y = "M")

# =========================================================
# Series temporales
# =========================================================

ts_base <- rep_base$timeseries %>%
  filter(Era == "TIME") %>%
  select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
  mutate(Model = "Constante")

ts_lor <- rep_lor$timeseries %>%
  filter(Era == "TIME") %>%
  select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
  mutate(Model = "Lorenzen")

ts_age <- rep_age$timeseries %>%
  filter(Era == "TIME") %>%
  select(Yr, Bio_all, SpawnBio, Recruit_0, `F:_1`) %>%
  mutate(Model = "Age-specific")

ts_all <- bind_rows(ts_base, ts_lor, ts_age)

ggplot(ts_all, aes(x = Yr, y = SpawnBio, color = Model)) +
  geom_line(linewidth = 1.2) +
  theme_minimal()

ggplot(ts_all, aes(x = Yr, y = Recruit_0, color = Model)) +
  geom_line(linewidth = 1.2) +
  theme_minimal()

ggplot(ts_all, aes(x = Yr, y = `F:_1`, color = Model)) +
  geom_line(linewidth = 1.2) +
  theme_minimal()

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