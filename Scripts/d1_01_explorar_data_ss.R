# =========================================================
# Práctica 1 — Explorar el archivo data.ss con r4ss
# =========================================================

# Objetivo:
# Explorar la estructura del archivo data.ss del modelo de ejemplo "Simple"
# usando r4ss, identificar sus componentes principales, graficar los datos
# observados y exportar algunas tablas para su revisión o edición externa.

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

model <- "gamba"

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
dir_create(here("Ejercicios", "dia_1", "outputs", model, "data"))
dir_create(here("Ejercicios", "dia_1", "outputs", model, "figs"))

# =========================================================
# 3. Leer y explorar data.ss
# =========================================================

dat <- SS_readdat(
  file = file.path(model_dir, "data.ss"),
  verbose = FALSE)

# Revisar qué contiene el objeto
names(dat)

# Nota:
# No todos los modelos SS3 contienen exactamente los mismos componentes.
# Esto depende de la configuración del modelo:
# número de sexos, composiciones por talla o edad, índices, descartes, etc.

# =========================================================
# 4. Dimensiones generales del modelo
# =========================================================

dat$styr
dat$endyr
dat$nseas
dat$Nsexes
dat$Nages
dat$N_areas
dat$Nfleets

# =========================================================
# 5. Información general de flotas y campañas
# =========================================================

fleetinfo_tbl <- dat$fleetinfo %>%
  mutate(fleet = row_number()) %>%
  dplyr::select(fleet, type, surveytiming, area, units, need_catch_mult, fleetname)

fleetinfo_tbl

# =========================================================
# 6. Explorar los principales datos observados
# =========================================================

# ---------------------------------------------------------
# 6.1 Capturas
# ---------------------------------------------------------

head(dat$catch)
tail(dat$catch)

catch_tbl <- dat$catch %>%
  filter(year >= dat$styr) %>%
  left_join(
    fleetinfo_tbl %>% select(fleet, fleetname),
    by = "fleet"
  )

catch_tbl

p_catch <- catch_tbl %>%
  ggplot(aes(x = year, y = catch, fill = fleetname)) +
  geom_col() +
  theme_bw() +
  labs(
    x = "Year",
    y = "Catch",
    title = "Catch by fleet",
    fill = "Fleet"
  )

p_catch

ggsave(
  filename = here("Ejercicios", "dia_1", "outputs", model, "figs", "catch_by_fleet.png"),
  plot = p_catch,
  width = 8,
  height = 5,
  dpi = 300
)

# ---------------------------------------------------------
# 6.2 Índices de abundancia
# ---------------------------------------------------------

dat$CPUEinfo
head(dat$CPUE)

cpue_tbl <- dat$CPUE %>%
  left_join(
    fleetinfo_tbl %>% select(fleet, fleetname),
    by = c("index" = "fleet")
  )

cpue_tbl

p_index <- cpue_tbl %>%
  ggplot(aes(x = year, y = obs)) +
  geom_point() +
  geom_line() +
  facet_wrap(~ fleetname, scales = "free_y") +
  labs(
    x = "Year",
    y = "Index",
    title = "CPUE indices"
  ) +
  theme_bw()

p_index

ggsave(
  filename = here("Ejercicios", "dia_1", "outputs", model, "figs", "abundance_indices.png"),
  plot = p_index,
  width = 8,
  height = 5,
  dpi = 300
)

# ---------------------------------------------------------
# 6.3 Bins de talla observada
# ---------------------------------------------------------

dat$lbin_vector

# ---------------------------------------------------------
# 6.4 Composición por tallas
# ---------------------------------------------------------

dim(dat$lencomp)
head(dat$lencomp[, 1:10])

# En este modelo de dos sexos:
# f26, f28, ... corresponden a hembras
# m26, m28, ... corresponden a machos

len_cols <- names(dat$lencomp)[grepl("^[fm][0-9]+$", names(dat$lencomp))]
len_cols

len_long <- dat$lencomp %>%
  left_join(
    fleetinfo_tbl %>% select(fleet, fleetname),
    by = "fleet"
  ) %>%
  pivot_longer(
    cols = all_of(len_cols),
    names_to = "sex_bin",
    values_to = "n"
  ) %>%
  mutate(
    sex = ifelse(grepl("^f", sex_bin), "Female", "Male"),
    length_bin = as.numeric(sub("^[fm]", "", sex_bin))
  )

head(len_long)

# ---------------------------------------------------------
# 6.5 Proporciones por año, flota y sexo
# ---------------------------------------------------------

len_plot_dat <- len_long %>%
  group_by(year, fleetname, sex) %>%
  mutate(prop = n / sum(n, na.rm = TRUE)) %>%
  ungroup()

# =========================================================
# 7. Funciones de gráficos para composición de tallas
# =========================================================

# ---------------------------------------------------------
# 7.1 Bubble plot por flota, facet por sexo
# ---------------------------------------------------------

plot_lencomp_bubble_fleet <- function(data, fleet_name) {
  data %>%
    filter(fleetname == fleet_name) %>%
    ggplot(aes(x = length_bin, y = year, size = prop, color = sex)) +
    geom_point(alpha = 0.7) +
    facet_wrap(~ sex) +
    labs(
      x = "Length bin",
      y = "Year",
      size = "Proportion",
      color = "Sex",
      title = paste("Length composition -", fleet_name)
    ) +
    theme_bw()
}

# Graficar flotas específicas
plot_lencomp_bubble_fleet(len_plot_dat, "FISHERY")
# plot_lencomp_bubble_fleet(len_plot_dat, "CPUE")

# Guardar bubble plots para todas las flotas
fleet_names <- unique(len_plot_dat$fleetname)

for (f in fleet_names) {
  p_bubble <- plot_lencomp_bubble_fleet(len_plot_dat, f)
  
  ggsave(
    filename = here(
      "Ejercicios", "dia_1", "outputs", model, "figs",
      paste0("bubble_lencomp_", f, ".png")
    ),
    plot = p_bubble,
    width = 8,
    height = 5,
    dpi = 300
  )
}

# ---------------------------------------------------------
# 7.2 Talla media observada por año
# ---------------------------------------------------------

mean_length <- len_long %>%
  group_by(year, fleetname, sex) %>%
  summarise(
    mean_length = weighted.mean(length_bin, n, na.rm = TRUE),
    sd_length = sqrt(
      weighted.mean(
        (length_bin - weighted.mean(length_bin, n, na.rm = TRUE))^2,
        n,
        na.rm = TRUE
      )
    ),
    .groups = "drop"
  )

mean_length

p_mean_len <- mean_length %>%
  ggplot(aes(x = year, y = mean_length, color = sex)) +
  geom_line() +
  geom_point() +
  geom_errorbar(
    aes(
      ymin = mean_length - sd_length,
      ymax = mean_length + sd_length
    ),
    width = 0.2
  ) +
  facet_wrap(~ fleetname, scales = "free_y") +
  labs(
    x = "Year",
    y = "Mean length",
    color = "Sex",
    title = "Mean observed length by fleet and sex"
  ) +
  theme_bw()

p_mean_len

ggsave(
  filename = here("Ejercicios", "dia_1", "outputs", model, "figs", "mean_length_by_year.png"),
  plot = p_mean_len,
  width = 8,
  height = 5,
  dpi = 300
)

# ---------------------------------------------------------
# 7.3 Composición de tallas por año y flota
# ---------------------------------------------------------

plot_lencomp_fleet <- function(data, fleet_name, ncol = 4) {
  data %>%
    filter(fleetname == fleet_name) %>%
    ggplot(aes(x = length_bin, y = prop, color = sex, group = sex)) +
    geom_line(linewidth = 0.7) +
    geom_point(size = 0.8) +
    facet_wrap(~ year, ncol = ncol) +
    labs(
      x = "Length bin",
      y = "Proportion",
      color = "Sex",
      title = paste("Length composition by year -", fleet_name)
    ) +
    theme_bw() +
    theme(
      legend.position = "top",
      strip.background = element_rect(fill = "grey90"),
      strip.text = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
}

plot_lencomp_fleet(len_plot_dat, "FISHERY")
# plot_lencomp_fleet(len_plot_dat, "SURVEY1")

# Guardar gráficos por flota
for (f in fleet_names) {
  p_fleet <- plot_lencomp_fleet(len_plot_dat, f)
  
  ggsave(
    filename = here(
      "Ejercicios", "dia_1", "outputs", model, "figs",
      paste0("lencomp_by_year_", f, ".png")
    ),
    plot = p_fleet,
    width = 10,
    height = 6,
    dpi = 300
  )
}

# =========================================================
# 8. Exportar tablas y volver a escribir data.ss
# =========================================================

# ---------------------------------------------------------
# 8.1 Exportar tablas a CSV
# ---------------------------------------------------------

write_csv(
  dat$catch,
  here("Ejercicios", "dia_1", "outputs", model, "data", "catch_data.csv"))

write_csv(
  dat$CPUE,
  here("Ejercicios", "dia_1", "outputs", model, "data", "index_data.csv"))

write_csv(
  dat$lencomp,
  here("Ejercicios", "dia_1", "outputs", model, "data", "lencomp_data.csv"))

# Exportar agecomp solo si existe
if ("agecomp" %in% names(dat) && !is.null(dat$agecomp)) {
  write_csv(
    dat$agecomp,
    here("Ejercicios", "dia_1", "outputs", model, "data", "agecomp_data.csv"))
}

knitr::spin(here("Scripts","dia1_practica_01_explorar_data_ss.R"))
# ---------------------------------------------------------
# 8.2 Leer datos modificados desde CSV
# ---------------------------------------------------------

# # Supongamos que editamos externamente lencomp_data.csv
# lencomp_edit <- read_csv(
#   here("Ejercicios", "dia_1", "outputs", model, "data", "lencomp_data.csv"),
#   show_col_types = FALSE
# )
# 
# lencomp_edit

# ---------------------------------------------------------
# 8.3 Reemplazar un componente del objeto dat
# ---------------------------------------------------------
# 
# dat_mod <- dat
# dat_mod$lencomp <- as.data.frame(lencomp_edit)
# 
# # ---------------------------------------------------------
# # 8.4 Escribir un nuevo data.ss
# # ---------------------------------------------------------
# 
# SS_writedat(
#   datlist = dat_mod,
#   outfile = file.path(model_dir, "data_modified.ss"),
#   overwrite = TRUE,
#   verbose = FALSE
# )
# 
# # Comprobar que el archivo fue creado
# dir(model_dir)

# =========================================================
# 9. Comentarios finales
# =========================================================

# En esta práctica exploramos la estructura del archivo data.ss leído con r4ss,
# identificando sus componentes principales:
# - dimensiones generales del modelo
# - información de flotas
# - capturas observadas
# - índices de abundancia
# - composiciones de talla
#
# Además, vimos cómo exportar tablas a CSV, volver a leerlas en R
# y generar una nueva versión del archivo de datos.
#
# En la siguiente práctica se puede aplicar una lógica similar al archivo
# control.ss, donde se definen muchos de los supuestos biológicos
# y de modelación del stock.