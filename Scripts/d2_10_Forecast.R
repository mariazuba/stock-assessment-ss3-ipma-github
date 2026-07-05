# =========================================================
# PRACTICA DE FORECAST - PROYECCIONES (SS3)
# =========================================================
#
# OBJETIVO:
# Entender cómo el archivo forecast.ss afecta las proyecciones
# del modelo Stock Synthesis.
#
# En particular, se comparan escenarios que modifican:
# - mortalidad por pesca en forecast;
# - capturas proyectadas;
# - biomasa desovante proyectada;
# - reclutamiento proyectado;
# - riesgo biológico respecto a Blim.
#
# =========================================================
#
# ANTES DE EJECUTAR ESTE SCRIPT:
#
# 1. Tener disponible el modelo "Simple" en:
#
#    model_examples/Simple
#
# 2. El script creará automáticamente:
#
#    Ejercicios/dia_4/base/Simple
#    Ejercicios/dia_4/escenarios/Simple_Flow
#    Ejercicios/dia_4/escenarios/Simple_Fhigh
#    Ejercicios/dia_4/escenarios/Simple_Fspr
#    Ejercicios/dia_4/escenarios/Simple_Fmsy
#    Ejercicios/dia_4/escenarios/Simple_HCR
#    Ejercicios/dia_4/escenarios/Simple_Fsq_lastyear
#
# 3. Se modificará starter.ss para usar:
#
#    max yr for sdreport outputs = -2
#
#    Esto permite calcular incertidumbre hasta:
#
#    endyr + Nforecastyrs
#
# 4. Se modificarán los archivos forecast.ss para crear:
#
#    - Base
#    - F low
#    - F high
#    - F SPR
#    - F MSY
#    - HCR
#    - F sq último año
#
# =========================================================


# =========================================================
# Cargar librerías
# =========================================================

library(here)
library(r4ss)
library(dplyr)
library(ggplot2)
library(fs)
library(tidyr)
library(tibble)
library(kableExtra)


# =========================================================
# Definir directorios
# =========================================================

model <- "Simple"

dir_model <- here("model_examples", model)

dir_work <- here("Ejercicios", "dia_4")

dir_base_root <- file.path(dir_work, "base")
dir_scenarios <- file.path(dir_work, "escenarios")

dir_base <- file.path(dir_base_root, model)

dir_flow  <- file.path(dir_scenarios, "Simple_Flow")
dir_fhigh <- file.path(dir_scenarios, "Simple_Fhigh")
dir_fspr  <- file.path(dir_scenarios, "Simple_Fspr")
dir_fmsy  <- file.path(dir_scenarios, "Simple_Fmsy")
dir_hcr   <- file.path(dir_scenarios, "Simple_HCR")
dir_fsq   <- file.path(dir_scenarios, "Simple_Fsq_lastyear")


# =========================================================
# Crear estructura de carpetas
# =========================================================

dir_create(dir_base_root, recurse = TRUE)
dir_create(dir_scenarios, recurse = TRUE)

dir_create(dir_flow, recurse = TRUE)
dir_create(dir_fhigh, recurse = TRUE)
dir_create(dir_fspr, recurse = TRUE)
dir_create(dir_fmsy, recurse = TRUE)
dir_create(dir_hcr, recurse = TRUE)
dir_create(dir_fsq, recurse = TRUE)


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
# Modificar starter.ss del modelo base
# =========================================================
#
# Para calcular SD hasta el final del forecast:
# -2 = endyr + Nforecastyrs

starter_base <- SS_readstarter(
  file = file.path(dir_base, "starter.ss"),
  verbose = FALSE
)

starter_base$maxyr_sdreport

starter_base$maxyr_sdreport <- -2

SS_writestarter(
  mylist = starter_base,
  dir = dir_base,
  overwrite = TRUE
)

SS_readstarter(
  file = file.path(dir_base, "starter.ss"),
  verbose = FALSE
)$maxyr_sdreport


# =========================================================
# Función auxiliar para copiar escenarios
# =========================================================

copiar_escenario <- function(dir_base, dir_escenario) {
  
  if (length(dir_ls(dir_escenario, recurse = FALSE)) == 0) {
    
    files_base <- dir_ls(dir_base, type = "file")
    
    file_copy(
      path = files_base,
      new_path = file.path(dir_escenario, path_file(files_base)),
      overwrite = TRUE
    )
  }
}


# =========================================================
# Copiar escenarios desde el modelo base
# =========================================================

copiar_escenario(dir_base, dir_flow)
copiar_escenario(dir_base, dir_fhigh)
copiar_escenario(dir_base, dir_fspr)
copiar_escenario(dir_base, dir_fmsy)
copiar_escenario(dir_base, dir_hcr)
copiar_escenario(dir_base, dir_fsq)


# =========================================================
# Leer forecast.ss base
# =========================================================

fc_base <- SS_readforecast(
  file = file.path(dir_base, "forecast.ss"),
  verbose = FALSE
)

names(fc_base)

fc_base$Forecast
fc_base$F_scalar
fc_base$Nforecastyrs


# =========================================================
# Crear escenario F low
# =========================================================
#
# Forecast = 5 usa F_scalar definido por el usuario.

fc_flow <- fc_base

fc_flow$Forecast <- 5
fc_flow$F_scalar <- 0.5


# =========================================================
# Crear escenario F high
# =========================================================

fc_fhigh <- fc_base

fc_fhigh$Forecast <- 5
fc_fhigh$F_scalar <- 1.5


# =========================================================
# Crear escenario F SPR
# =========================================================
#
# Forecast = 1 usa la F asociada al punto SPR.

fc_fspr <- fc_base

fc_fspr$Forecast <- 1


# =========================================================
# Crear escenario F MSY
# =========================================================
#
# Forecast = 2 usa la F asociada al MSY.

fc_fmsy <- fc_base

fc_fmsy$Forecast <- 2


# =========================================================
# Crear escenario HCR
# =========================================================
#
# Forecast = 3 usa una regla de control.
#
# La regla reduce F cuando la biomasa cae por debajo de
# un umbral definido por la regla.

fc_hcr <- fc_base

fc_hcr$Forecast <- 3

fc_hcr$ControlRuleMethod <- 2
fc_hcr$ControlRuleInflection <- 0.4
fc_hcr$ControlRuleCutoff <- 0.1
fc_hcr$ControlRuleBuffer <- 0.75

# HCR_anchor:
# 2 = SSB unfished benchmark
# 3 = BMSY

fc_hcr$HCR_anchor <- 2


# =========================================================
# Escribir forecast.ss en escenarios
# =========================================================

SS_writeforecast(
  mylist = fc_flow,
  dir = dir_flow,
  file = "forecast.ss",
  overwrite = TRUE
)

SS_writeforecast(
  mylist = fc_fhigh,
  dir = dir_fhigh,
  file = "forecast.ss",
  overwrite = TRUE
)

SS_writeforecast(
  mylist = fc_fspr,
  dir = dir_fspr,
  file = "forecast.ss",
  overwrite = TRUE
)

SS_writeforecast(
  mylist = fc_fmsy,
  dir = dir_fmsy,
  file = "forecast.ss",
  overwrite = TRUE
)

SS_writeforecast(
  mylist = fc_hcr,
  dir = dir_hcr,
  file = "forecast.ss",
  overwrite = TRUE
)


# =========================================================
# Ejecutar modelo base
# =========================================================
#
# Si no tienes el ejecutable SS3 en las carpetas, puedes usar:
#
# r4ss::get_ss3_exe(dir = dir_base)
# r4ss::get_ss3_exe(dir = dir_flow)
# r4ss::get_ss3_exe(dir = dir_fhigh)
# r4ss::get_ss3_exe(dir = dir_fspr)
# r4ss::get_ss3_exe(dir = dir_fmsy)
# r4ss::get_ss3_exe(dir = dir_hcr)
# r4ss::get_ss3_exe(dir = dir_fsq)

exe <- "ss3"

run(dir_base, exe = exe, skipfinished = FALSE)


# =========================================================
# Leer output base
# =========================================================

rep_base <- SS_output(
  dir = dir_base,
  forecast = TRUE,
  verbose = FALSE,
  printstats = FALSE
)


# =========================================================
# Crear escenario F sq último año
# =========================================================
#
# Este escenario usa directamente una F fija en el bloque
# ForeCatch del forecast.ss.
#
# InputBasis = 99 indica que se introducen valores de F.

fc_fsq <- SS_readforecast(
  file = file.path(dir_fsq, "forecast.ss"),
  verbose = FALSE)

Nfor <- fc_fsq$Nforecastyrs
endyr <- rep_base$endyr

# Extraer F del último año histórico.
# En el modelo Simple usamos la F anual de la flota 1.

F_last <- rep_base$timeseries %>%
  filter(Yr == endyr) %>%
  pull(`F:_1`)

F_last


# =========================================================
# Crear bloque ForeCatch con F constante
# =========================================================

fore_dat <- tibble(
  Year  = (endyr + 1):(endyr + Nfor),
  Seas  = 1,
  Fleet = 1,
  F     = F_last
)

fore_dat


# =========================================================
# Escribir forecast.ss del escenario F sq último año
# =========================================================

fc_fsq$InputBasis <- 99
fc_fsq$ForeCatch <- fore_dat

SS_writeforecast(
  mylist = fc_fsq,
  dir = dir_fsq,
  file = "forecast.ss",
  overwrite = TRUE,
  verbose = FALSE
)


# =========================================================
# Ejecutar escenarios
# =========================================================

run(dir_flow,  exe = exe, skipfinished = FALSE)
run(dir_fhigh, exe = exe, skipfinished = FALSE)
run(dir_fspr,  exe = exe, skipfinished = FALSE)
run(dir_fmsy,  exe = exe, skipfinished = FALSE)
run(dir_hcr,   exe = exe, skipfinished = FALSE)
run(dir_fsq,   exe = exe, skipfinished = FALSE)


# =========================================================
# Leer outputs
# =========================================================

rep_flow <- SS_output(
  dir = dir_flow,
  forecast = TRUE,
  verbose = FALSE,
  printstats = FALSE
)

rep_fhigh <- SS_output(
  dir = dir_fhigh,
  forecast = TRUE,
  verbose = FALSE,
  printstats = FALSE
)

rep_fspr <- SS_output(
  dir = dir_fspr,
  forecast = TRUE,
  verbose = FALSE,
  printstats = FALSE
)

rep_fmsy <- SS_output(
  dir = dir_fmsy,
  forecast = TRUE,
  verbose = FALSE,
  printstats = FALSE
)

rep_hcr <- SS_output(
  dir = dir_hcr,
  forecast = TRUE,
  verbose = FALSE,
  printstats = FALSE
)

rep_fsq <- SS_output(
  dir = dir_fsq,
  forecast = TRUE,
  verbose = FALSE,
  printstats = FALSE
)


# =========================================================
# Función para extraer series temporales
# =========================================================

get_ts <- function(rep, name) {
  
  rep$timeseries %>%
    filter(Era %in% c("TIME", "FORE")) %>%
    select(
      Yr,
      Era,
      Bio_all,
      SpawnBio,
      Recruit_0,
      `F:_1`
    ) %>%
    mutate(Model = name)
}


# =========================================================
# Series temporales
# =========================================================

ts_base <- get_ts(rep_base, "Base")
ts_flow <- get_ts(rep_flow, "F low")
ts_fhigh <- get_ts(rep_fhigh, "F high")
ts_fspr <- get_ts(rep_fspr, "F SPR")
ts_fmsy <- get_ts(rep_fmsy, "F MSY")
ts_hcr <- get_ts(rep_hcr, "HCR")
ts_fsq <- get_ts(rep_fsq, "F sq último año")

ts_all <- bind_rows(
  ts_base,
  ts_flow,
  ts_fhigh,
  ts_fspr,
  ts_fmsy,
  ts_hcr,
  ts_fsq
) %>%
  mutate(
    Model = factor(
      Model,
      levels = c(
        "F low",
        "Base",
        "F SPR",
        "F MSY",
        "HCR",
        "F sq último año",
        "F high"
      )
    )
  )


# =========================================================
# Puntos de referencia biológicos
# =========================================================

ref_points <- rep_base$derived_quants %>%
  select(Label, Value)

SSB_unfished <- ref_points %>%
  filter(Label == "SSB_unfished") %>%
  pull(Value)

SSB_Btgt <- ref_points %>%
  filter(Label == "SSB_Btgt") %>%
  pull(Value)

F_Btgt <- ref_points %>%
  filter(Label == "annF_Btgt") %>%
  pull(Value)

SSB_SPR <- ref_points %>%
  filter(Label == "SSB_SPR") %>%
  pull(Value)

F_SPR <- ref_points %>%
  filter(Label == "annF_SPR") %>%
  pull(Value)

SSB_MSY <- ref_points %>%
  filter(Label == "SSB_MSY") %>%
  pull(Value)

F_MSY <- ref_points %>%
  filter(Label == "annF_MSY") %>%
  pull(Value)

# Blim de ejemplo

Blim <- 0.2 * SSB_unfished

Blim


# =========================================================
# Biomasa desovante proyectada
# =========================================================

ggplot(
  ts_all,
  aes(
    x = Yr,
    y = SpawnBio,
    color = Model,
    linetype = Model
  )
) +
  geom_line(linewidth = 1.2) +
  geom_vline(
    xintercept = rep_base$endyr,
    linetype = 2
  ) +
  geom_hline(
    yintercept = Blim,
    linetype = 2,
    color = "red"
  ) +
  geom_hline(
    yintercept = SSB_SPR,
    linetype = 3,
    color = "orange"
  ) +
  geom_hline(
    yintercept = SSB_Btgt,
    linetype = 3,
    color = "blue"
  ) +
  geom_hline(
    yintercept = SSB_MSY,
    linetype = 3,
    color = "darkgreen"
  ) +
  annotate(
    "text",
    x = min(ts_all$Yr),
    y = Blim,
    label = "Blim",
    hjust = 0,
    vjust = -0.5,
    color = "red",
    size = 4
  ) +
  annotate(
    "text",
    x = min(ts_all$Yr),
    y = SSB_SPR,
    label = "BSPR",
    hjust = 0,
    vjust = -0.5,
    color = "orange",
    size = 4
  ) +
  annotate(
    "text",
    x = min(ts_all$Yr),
    y = SSB_Btgt,
    label = "Btarget",
    hjust = 0,
    vjust = -0.5,
    color = "blue",
    size = 4
  ) +
  annotate(
    "text",
    x = min(ts_all$Yr),
    y = SSB_MSY,
    label = "BMSY",
    hjust = 0,
    vjust = -0.5,
    color = "darkgreen",
    size = 4
  ) +
  theme_minimal() +
  labs(
    title = "Biomasa desovante proyectada",
    subtitle = "Línea vertical = inicio del forecast",
    x = "Año",
    y = "SSB"
  )


# =========================================================
# Reclutamiento proyectado
# =========================================================

ggplot(
  ts_all,
  aes(
    x = Yr,
    y = Recruit_0,
    color = Model,
    linetype = Model
  )
) +
  geom_line(linewidth = 1.2) +
  geom_vline(
    xintercept = rep_base$endyr,
    linetype = 2
  ) +
  theme_minimal() +
  labs(
    title = "Reclutamiento proyectado",
    subtitle = "Edad 0 proyectada bajo distintos supuestos",
    x = "Año",
    y = "Recruit_0"
  )


# =========================================================
# Mortalidad por pesca
# =========================================================

Fsq_last <- ts_all %>%
  filter(
    Model == "Base",
    Yr == rep_base$endyr
  ) %>%
  pull(`F:_1`)

ggplot(
  ts_all,
  aes(
    x = Yr,
    y = `F:_1`,
    color = Model,
    linetype = Model
  )
) +
  geom_line(linewidth = 1.2) +
  geom_vline(
    xintercept = rep_base$endyr,
    linetype = 2
  ) +
  geom_hline(
    yintercept = Fsq_last,
    linetype = 2,
    color = "black"
  ) +
  geom_hline(
    yintercept = F_SPR,
    linetype = 3,
    color = "orange"
  ) +
  geom_hline(
    yintercept = F_Btgt,
    linetype = 3,
    color = "blue"
  ) +
  geom_hline(
    yintercept = F_MSY,
    linetype = 3,
    color = "darkgreen"
  ) +
  annotate(
    "text",
    x = min(ts_all$Yr),
    y = Fsq_last,
    label = "Fsq último año",
    hjust = 0,
    vjust = -0.5,
    color = "black",
    size = 4
  ) +
  annotate(
    "text",
    x = min(ts_all$Yr),
    y = F_SPR,
    label = "FSPR",
    hjust = 0,
    vjust = -0.5,
    color = "orange",
    size = 4
  ) +
  annotate(
    "text",
    x = min(ts_all$Yr),
    y = F_Btgt,
    label = "Ftarget",
    hjust = 0,
    vjust = -0.5,
    color = "blue",
    size = 4
  ) +
  annotate(
    "text",
    x = min(ts_all$Yr),
    y = F_MSY,
    label = "FMSY",
    hjust = 0,
    vjust = -0.5,
    color = "darkgreen",
    size = 4
  ) +
  theme_minimal() +
  labs(
    title = "Mortalidad por pesca",
    subtitle = "Comparación de F aplicada en forecast",
    x = "Año",
    y = "F"
  )


# =========================================================
# Capturas proyectadas
# =========================================================

get_catch <- function(rep, name) {
  
  rep$timeseries %>%
    select(
      Yr,
      Era,
      starts_with("dead(B)")
    ) %>%
    mutate(Model = name)
}

catch_base <- get_catch(rep_base, "Base")
catch_flow <- get_catch(rep_flow, "F low")
catch_fhigh <- get_catch(rep_fhigh, "F high")
catch_fspr <- get_catch(rep_fspr, "F SPR")
catch_fmsy <- get_catch(rep_fmsy, "F MSY")
catch_hcr <- get_catch(rep_hcr, "HCR")
catch_fsq <- get_catch(rep_fsq, "F sq último año")

catch_all <- bind_rows(
  catch_base,
  catch_flow,
  catch_fhigh,
  catch_fspr,
  catch_fmsy,
  catch_hcr,
  catch_fsq
)

catch_plot <- catch_all %>%
  pivot_longer(
    cols = starts_with("dead(B)"),
    names_to = "Fleet",
    values_to = "Catch"
  ) %>%
  filter(!is.na(Catch))

ggplot(
  catch_plot,
  aes(
    x = Yr,
    y = Catch,
    color = Model,
    linetype = Model
  )
) +
  geom_line(linewidth = 1.1) +
  geom_vline(
    xintercept = rep_base$endyr,
    linetype = 2
  ) +
  facet_wrap(
    ~ Fleet,
    scales = "free_y"
  ) +
  theme_minimal() +
  labs(
    title = "Capturas proyectadas",
    subtitle = "Línea vertical = inicio del forecast",
    x = "Año",
    y = "Captura"
  )


# =========================================================
# Comparación conjunta
# =========================================================

ts_long <- ts_all %>%
  pivot_longer(
    cols = c(
      Bio_all,
      SpawnBio,
      Recruit_0,
      `F:_1`
    ),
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

ggplot(
  ts_long,
  aes(
    x = Yr,
    y = Value,
    color = Model
  )
) +
  geom_line(linewidth = 1.1) +
  geom_vline(
    xintercept = rep_base$endyr,
    linetype = 2
  ) +
  facet_wrap(
    ~ Indicator,
    scales = "free_y",
    ncol = 2
  ) +
  theme_minimal() +
  labs(
    title = "Comparación de resultados principales",
    subtitle = "Línea vertical = inicio del forecast",
    x = "Año",
    y = NULL
  )


# =========================================================
# Resumen promedio del periodo de forecast
# =========================================================

summary_forecast <- ts_all %>%
  filter(Era == "FORE") %>%
  group_by(Model) %>%
  summarise(
    Bio_all = mean(Bio_all, na.rm = TRUE),
    SpawnBio = mean(SpawnBio, na.rm = TRUE),
    Recruit = mean(Recruit_0, na.rm = TRUE),
    F = mean(`F:_1`, na.rm = TRUE),
    .groups = "drop"
  )

summary_forecast


# =========================================================
# Tabla de decisión tipo ICES
# =========================================================
#
# Se resume el primer año de forecast usado para comparar
# alternativas de manejo.
#
# En este ejemplo se usa:
#
# forecast_start = endyr + 2
#
# porque en SS3 puede existir un primer año de transición o
# año puente después del último año observado.

forecast_start <- rep_base$endyr + 2

forecastSummary <- r4ss::SSsummarize(
  biglist = list(
    rep_base,
    rep_flow,
    rep_fhigh,
    rep_fspr,
    rep_fmsy,
    rep_hcr,
    rep_fsq
  )
)

SSB <- forecastSummary$SpawnBio
SSB_SD <- forecastSummary$SpawnBioSD
Fvalue <- forecastSummary$Fvalue
Recr <- forecastSummary$recruits

scenario_names <- c(
  "Base",
  "F low",
  "F high",
  "F SPR",
  "F MSY",
  "HCR",
  "F sq último año"
)

num_scen <- length(scenario_names)

model_cols <- paste0("model", seq_len(num_scen))


# =========================================================
# Captura del año de forecast seleccionado
# =========================================================

catch_first_year <- catch_plot %>%
  filter(Yr == forecast_start) %>%
  group_by(Model) %>%
  summarise(
    Catch = sum(Catch, na.rm = TRUE),
    .groups = "drop"
  )


# =========================================================
# Construir tabla de decisión
# =========================================================

decision_table <- tibble(
  
  Scenario = scenario_names,
  
  SSB = as.numeric(
    SSB %>%
      filter(Yr == forecast_start) %>%
      select(all_of(model_cols))
  ),
  
  SSB_SD = as.numeric(
    SSB_SD %>%
      filter(Yr == forecast_start) %>%
      select(all_of(model_cols))
  ),
  
  F = as.numeric(
    Fvalue %>%
      filter(Yr == forecast_start) %>%
      select(all_of(model_cols))
  ),
  
  Recruitment = as.numeric(
    Recr %>%
      filter(Yr == forecast_start) %>%
      select(all_of(model_cols))
  )
) %>%
  left_join(
    catch_first_year,
    by = c("Scenario" = "Model")
  )

decision_table


# =========================================================
# Calcular riesgo biológico
# =========================================================
#
# El riesgo se calcula como:
#
# P(SSB < Blim)
#
# usando una aproximación normal con media = SSB proyectada
# y desviación estándar = SSB_SD.

decision_table <- decision_table %>%
  mutate(
    pBlim = pnorm(
      q = Blim,
      mean = SSB,
      sd = SSB_SD
    )
  )


# =========================================================
# Cambios respecto al caso base
# =========================================================

base_catch <- decision_table %>%
  filter(Scenario == "Base") %>%
  pull(Catch)

base_ssb <- decision_table %>%
  filter(Scenario == "Base") %>%
  pull(SSB)

base_f <- decision_table %>%
  filter(Scenario == "Base") %>%
  pull(F)

decision_table <- decision_table %>%
  mutate(
    Catch_change = 100 * (Catch - base_catch) / base_catch,
    SSB_change = 100 * (SSB - base_ssb) / base_ssb,
    F_change = 100 * (F - base_f) / base_f
  )


# =========================================================
# Tabla final compacta
# =========================================================

ices_decision_table <- decision_table %>%
  transmute(
    Scenario,
    Catch = round(Catch, 0),
    `Delta Catch (%)` = round(Catch_change, 1),
    F = round(F, 2),
    `Delta F (%)` = round(F_change, 1),
    SSB = round(SSB, 0),
    `SD SSB` = round(SSB_SD, 0),
    `Delta SSB (%)` = round(SSB_change, 1),
    Rec = round(Recruitment, 0),
    `P(SSB < Blim)` = round(pBlim, 3)
  )

ices_decision_table


# =========================================================
# Tabla bonita
# =========================================================
#
# Esta salida es útil si el script se ejecuta dentro de RMarkdown
# o Quarto. En consola puede imprimirse como objeto kable.

ices_decision_table %>%
  kbl(
    caption = paste0("Decision table for forecast year ", forecast_start),
    align = "lrrrrrrrrr",
    booktabs = TRUE
  ) %>%
  kable_styling(
    full_width = FALSE,
    position = "center",
    latex_options = c("hold_position", "scale_down")
  ) %>%
  row_spec(
    0,
    bold = TRUE,
    background = "#D9EAF7"
  ) %>%
  column_spec(
    1,
    bold = TRUE,
    width = "3cm"
  ) %>%
  add_header_above(
    c(
      " " = 1,
      "Catch" = 2,
      "Fishing pressure" = 2,
      "Biomass" = 3,
      "Recruitment" = 1,
      "Risk" = 1
    )
  )


# =========================================================
# Resumen de interpretación
# =========================================================
#
# 1. El archivo forecast.ss controla cómo se proyecta el stock
#    después del último año observado.
#
# 2. Los escenarios F low y F high usan Forecast = 5 y modifican
#    F_scalar.
#
# 3. El escenario F SPR usa Forecast = 1.
#
# 4. El escenario F MSY usa Forecast = 2.
#
# 5. El escenario HCR usa Forecast = 3 y aplica una regla donde
#    F disminuye cuando la biomasa cae bajo un umbral.
#
# 6. El escenario F sq último año usa InputBasis = 99 e introduce
#    directamente una F constante en ForeCatch.
#
# 7. La tabla de decisión resume:
#    - captura proyectada;
#    - mortalidad por pesca;
#    - biomasa desovante;
#    - reclutamiento;
#    - riesgo de caer bajo Blim.
#
# 8. El riesgo P(SSB < Blim) se calcula usando la incertidumbre
#    propagada por SS3 mediante el sdreport.
#
# 9. Este enfoque no corresponde a un forecast completamente
#    estocástico con simulaciones Monte Carlo, sino a una
#    aproximación basada en la incertidumbre del assessment.
#
# =========================================================