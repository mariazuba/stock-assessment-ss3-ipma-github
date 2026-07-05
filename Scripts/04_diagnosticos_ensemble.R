# ============================================================
# Grid ensemble desde un modelo SS3 base (incertidumbre estructural)
# ============================================================

library(r4ss)
library(tidyverse)
library(furrr)

# ------------------------------------------------------------
# 1. Rutas
# ------------------------------------------------------------
base_dir     <- "model_examples/simple"     # modelo base ya corrido y convergido
ensemble_dir <- "model_examples/simple_ensemble"   # carpeta padre donde se generan las corridas
dir.create(ensemble_dir, showWarnings = FALSE)
fig_dir    <- here::here("fig")

ss3_exe <- "ss3"   # ejecutable ya está en base_dir (ver model_examples/simple/ss3); r4ss lo copia por corrida

# ------------------------------------------------------------
# 2. Leer inputs del modelo base
# ------------------------------------------------------------
dat <- SS_readdat(file.path(base_dir, "data.ss"))
ctl <- SS_readctl(file.path(base_dir, "control.ss"),
                   use_datlist = TRUE,
                   datlist     = dat)                 # objeto, no path -- data.ss_new no existe en este modelo
start <- SS_readstarter(file.path(base_dir, "starter.ss"))
fore  <- SS_readforecast(file.path(base_dir, "forecast.ss"))

# el modelo base usa ss3.par como fuente de INIT (init_values_src=1); como no
# copiamos ese .par a cada run_dir, SS3 aborta buscándolo -- y aunque lo copiáramos
# pisaría los INIT de M/h/R0 que estamos variando en la grilla. Forzar uso de control.ss:
start$init_values_src <- 0

# labels confirmados vía rownames(ctl$MG_parms) / rownames(ctl$SR_parms):
# "NatM_p_1_Fem_GP_1" (phase base -3) / "NatM_p_1_Mal_GP_1" (phase base -3)
# "SR_LN(R0)" (phase 1, se deja libre -- parámetro de escala) / "SR_BH_steep" (phase base 4)

# ------------------------------------------------------------
# 3. Grilla de incertidumbre estructural (M x h)
#    Ambos ejes se fijan (phase negativa) en cada corrida para que sean
#    valores reales de la grilla y no solo starting values re-estimables.
#    R0 NO va en la grilla: se deja libre (phase 1) para que absorba/compense
#    la escala poblacional condicional a cada combinación fija de M y h.
#
#    PASO 1 -- scan exploratorio: rango amplio, pocos puntos, para ubicar
#    dónde el nll deja de mejorar antes de fijar el grid final que se reporta.
#    El grid original (M 0.15-0.25 x h 0.6-0.9) concentró 99.8% del peso AIC
#    en la esquina inferior -> el óptimo cae fuera de ese rango.
# ------------------------------------------------------------
grid <- expand.grid(
  M = c(0.05, 0.08, 0.11, 0.15),     # mortalidad natural (yr-1) -- fijo
  h = c(0.25, 0.35, 0.45, 0.6)       # steepness Beverton-Holt -- fijo
) |>
  as_tibble() |>
  mutate(model_id = paste0("scan_", row_number()))

# ------------------------------------------------------------
# 4. Función que clona el modelo base, modifica parámetros y escribe inputs
# ------------------------------------------------------------
build_run <- function(row, ctl, dat, start, fore, base_dir, ensemble_dir) {

  run_dir <- file.path(ensemble_dir, row$model_id)
  dir.create(run_dir, showWarnings = FALSE, recursive = TRUE)

  ctl_i <- ctl

  # M: ambos sexos, se mantiene fijo (phase -3) pero se cambia el INIT usado
  # bounds originales (0.05-0.15) no cubren todo el grid -> se amplían para evitar
  # que ADMB rechace el INIT fuera de [LO,HI] (causa de runs sin Report.sso)
  m_rows <- grep("NatM_p_1", rownames(ctl_i$MG_parms))   # label real: NatM_p_1_{Fem,Mal}_GP_1
  ctl_i$MG_parms[m_rows, "LO"]   <- max(0.01, min(grid$M) - 0.02)  # piso > 0, ADMB no acepta M=0
  ctl_i$MG_parms[m_rows, "HI"]   <- max(grid$M) + 0.05
  ctl_i$MG_parms[m_rows, "INIT"] <- row$M

  # steepness: se fija (phase negativa) para que sea un valor real de la grilla,
  # no solo un starting value que el optimizador reajusta libremente
  ctl_i$SR_parms["SR_BH_steep", "INIT"]  <- row$h
  ctl_i$SR_parms["SR_BH_steep", "PHASE"] <- -1

  # R0 se deja tal cual viene del modelo base (phase 1, libre) -- no se toca

  SS_writectl(ctl_i, file.path(run_dir, "control.ss"), overwrite = TRUE)
  SS_writedat(dat,   file.path(run_dir, "data.ss"),     overwrite = TRUE)
  SS_writestarter(start, dir = run_dir, overwrite = TRUE)
  SS_writeforecast(fore, dir = run_dir, overwrite = TRUE)

  # copiar ejecutable ss3 (macOS/arm64, sin extensión)
  file.copy(file.path(base_dir, "ss3"), run_dir, overwrite = TRUE)
  Sys.chmod(file.path(run_dir, "ss3"), mode = "0755")

  run_dir
}

run_dirs <- map_chr(seq_len(nrow(grid)),
                     ~ build_run(grid[.x, ], ctl, dat, start, fore, base_dir, ensemble_dir))

# ------------------------------------------------------------
# 5. Ejecutar la grilla (paralelo)
# ------------------------------------------------------------
plan(multisession, workers = max(1, parallel::detectCores() - 1))

future_walk(run_dirs, function(d) {
  r4ss::run(dir = d, exe = ss3_exe, skipfinished = FALSE,
            extras = "-nohess")   # -nohess acelera si no necesitas la Hessiana por corrida
}, .progress = TRUE)

# ------------------------------------------------------------
# 6. Recolectar outputs y construir el ensemble
# ------------------------------------------------------------
outputs <- SSgetoutput(dirvec = run_dirs)

# SSgetoutput() devuelve NA (class "logical") para corridas que no generaron
# Report.sso -- filtrar antes de tocar $maximum_gradient_component
readable <- map_lgl(outputs, ~ is.list(.x) && !is.null(.x$maximum_gradient_component))
if (!any(readable)) {
  stop("Ninguna corrida generó output legible. Revisar console.output.txt/ss3.log en run_dirs.")
}

converged <- rep(FALSE, length(outputs))
converged[readable] <- map_lgl(outputs[readable], ~ .x$maximum_gradient_component < 1e-3)

grid$converged <- converged
outputs_ok <- outputs[converged]

if (length(outputs_ok) == 0) {
  stop("Ninguna corrida convergió (gradiente < 1e-3). Revisar warning.sso en run_dirs.")
}

summ_ok <- SSsummarize(outputs_ok)

# ------------------------------------------------------------
# 7. Ponderación del ensemble
#    a) equal-weight
#    b) Akaike weights sobre corridas convergidas
# ------------------------------------------------------------
nll   <- map_dbl(outputs_ok, ~ .x$likelihoods_used["TOTAL", "values"])
npar  <- map_dbl(outputs_ok, ~ .x$N_estimated_parameters)
aic   <- 2 * npar + 2 * nll
delta <- aic - min(aic)
w_aic <- exp(-0.5 * delta) / sum(exp(-0.5 * delta))

w_equal <- rep(1 / length(outputs_ok), length(outputs_ok))

# ------------------------------------------------------------
# 8. Ensemble de SSB — combinando trayectorias ponderadas
# ------------------------------------------------------------
ssb_long <- summ_ok$SpawnBio |>
  filter(Yr >= dat$styr, Yr <= dat$endyr) |>   # start (starter.ss) no tiene styr/endyr; eso está en dat
  select(Yr, starts_with("replist")) |>
  pivot_longer(-Yr, names_to = "model", values_to = "SSB") |>
  mutate(model_idx = as.integer(str_extract(model, "\\d+")))

weights_df <- tibble(model_idx = seq_along(w_aic),
                      model_id  = grid$model_id[converged],
                      w_equal, w_aic)

ssb_ensemble <- ssb_long |>
  left_join(weights_df, by = "model_idx") |>
  group_by(Yr) |>
  summarise(
    SSB_mean_equal = weighted.mean(SSB, w_equal),
    SSB_mean_aic   = weighted.mean(SSB, w_aic),
    q05 = quantile(SSB, 0.05),
    q50 = quantile(SSB, 0.50),
    q95 = quantile(SSB, 0.95),
    .groups = "drop"
  )

# ------------------------------------------------------------
# 9. Visualización — comparación de corridas individuales vs ensemble
# ------------------------------------------------------------
theme_fisheries <- theme_bw() +
  theme(panel.grid.minor = element_blank(),
        legend.position  = "bottom",
        text = element_text(size = 11))

# corridas con -nohess no tienen covar.sso -> sin IC por celda. La incertidumbre
# que importa acá es la dispersión ENTRE corridas del grid (ver p_ensemble abajo),
# no el IC estadístico intra-modelo de cada celda -- uncertainty=FALSE evita el
# mensaje "No uncertainty available" y solo grafica las trayectorias puntuales.
p_grid <- SSplotComparisons(summ_ok, subplots = 2, legendLabels = grid$model_id[converged],
                             uncertainty = FALSE, plot = FALSE, print = FALSE)

p_ensemble <- ggplot(ssb_ensemble, aes(x = Yr)) +
  geom_ribbon(aes(ymin = q05, ymax = q95), fill = "steelblue", alpha = 0.25) +
  geom_line(aes(y = SSB_mean_aic), color = "steelblue", linewidth = 1.1) +
  geom_line(aes(y = SSB_mean_equal), color = "grey40", linetype = "dashed") +
  labs(x = "Año", y = "SSB (t)",
       title = "Ensemble SS3 — grid factorial (M x h, R0 libre)",
       subtitle = "Línea sólida: ponderado por Akaike | línea punteada: equal-weight") +
  theme_fisheries

ggsave(file.path(fig_dir, "ensemble_ssb.png"), p_ensemble, width = 8, height = 5, dpi = 300)

# ------------------------------------------------------------
# 10. Tabla resumen de la grilla (necesaria antes del heatmap del paso 11)
# ------------------------------------------------------------
grid_summary <- grid |>
  left_join(weights_df |> select(model_id, w_equal, w_aic), by = "model_id") |>
  arrange(desc(w_aic))

print(grid_summary)

# ------------------------------------------------------------
# 11. Diagnóstico: trayectorias individuales + superficie de verosimilitud
#     Si el heatmap concentra el peso en el borde del grid, el óptimo está
#     fuera del rango explorado -> repetir el scan desplazando el grid.
# ------------------------------------------------------------
p_spaghetti <- ggplot(ssb_long |> left_join(weights_df, by = "model_idx"),
                      aes(x = Yr, y = SSB, group = model_idx, color = w_aic)) +
  geom_line(linewidth = 0.6, alpha = 0.8) +
  scale_color_viridis_c(name = "peso AIC", option = "C") +
  labs(x = "Año", y = "SSB (t)", title = "Trayectorias individuales del grid (M x h)") +
  theme_fisheries
ggsave(file.path(fig_dir, "grid_spaghetti.png"), p_spaghetti, width = 8, height = 5, dpi = 300)

p_heatmap <- ggplot(grid_summary, aes(x = factor(M), y = factor(h), fill = w_aic)) +
  geom_tile(color = "white") +
  geom_text(aes(label = scales::percent(w_aic, accuracy = 0.1)), size = 3) +
  scale_fill_viridis_c(name = "peso AIC", option = "C") +
  labs(x = "M (yr-1)", y = "h (steepness)",
       title = "Superficie de verosimilitud del grid — pesos AIC") +
  theme_fisheries
ggsave(file.path(fig_dir, "grid_heatmap.png"), p_heatmap, width = 6, height = 5, dpi = 300)
