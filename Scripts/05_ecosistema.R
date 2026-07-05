# ============================================================
# Enfoque ecosistémico en SS3 — krill antártico
# Curso SS3 — IEO/CSIC 2026
# ============================================================

# ============================================================
# 1. CORRER MODELOS
# ============================================================

# ---- Aproximación 1 — áreas como flotas --------------------

library(here)
library(r4ss)
library(ggplot2)
library(dplyr)
library(tidyr)
library(patchwork)



modelo_dir <- here::here("model_examples", 
                   "ecosystem_example_model")
fig_dir    <- here::here("fig")
# Ejecutar solo si el modelo no tiene ejecutable.
r4ss::get_ss3_exe(dir = modelo_dir)

# En Windows normalmente:
# exe <- "ss3.exe"

# En Linux/Mac normalmente:
exe <- "ss3"

# ---- Leer datos (.dat) -------------------------------------

r4ss::run(
  dir             = modelo_dir,
  exe             = exe,
  skipfinished    = FALSE,
  show_in_console = TRUE
)

dat <- SS_readdat(
  file    = file.path(modelo_dir, "data.ss"),
  verbose = FALSE
)

# ---- Variable ambiental ------------------------------------

env <- dat$envdat
names(env) <- tolower(names(env))
env <- env[env$year != 2000, ]

p_env <- ggplot(env, aes(x = year, y = value)) +
  geom_line(color = "#0077B6", linewidth = 1.1) +
  geom_point(color = "#0077B6", size = 2.5) +
  geom_hline(yintercept = mean(env$value), linetype = "dashed", color = "gray50") +
  labs(
    title    = "Variable ambiental — proxy de clorofila / condición antártica",
    subtitle = "Vinculada a SR_LN(R0) en control.ss (env-var = 1)",
    x = "Año", y = "Valor"
  ) +
  theme_minimal(base_size = 13)
p_env
ggsave(file.path(fig_dir, "eco_env.png"), p_env, width = 9, height = 4, dpi = 300)

# ---- Abundancia colonias de pingüinos ----------------------

cpue <- dat$CPUE
names(cpue) <- tolower(names(cpue))
pred_cpue <- cpue[cpue$index == 11, ]

p_ping <- ggplot(pred_cpue, aes(x = year, y = obs / 1e3)) +
  geom_line(color = "#0077B6", linewidth = 1.2) +
  geom_point(color = "#0077B6", size = 2.5) +
  labs(
    title    = "Abundancia de colonias de pingüinos antárticos",
    subtitle = "Flota PREDATOR (tipo 4) — sección CPUE del data.ss",
    x = "Año", y = "Parejas reproductoras (miles)"
  ) +
  theme_minimal(base_size = 13)
p_ping
ggsave(file.path(fig_dir, "eco_pinguinos.png"), p_ping, width = 9, height = 4, dpi = 300)

# ---- Tallas de krill en dieta de pingüinos -----------------

lcomp <- dat$lencomp
names(lcomp) <- tolower(names(lcomp))
pred_lc  <- lcomp[lcomp$fleet == 11, ]
bin_cols <- grep("^l[0-9]", names(pred_lc), value = TRUE)

diet_long <- pred_lc |>
  dplyr::select(year, all_of(bin_cols)) |>
  tidyr::pivot_longer(cols = all_of(bin_cols), names_to = "bin", values_to = "n") |>
  dplyr::mutate(
    longitud = as.numeric(sub("^l", "", bin)),
    year     = as.factor(year)
  )

p_diet <- ggplot(diet_long, aes(x = longitud, y = n)) +
  geom_col(fill = "#0077B6", alpha = 0.75, width = 0.18) +
  facet_wrap(~ year, ncol = 5) +
  scale_x_continuous(breaks = c(2, 3, 4, 5, 6)) +
  labs(
    title    = "Tallas de krill en la dieta de pingüinos antárticos",
    subtitle = "Composiciones de longitud — flota PREDATOR (data.ss)",
    x = "Longitud (cm)", y = "N"
  ) +
  theme_minimal(base_size = 10)
p_diet
ggsave(file.path(fig_dir, "eco_diet_tallas.png"), p_diet, width = 11, height = 7, dpi = 300)

# Talla media por año
mean_size <- diet_long |>
  dplyr::mutate(yr_num = as.integer(as.character(year))) |>
  dplyr::group_by(yr_num) |>
  dplyr::summarise(media = sum(longitud * n) / sum(n), .groups = "drop")

p_mean <- ggplot(mean_size, aes(x = yr_num, y = media)) +
  geom_line(color = "#E63946", linewidth = 1.1) +
  geom_point(color = "#E63946", size = 2.5) +
  geom_hline(yintercept = mean(mean_size$media),
             linetype = "dashed", 
             color = "gray50") +
  labs(title = "Talla media del krill en dieta de pingüinos",
       x = "Año", y = "Longitud media (cm)") +
  theme_minimal(base_size = 13)
p_mean
ggsave(file.path(fig_dir, "eco_diet_media.png"), 
       p_mean, 
       width = 9, 
       height = 4,
       dpi = 300)

# ---- Correr modelo (solo si no está corrido) ---------------

# r4ss::run(
#   dir     = modelo_dir,
#   exe     = exe,
#   verbose = TRUE
# )

# ---- Leer salidas del modelo --------------------------------

rep <- SS_output(
  dir        = modelo_dir,
  verbose    = FALSE,
  printstats = FALSE
)

cat(sprintf(
  "Modelo: %d–%d | Flotas: %d | Gradiente: %.2e\n",
  rep$startyr, rep$endyr,
  length(rep$FleetNames),
  rep$maximum_gradient_component
))


SSplotTimeseries(rep, 
                 subplot = 1)
# ---- Variable ambiental vs. reclutamiento ------------------

rec_dev <- rep$recruit[, c("Yr", "dev")]
names(rec_dev) <- tolower(names(rec_dev))
rec_dev <- rec_dev[!is.na(rec_dev$dev), ]

env_rec <- merge(
  data.frame(year = env$year,   envvar = env$value),
  data.frame(year = rec_dev$yr, recdev = rec_dev$dev),
  by = "year"
)


cor_r <- round(cor(env_rec$envvar, env_rec$recdev), 3)

p2 <- ggplot(env_rec, aes(x = envvar, y = recdev)) +
  geom_point(color = "#1C7293", size = 3.5, alpha = 0.85) +
  geom_smooth(method = "lm", se = TRUE,
              color = "#065A82", fill = "#ADE8F4", alpha = 0.25) +
  annotate("text",
           x = max(env_rec$envvar) * 0.95,
           y = max(env_rec$recdev) * 0.85,
           label = paste0("r = ", cor_r),
           fontface = "bold", color = "#065A82", size = 5, hjust = 1) +
  labs(title = "Variable ambiental vs. desviaciones de reclutamiento",
       x = "Variable ambiental", y = "Dev. reclutamiento (log)") +
  theme_minimal(base_size = 12)

p2
ggsave(file.path(fig_dir, "eco_env_rec.png"), p2, width = 10, height = 8, dpi = 300)


# ============================================================
# EJERCICIO 1 — Comparar modelo con y sin variable ambiental
# ============================================================
# Objetivo: cuantificar qué aporta el env-link al ajuste y a
# las estimaciones de SSB y reclutamiento.
#
# El env-link en SS3 se define en control.ss:
#   - columna "env-var&link" de SR_LN(R0) = 201
#     (env var 2, link type 1: multiplicativo en log)
#   - parámetro tiempo-variante SR_LN(R0)_ENV_add (phase 2)
#
# Para desactivarlo: env-var → 0, phase → -2 (fijado en 0)
# ============================================================

# ---- 1a. Clonar directorio del modelo ----------------------

modelo_noenv <- here::here("model_examples", "ecosystem_noenv")

if (!dir.exists(modelo_noenv)) {
  dir.create(modelo_noenv)
}

# Copiar todos los archivos necesarios
archivos <- c("data.ss", "control.ss", "forecast.ss", "starter.ss")
invisible(lapply(archivos, function(f) {
  file.copy(
    from      = file.path(modelo_dir, f),
    to        = file.path(modelo_noenv, f),
    overwrite = TRUE
  )
}))

# Copiar ejecutable si existe
exe_path <- file.path(modelo_dir, exe)
if (file.exists(exe_path)) {
  file.copy(exe_path, file.path(modelo_noenv, exe), overwrite = TRUE)
} else {
  r4ss::get_ss3_exe(dir = modelo_noenv)
}

# ---- 1b. Desactivar env-link en control.ss -----------------
# Usamos readLines/writeLines para que el cambio sea legible y auditable.
#
# Dos cambios necesarios:
#   1. SR_LN(R0): columna env-var&link  201 → 0
#   2. SR_LN(R0)_ENV_add: eliminar la línea completa
#      (cuando env-var = 0, SS3 no espera ningún parámetro
#       tiempo-variante SR; dejarlo causa "array bound exceeded")
#
# PREGUNTA: ¿por qué no alcanza con fijar INIT = 0 o PHASE = -2?

ctl_lines <- readLines(file.path(modelo_noenv, "control.ss"))

# Cambio 1: env-var 201 → 0 en la línea SR_LN(R0)
idx_r0 <- grep("SR_LN\\(R0\\)$", ctl_lines)
if (length(idx_r0) == 1) {
  ctl_lines[idx_r0] <- sub("\\b201\\b", "0", ctl_lines[idx_r0])
  cat("env-var desactivado en:", ctl_lines[idx_r0], "\n")
} else {
  stop("No se encontró la línea SR_LN(R0) — revisar control.ss")
}

# Cambio 2: eliminar la línea SR_LN(R0)_ENV_add
idx_env <- grep("SR_LN\\(R0\\)_ENV_add", ctl_lines)
if (length(idx_env) == 1) {
  cat("Eliminando línea:", ctl_lines[idx_env], "\n")
  ctl_lines <- ctl_lines[-idx_env]
} else {
  message("SR_LN(R0)_ENV_add no encontrada — puede que ya esté eliminada")
}

writeLines(ctl_lines, file.path(modelo_noenv, "control.ss"))

# ---- 1c. Correr modelo sin env-link ------------------------

r4ss::run(
  dir             = modelo_noenv,
  exe             = exe,
  skipfinished    = FALSE,
  show_in_console = FALSE
)

# ---- 1d. Leer ambas salidas --------------------------------

rep_env   <- SS_output(dir = modelo_dir,   verbose = FALSE, printstats = FALSE)
rep_noenv <- SS_output(dir = modelo_noenv, verbose = FALSE, printstats = FALSE)

# ---- 1e. Comparar métricas estadísticas entre modelos ------

# --- NegLogL total
nll_env   <- rep_env$likelihoods_used["TOTAL", "values"]
nll_noenv <- rep_noenv$likelihoods_used["TOTAL", "values"]

# --- N parámetros estimados (phase > 0)
k_env   <- sum(rep_env$parameters$Phase   > 0, na.rm = TRUE)
k_noenv <- sum(rep_noenv$parameters$Phase > 0, na.rm = TRUE)

# --- AIC = 2*NLL + 2*k
aic_env   <- 2 * nll_env   + 2 * k_env
aic_noenv <- 2 * nll_noenv + 2 * k_noenv

# --- RMSE en índices observados (log-espacio, todas las flotas)
rmse_loge <- function(rep) {
  cpue <- rep$cpue
  cpue <- cpue[cpue$Obs > 0 & cpue$Exp > 0, ]
  sqrt(mean((log(cpue$Obs) - log(cpue$Exp))^2))
}
rmse_env   <- rmse_loge(rep_env)
rmse_noenv <- rmse_loge(rep_noenv)

# --- RMSE en composiciones de tallas (residuales de Pearson)
rmse_lcomp <- function(rep) {
  lc <- rep$lendbase
  lc <- lc[lc$Obs > 0, ]
  sqrt(mean(((lc$Obs - lc$Exp) / sqrt(lc$Exp + 1e-6))^2))
}
rmse_lc_env   <- rmse_lcomp(rep_env)
rmse_lc_noenv <- rmse_lcomp(rep_noenv)

# --- Tabla resumen de comparación
comp_tab <- tibble::tibble(
  Métrica          = c("NegLogL total", "N parámetros", "AIC",
                       "RMSE índices (log)", "RMSE tallas (Pearson)"),
  `Con env-link`   = c(nll_env,   k_env,   aic_env,   rmse_env,   rmse_lc_env),
  `Sin env-link`   = c(nll_noenv, k_noenv, aic_noenv, rmse_noenv, rmse_lc_noenv),
  Delta            = c(nll_noenv - nll_env,
                       k_noenv   - k_env,
                       aic_noenv - aic_env,
                       rmse_noenv - rmse_env,
                       rmse_lc_noenv - rmse_lc_env)
)

cat("\n--- Comparación de modelos ---\n")
print(comp_tab, digits = 4)

# --- Figura: tabla visual de métricas
comp_long <- comp_tab |>
  dplyr::filter(Métrica != "N parámetros") |>
  tidyr::pivot_longer(cols = c("Con env-link", "Sin env-link"),
                      names_to = "modelo", values_to = "valor") |>
  dplyr::mutate(
    Métrica = factor(Métrica, levels = rev(c("NegLogL total", "AIC",
                                              "RMSE índices (log)",
                                              "RMSE tallas (Pearson)")))
  )

# Normalizar por el valor del modelo sin env para graficar diferencias relativas
comp_ref <- comp_long |>
  dplyr::filter(modelo == "Sin env-link") |>
  dplyr::select(Métrica, ref = valor)

comp_long <- dplyr::left_join(comp_long, comp_ref, by = "Métrica") |>
  dplyr::mutate(valor_rel = (valor - ref) / abs(ref) * 100)  # % relativo al sin-env

p_comp <- ggplot(
  comp_long |> dplyr::filter(modelo == "Con env-link"),
  aes(x = valor_rel, y = Métrica)
) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey40", linewidth = 0.7) +
  geom_col(
    aes(fill = valor_rel < 0),
    width = 0.5, color = "grey20", linewidth = 0.3, show.legend = FALSE
  ) +
  geom_text(
    aes(label  = sprintf("%.2f", valor_rel),
        hjust  = ifelse(valor_rel < 0, 1.2, -0.2)),
    size = 3.8, fontface = "bold", color = "grey10"
  ) +
  scale_fill_manual(values = c("TRUE" = "grey30", "FALSE" = "grey80")) +
  scale_x_continuous(expand = expansion(mult = 0.25)) +
  labs(
    title    = "Mejora relativa del modelo con env-link vs. sin env-link (%)",
    x        = "Cambio relativo (%) — negativo = mejor ajuste con env-link",
    y        = NULL
  ) +
  theme_bw(base_size = 13) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor   = element_blank())

p_comp
ggsave(file.path(fig_dir, "eco_model_comp.png"), p_comp, width = 10, height = 5, dpi = 300)

# PREGUNTA: ¿el AIC penaliza suficientemente el parámetro extra del
# env-link? ¿Cambiaría tu conclusión si usaras AICc (corrección por
# muestra pequeña)? Pista: AICc = AIC + 2k(k+1)/(n-k-1)

# PREGUNTA 2: ¿la divergencia ocurre en años donde la variable
# ambiental fue inusualmente alta o baja? Superpongan p_env con
# los años de divergencia SSB entre modelos.

# ---- 1f. Comparar SSB y reclutamiento ----------------------

ssb_env   <- rep_env$timeseries[,   c("Yr", "SpawnBio")]
ssb_noenv <- rep_noenv$timeseries[, c("Yr", "SpawnBio")]

ssb_comp <- dplyr::bind_rows(
  dplyr::mutate(ssb_env,   modelo = "Con env-link"),
  dplyr::mutate(ssb_noenv, modelo = "Sin env-link")
) |>
  dplyr::rename(year = Yr, ssb = SpawnBio) %>% 
  dplyr::filter(year < 2021,
                year > 2000)

p_ssb <- ggplot(ssb_comp, aes(x = year, y = ssb / 1e3, color = modelo, linetype = modelo)) +
  geom_line(linewidth = 1.1) +
  scale_color_manual(values = c("Con env-link" = "#0077B6", "Sin env-link" = "#E63946")) +
  labs(
    title    = "Biomasa reproductora (SSB) — con vs. sin variable ambiental",
    subtitle = sprintf("Delta NegLogL = %.2f", nll_noenv - nll_env),
    x        = "Año", y = "SSB (miles t)",
    color    = NULL, linetype = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

p_ssb
ggsave(file.path(fig_dir, "eco_ssb_comp.png"), p_ssb, width = 10, height = 5, dpi = 300)

# Reclutamiento comparado
rec_env   <- rep_env$recruit[,   c("Yr", "pred_recr")]
rec_noenv <- rep_noenv$recruit[, c("Yr", "pred_recr")]

rec_comp <- dplyr::bind_rows(
  dplyr::mutate(rec_env,   modelo = "Con env-link"),
  dplyr::mutate(rec_noenv, modelo = "Sin env-link")
) |>
  dplyr::rename(year = Yr, rec = pred_recr) %>% 
  dplyr::filter(year < 2021,
                year > 2000)

p_rec_comp <- ggplot(rec_comp, aes(x = year, y = rec / 1e6, color = modelo, linetype = modelo)) +
  geom_line(linewidth = 1.1) +
  scale_color_manual(values = c("Con env-link" = "#0077B6", "Sin env-link" = "#E63946")) +
  labs(
    title    = "Reclutamiento estimado — con vs. sin variable ambiental",
    x        = "Año", y = "Reclutas (millones)",
    color    = NULL, linetype = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

p_rec_comp
ggsave(file.path(fig_dir, "eco_rec_comp.png"), p_rec_comp, width = 10, height = 5, dpi = 300)

# Panel combinado añadiendo env Variable
p_env /p_ssb / p_rec_comp
ggsave(file.path(fig_dir, "eco_comp_panel.png"),
       p_env /p_ssb / p_rec_comp, width = 10, height = 9, dpi = 300)


# ============================================================
# EJERCICIO 2 — Análisis de rezago: env → desviaciones de reclutamiento
# ============================================================
# Objetivo: determinar si la variable ambiental predice mejor
# el reclutamiento con rezago (ej. clorofila de año t predice
# reclutas en t+1 o t+2).
#
# PREGUNTA previa: ¿biológicamente, qué rezago esperarías entre
# clorofila/condición antártica y el reclutamiento de krill?
# ============================================================

# ---- 2a. Calcular correlaciones por lag --------------------

lags    <- -3:3   # negativo = env adelanta al recdev; positivo = env atrasa
lag_res <- lapply(lags, function(lag) {
  env_shifted <- data.frame(
    year   = env$year + lag,   # desplazamos el año del env
    envvar = env$value
  )
  merged <- merge(
    env_shifted,
    data.frame(year = rec_dev$yr, recdev = rec_dev$dev),
    by = "year"
  )
  data.frame(
    lag  = lag,
    r    = if (nrow(merged) >= 5) cor(merged$envvar, merged$recdev, use = "complete.obs") else NA_real_,
    n    = nrow(merged)
  )
})

lag_df <- dplyr::bind_rows(lag_res)

cat("\nPerfil de correlación env → recdev:\n")
print(lag_df)

# ---- 2b. Graficar perfil de correlación --------------------

lag_df$lag_label <- factor(
  lag_df$lag,
  levels = lags,
  labels = paste0("lag = ", lags)
)

lag_max <- lag_df$lag[which.max(abs(lag_df$r))]

p_lag <- ggplot(lag_df, aes(x = lag, y = r)) +
  geom_hline(yintercept = 0, color = "black", linewidth = 0.4) +
  geom_col(
    aes(fill = r > 0),
    width = 0.65, show.legend = FALSE, color = "grey20", linewidth = 0.3
  ) +
  geom_text(
    aes(label = sprintf("%.2f", r),
        vjust = ifelse(r >= 0, -0.5, 1.4)),
    size = 3.6, fontface = "bold", color = "grey10"
  ) +
  geom_vline(xintercept = lag_max, linetype = "dashed",
             color = "grey30", linewidth = 0.7) +
  scale_fill_manual(values = c("TRUE" = "grey30", "FALSE" = "grey80")) +
  scale_x_continuous(breaks = lags) +
  scale_y_continuous(limits = c(-0.22, 0.45), expand = c(0, 0)) +
  labs(
    title    = "Perfil de correlación: variable ambiental vs. desviaciones de reclutamiento",
    x        = "Rezago (años)  —  positivo: env precede al recdev",
    y        = "Correlación de Pearson (r)"
  ) +
  theme_bw(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    strip.background   = element_blank()
  )

p_lag
ggsave(file.path(fig_dir, "eco_lag_profile.png"), p_lag, width = 10, height = 5, dpi = 300)

# PREGUNTA: Si el lag óptimo es != 0, ¿cómo lo incorporarías
# en SS3? Pista: revisar la opción "env-var&link" en el manual
# de SS3 y el parámetro de rezago (lag) disponible en starter.ss.


# ============================================================
# EJERCICIO 5 (OPCIONAL) — Explorar control.ss con r4ss
# ============================================================
# Objetivo: abrir control.ss programáticamente y localizar
# los parámetros que controlan el env-link, sin editar a mano.
# Útil para modelos complejos donde buscar la línea a mano
# es propenso a errores.
# ============================================================

# ---- 5a. Leer control.ss con SS_readctl --------------------

# SS_readctl necesita dat (ya lo tenemos) para conocer las
# dimensiones del modelo (n tallas, n edades, n flotas, etc.)

ctl <- r4ss::SS_readctl(
  file    = file.path(modelo_dir, "control.ss"),
  datlist = dat,
  verbose = FALSE
)

# Si la diferencia de ~12.6 está casi toda ahí, confirma que 
# el env-link actúa sobre la prior de recdevs, no sobre el ajuste 
# a datos directos. Eso es exactamente lo que el ΔRMSE = 0 está sugiriendo, 
# y es la pregunta correcta que los alumnos deberían hacerse: 
#   ¿el modelo con env-link ajusta mejor los datos,
# o solo necesita menos desvíos de reclutamiento?
