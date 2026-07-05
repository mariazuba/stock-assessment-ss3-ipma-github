# ============================================================
# Estructura espacial en SS3 — krill antártico
# Curso SS3 — IEO/CSIC 2026
#
# Dos aproximaciones comparadas:
#   Ap.1 — ecosystem_example_model      (N_areas = 1, áreas como flotas)
#   Ap.2 — spatial_movement__example_model  (N_areas = 5, movimiento)
# ============================================================

library(here)
library(r4ss)
library(ggplot2)
library(dplyr)
library(tidyr)
library(patchwork)
library(scales)      # percent() para ejes de fracciones

dir_ap1 <- here::here("model_examples", 
                "ecosystem_example_model")
dir_ap2 <- here::here("model_examples", 
                "spatial_movement_example_model")
fig_dir  <- here::here("fig")
# 
# # Ejecutar solo si el modelo no tiene ejecutable.
# r4ss::get_ss3_exe(dir = dir_ap1)
# r4ss::get_ss3_exe(dir = dir_ap2)
# En Windows normalmente:
# exe <- "ss3.exe"

# En Linux/Mac normalmente:
exe <- "ss3"

# ============================================================
# 1. CORRER MODELOS
# ============================================================

# ---- Aproximación 1 — áreas como flotas --------------------

r4ss::run(
  dir             = dir_ap1,
  exe             = exe,
  skipfinished    = FALSE,
  show_in_console = TRUE
)

rep1 <- SS_output(dir = dir_ap1, 
                  verbose = FALSE,
                  printstats = FALSE)

cat("Gradiente Ap.1:", rep1$maximum_gradient_component, "\n")
# Objetivo: gradiente < 0.001

# ---- Aproximación 2 — multi-área con movimiento ------------

r4ss::run(
  dir             = dir_ap2,
  exe             = exe,
  skipfinished    = FALSE,
  show_in_console = TRUE
)

rep2 <- SS_output(dir = dir_ap2, 
                  verbose = FALSE, 
                  printstats = FALSE)

cat("Gradiente Ap.2:", rep2$maximum_gradient_component, "\n")


# ============================================================
# 2. EXPLORAR ESTRUCTURA ESPACIAL — APROXIMACIÓN 1
# ============================================================
# N_areas = 1  →  11 flotas (5 pesquerías + 5 encuestas + 1 depredador)
# Cada unidad de manejo CCAMLR es una flota independiente
# La heterogeneidad espacial se captura vía selectividades distintas

# ---- Capturas por unidad de manejo -------------------------

catch_mu <- rep1$catch |>
  filter(Fleet %in% 1:5) |>
  mutate(MU = case_when(
    Fleet == 1 ~ "BS",
    Fleet == 2 ~ "EI",
    Fleet == 3 ~ "GS",
    Fleet == 4 ~ "JOIN",
    Fleet == 5 ~ "SSIW"
  ))

p_catch <- ggplot(catch_mu, aes(x = Yr, y = Obs / 1e3, color = MU)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  scale_color_brewer(palette = "Set1") +
  labs(
    title = "Capturas de krill por unidad de manejo CCAMLR",
    x = "Año", y = "Captura (miles t)", color = "MU"
  ) +
  theme_minimal(base_size = 13)
p_catch
ggsave(file.path(fig_dir, "esp_capturas_mu.png"), p_catch, width = 9, height = 4, dpi = 300)

# ---- Índices acústicos por unidad de manejo ----------------

cpue_mu <- rep1$cpue |>
  filter(Fleet %in% 6:10) |>
  mutate(MU = case_when(
    Fleet == 6  ~ "BS",
    Fleet == 7  ~ "EI",
    Fleet == 8  ~ "GS",
    Fleet == 9  ~ "JOIN",
    Fleet == 10 ~ "SSIW"
  ))

p_index <- ggplot(cpue_mu, aes(x = Yr, y = Obs / 1e6, color = MU)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_ribbon(
    aes(
      ymin = Obs / 1e6 * exp(-1.96 * SE_input),
      ymax = Obs / 1e6 * exp( 1.96 * SE_input),
      fill = MU
    ),
    alpha = 0.12, color = NA
  ) +
  scale_color_brewer(palette = "Set1") +
  scale_fill_brewer(palette  = "Set1") +
  labs(
    title = "Índice de abundancia acústica por unidad de manejo",
    x = "Año", y = "Abundancia (millones individuos)", color = "MU", fill = "MU"
  ) +
  theme_minimal(base_size = 13)
p_index
ggsave(file.path(fig_dir, "esp_indices_mu.png"), p_index, width = 9, height = 4, dpi = 300)

# ---- Selectividad por unidad de manejo ---------------------
# La diferencia de selectividades entre MUs es la justificación de Ap.1

SSplotSelex(rep1, fleets = 1:5, subplots = 1,
            fleetnames = c("BS", "EI", "GS", "JOIN", "SSIW"))

# ---- Mortalidad por pesca (F) por unidad de manejo ---------
# rep1$exploitation es formato ancho: nombres de flota como columnas

f_mu <- rep1$exploitation |>
  # FIX: regex en vez de nombres fijos — robusto si el modelo cambia nombres de flota
  select(Yr, matches("^FISHERY")) |>
  pivot_longer(cols = -Yr, names_to = "MU", values_to = "F") |>
  mutate(MU = gsub("FISHERY", "", MU))

p_f <- ggplot(f_mu, aes(x = Yr, y = F, color = MU)) +
  geom_line(linewidth = 1) +
  scale_color_brewer(palette = "Set1") +
  labs(
    title = "Mortalidad por pesca (F) por unidad de manejo",
    x = "Año", y = "F (instantánea)", color = "MU"
  ) +
  theme_minimal(base_size = 13)
p_f
ggsave(file.path(fig_dir, "esp_F_mu.png"), p_f, width = 9, height = 4, dpi = 300)


# ============================================================
# 3. EXPLORAR ESTRUCTURA ESPACIAL — APROXIMACIÓN 2
# ============================================================
# N_areas = 5  →  cada MU es una subpoblación real
# Reclutamiento distribuido entre áreas (recr_dist_method = 2)
# Movimiento bidireccional fijo: BS↔EI y GS↔JOIN (SSIW aislada)

# ---- Distribución de reclutamiento estimada ----------------
# Parámetros RecrDist_GP_1, RecrDist_Area_1..5, RecrDist_month_1
# Todos los Area parten de INIT = 0 → distribución uniforme (20% por área)
# La estimación ajusta estos valores según los datos de cada MU

rep2$recruitpars

# Convertir log-ratios a fracciones (softmax)
# FIX: los parámetros RecrDist están en rep$parameters, no en recruitpars
# (recruitpars solo contiene Main_RecrDev y ForeRecr)
rdist <- rep2$parameters |>
  filter(grepl("RecrDist_Area", Label)) |>
  select(Label, Value)

fracciones <- data.frame(
  Area  = gsub("RecrDist_Area_", "", rdist$Label),
  logit = rdist$Value
) |>
  mutate(
    MU   = case_when(
      Area == "1" ~ "BS",
      Area == "2" ~ "EI",
      Area == "3" ~ "GS",
      Area == "4" ~ "JOIN",
      Area == "5" ~ "SSIW"
    ),
    frac = exp(logit) / sum(exp(logit))
  )

print(fracciones[, c("MU", "logit", "frac")])

# ---- Parámetros de movimiento ------------------------------
# P1 = tasa en edad age1 (juveniles); P2 = tasa en edad age2 (adultos)
# Con P1 = P2 = 0.05 la tasa es constante (sin gradiente ontogenético)
# Fase -4 = fijos; para estimar se necesitan datos de marcaje/conectividad

rep2$parameters |>
  filter(grepl("Move|move", Label)) |>
  select(Label, Value, Phase, Min, Max)

# ---- Biomasa estimada por área — ajuste del modelo a encuestas -----
# r4ss no desglosa SSB por área en $timeseries para modelos multi-área.
# La biomasa estimada por área se accede vía los valores ajustados (Exp)
# de las encuestas acústicas: Exp = q_i * B_i(t)
# Exp refleja la biomasa que el modelo asigna a cada área en cada año.

bio_est_areas <- rep2$cpue |>
  filter(Fleet %in% 6:10, !is.na(Exp)) |>
  mutate(MU = case_when(
    Fleet == 6  ~ "BS",
    Fleet == 7  ~ "EI",
    Fleet == 8  ~ "GS",
    Fleet == 9  ~ "JOIN",
    Fleet == 10 ~ "SSIW"
  ))

p_bio_est_areas <- ggplot(bio_est_areas, aes(x = Yr, color = MU, fill = MU)) +
  geom_line(aes(y = Exp / 1e6), linewidth = 1.1) +
  geom_point(aes(y = Obs / 1e6), size = 1.8, alpha = 0.55, shape = 21,
             color = "white") +
  scale_color_brewer(palette = "Set1") +
  scale_fill_brewer(palette  = "Set1") +
  labs(
    title = "Biomasa estimada por área — Aproximación 2 (multi-área)",
    subtitle = "Línea = ajuste del modelo (Exp)  ·  Puntos = observaciones acústicas (Obs)",
    x = "Año", y = "Índice (millones ind.)", color = "MU", fill = "MU"
  ) +
  theme_minimal(base_size = 13)
p_bio_est_areas
ggsave(file.path(fig_dir, "esp_bio_est_areas.png"), p_bio_est_areas,
       width = 9, height = 4, dpi = 300)

# ---- Fracción de reclutamiento por área --------------------
# Softmax ya calculado en 'fracciones' — visualización comparativa

p_rdist <- ggplot(fracciones, aes(x = MU, y = frac, fill = MU)) +
  geom_col(width = 0.6) +
  geom_hline(yintercept = 0.2, linetype = "dashed", color = "grey40") +
  scale_fill_brewer(palette = "Set1") +
  scale_y_continuous(labels = function(x) paste0(round(x * 100), "%")) +
  labs(
    title = "Fracción de reclutamiento por área — Aproximación 2",
    subtitle = "Línea discontinua = distribución uniforme (20% por área)",
    x = "Unidad de manejo", y = "Fracción de reclutas", fill = "MU"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")
p_rdist
ggsave(file.path(fig_dir, "esp_rdist_areas.png"), p_rdist, width = 7, height = 4, dpi = 300)
# Los parámetros RecrDist_Area se estimaron en fase 3 partiendo de 0 (20% por área). El modelo ajustó 
# esa distribución para explicar los patrones observados en los índices acústicos. 
# Si EI y SSIW tienen encuestas con valores altos, el modelo "pone" reclutas ahí para reproducirlos.

# ============================================================
# 4. COMPARACIÓN AP.1 vs AP.2
# ============================================================
#
# IMPORTANTE: La SSB de las dos aproximaciones NO es comparable
# en escala absoluta.
#
#   Ap.1 → 1 población total
#   Ap.2 → suma de 5 subpoblaciones → magnitud mucho mayor
#
# Lo que SÍ es comparable:
#   - Trayectoria relativa (tendencias, puntos de quiebre)
#   - Ajuste a los datos (residuos, índices)
#
# Un valor de SSB mayor en Ap.2 NO indica que el modelo sea mejor.

models <- SSsummarize(list(rep1, rep2))

# SSB relativa (SSB / SSB0)
SSplotComparisons(
  models,
  subplots     = 2,
  legendlabels = c("Ap.1 — Áreas como flotas",
                   "Ap.2 — Multi-área con movimiento"),
  png          = TRUE,
  plotdir      = fig_dir
)

# Mortalidad por pesca (F)
SSplotComparisons(
  models,
  subplots     = 3,
  legendlabels = c("Ap.1 — Áreas como flotas",
                   "Ap.2 — Multi-área con movimiento"),
  png          = TRUE,
  plotdir      = fig_dir
)

# Reclutamiento
SSplotComparisons(
  models,
  subplots     = 9,
  legendlabels = c("Ap.1 — Áreas como flotas",
                   "Ap.2 — Multi-área con movimiento"),
  png          = TRUE,
  plotdir      = fig_dir
)


# ============================================================
# 5. EJERCICIOS
# ============================================================

# EJERCICIO 1 ------------------------------------------------
# Compara la trayectoria de SSB entre Ap.1 y Ap.2 normalizada
# al valor inicial (SSB_1990 = 1).
# ¿Las tendencias son similares? ¿En qué años divergen más?

ssb1 <- rep1$timeseries |> select(Yr, SpawnBio) |> mutate(modelo = "Ap.1")
ssb2 <- rep2$timeseries |>
  dplyr::select(Yr, Area, SpawnBio) |>
  dplyr::group_by(Yr) |>
  dplyr::summarise(SpawnBio = sum(SpawnBio), .groups = "drop") |>
  dplyr::mutate(modelo = "Ap.2") 

ssb_comp <- bind_rows(ssb1, ssb2) |>
  group_by(modelo) |>
  mutate(SSB_rel = SpawnBio / SpawnBio[Yr == min(Yr)]) |>
  ungroup()|>
  dplyr::filter(Yr < 2021)

ggplot(ssb_comp, aes(x = Yr, y = SSB_rel, color = modelo)) +
  geom_line(linewidth = 1.2)+
  labs(
    title = "SSB relativa (normalizada al año inicial)",
    x = "Año", y = "SSB / SSB_inicio", color = ""
  ) +
  theme_minimal(base_size = 13)


# EJERCICIO 2 ------------------------------------------------
# Revisa los parámetros de distribución de reclutamiento de Ap.2.
# ¿Qué fracción de reclutas va a cada área?
# ¿Es consistente con la distribución histórica de capturas?
#   → usa fracciones (objeto creado arriba) y compara con catch_mu

catch_total_mu <- catch_mu |>
  group_by(MU) |>
  summarise(captura_total = sum(Obs, na.rm = TRUE)) |>
  mutate(frac_captura = captura_total / sum(captura_total))

left_join(fracciones[, c("MU", "frac")], catch_total_mu,  by = "MU") |>
  rename(frac_reclutas = frac) |>
  print()


# EJERCICIO 3 ------------------------------------------------
# Activa la estimación del movimiento (cambia PHASE de -4 a 4
# en los 8 parámetros move_* en control.ss de Ap.2).
# Vuelve a correr el modelo. ¿Converge? ¿Qué valores estima?
# ¿Qué concluyes sobre la identificabilidad del movimiento
# sin datos de marcaje-recaptura?




