# =============================================================================
# 08_MSE_simple_v2.R  — MSE Shortcut paso a paso
# Curso SS3 · IEO/CSIC 2026
#
# Objetivo: construir un OM desde el modelo SS3 "simple" y evaluar
#           dos HCRs durante 30 años de proyección:
#             HCR1 — F constante en Fmsy
#             HCR2 — Rampa HCR (media reciente del SS3)
#
# Estructura:
#   PASO 0  — Extraer parámetros clave del modelo SS3
#   PASO 1  — Visualizar las HCRs antes de correr el MSE
#   PARTE A — OpenMSE  (MSEtool)
#   PARTE B — FLR      (FLCore + FLasher + FLBRP + ss3om)
#
# Cambios respecto a v1:
#   - Pasos numerados con verificaciones intermedias
#   - Plot explícito de las HCRs antes de correr el MSE
#   - Fix: F → Fbar_m (evitar sobreescribir FALSE)
#   - Fix: SSB_Virgin → robusto a distintas versiones de SS3
#   - Fix: Ageis no existe → usar rep$accuage directamente
#   - Fix: sr_ss3 (dead code) eliminado
#   - Kobe plot creado (faltaba en v1)
#   - Comparación explícita SS3 vs FLR reference points
#   - nsim comentado con advertencia de precisión
# =============================================================================


# ── Instalación (solo primera vez) ───────────────────────────────────────────
# install.packages(c("r4ss", "here", "dplyr", "ggplot2", "patchwork",
#                    "tidyr", "ggrepel", "MSEtool"))
# install.packages(
#   c("FLCore", "FLasher", "FLBRP", "ggplotFL"),
#   repos = c(CRAN = "https://cloud.r-project.org/",
#             FLR  = "https://flr-project.org/R")
# )
# remotes::install_github("flr/ss3om")


# ── Paquetes ──────────────────────────────────────────────────────────────────
library(r4ss)
library(here)
library(dplyr)
library(ggplot2)
library(patchwork)
library(tidyr)
library(ggrepel)

# PARTE A
library(MSEtool)

# PARTE B
library(FLCore)
library(FLasher)
library(FLBRP)
library(ss3om)


# ── Rutas ─────────────────────────────────────────────────────────────────────
root_dir  <- here::here()
model_dir <- file.path(root_dir, "model_examples", "simple")
out_dir   <- file.path(root_dir, "fig", "MSE_simple")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)


# =============================================================================
# PASO 0 — Extraer parámetros clave del modelo SS3
# =============================================================================
# Antes de construir el OM, verificar qué entrega SS3.
# Estos parámetros alimentan directamente el OM de ambas partes.
#
# PREGUNTA: ¿por qué usamos los parámetros de SS3 como punto de partida
# en lugar de estimarlos independientemente para el MSE?

rep <- SS_output(dir        = model_dir,
                 verbose    = FALSE,
                 printstats = FALSE)

# ── Robusto a SS3_Virgin vs SSB_unfished según versión de SS3 ─────────────────
b0_label <- intersect(c("SSB_Virgin", "SSB_unfished"), rep$derived_quants$Label)[1]
if (is.na(b0_label)) stop("No se encontró label de B0 en derived_quants")

B0     <- rep$derived_quants |> filter(Label == b0_label)                        |> pull(Value)
Bcurr  <- rep$derived_quants |> filter(Label == paste0("SSB_", rep$endyr))       |> pull(Value)
Fmsy   <- rep$derived_quants |> filter(Label == "annF_MSY")                      |> pull(Value)
MSY    <- rep$derived_quants |> filter(Label == "Dead_Catch_MSY")                |> pull(Value)
h      <- rep$parameters     |> filter(Label == "SR_BH_steep")                   |> pull(Value)
sigmaR <- rep$parameters     |> filter(Label == "SR_sigmaR")                     |> pull(Value)
R0     <- exp(rep$parameters |> filter(Label == "SR_LN(R0)")                     |> pull(Value))

# Mortalidad natural — fallback robusto
M_val <- mean(rep$endgrowth$M, na.rm = TRUE)
if (!is.finite(M_val) || M_val <= 0)
  M_val <- rep$parameters |> filter(grepl("NatM", Label)) |> pull(Value) |> mean(na.rm = TRUE)
if (!is.finite(M_val) || M_val <= 0) M_val <- 0.2

end_yr <- rep$endyr
B40    <- 0.40 * B0
B20    <- 0.20 * B0
Btrig  <- 0.40 * B0   # umbral de activación HCR (= B40)

# ── Tabla resumen de parámetros del modelo ────────────────────────────────────
param_tab <- tibble::tibble(
  Parámetro  = c("B0 (SSB virgen)",
                 "Bcurr (SSB final)",
                 "Bcurr / B0",
                 "Fmsy",
                 "MSY",
                 "Steepness (h)",
                 "sigmaR",
                 "R0",
                 "M (promedio)",
                 "B40 = 0.4 · B0",
                 "B20 = 0.2 · B0"),
  Valor      = round(c(B0, Bcurr, Bcurr/B0, Fmsy, MSY, h, sigmaR, R0,
                       M_val, B40, B20), 4),
  Unidades   = c("t","t","adim","yr-1","t","adim","adim","reclutas","yr-1","t","t")
)

cat("\n=== Parámetros del modelo simple (SS3) ===\n")
print(param_tab)

# ── Captura media reciente (compartida PARTE A y B) ───────────────────────────
Ccurr <- rep$catch |>
  filter(Yr >= (end_yr - 2)) |>
  group_by(Yr) |>
  summarise(total = sum(Obs, na.rm = TRUE), .groups = "drop") |>
  pull(total) |>
  mean(na.rm = TRUE)

if (!is.finite(Ccurr) || Ccurr <= 0) {
  Ccurr <- 0.75 * MSY
  warning("Ccurr no extraíble de rep$catch — usando 0.75 * MSY")
}
message(sprintf("Ccurr = %.1f t  [referencia reciente — no usada como TAC en v2]", Ccurr))


# =============================================================================
# PASO 1 — Visualizar las HCRs antes de correr el MSE
# =============================================================================
# HCR1 — F constante en Fmsy (sin retroalimentación):
#   F(t) = Fmsy  independiente de B(t)
#   Agresiva: no reacciona cuando el stock cae
#
# HCR2 — Rampa lineal (con retroalimentación):
#   F(t) = Fmsy                              si B(t) >= Btrig (B40%)
#   F(t) = Fmsy * (B-Blim) / (Btrig-Blim)   si Blim <= B(t) < Btrig
#   F(t) = 0                                 si B(t) < Blim (B20%)
#   Precautoria: reduce F automáticamente cuando el stock declina
#
# PREGUNTA: ¿qué ventaja tiene la rampa frente a F constante cuando el stock
# está en la zona de precaución? ¿Qué coste tiene en captura media?

B_seq      <- seq(1, B0 * 1.1, length.out = 300)
Blim       <- B20
Btrig_rel  <- Btrig / B0    # = 0.40
Blim_rel   <- Blim  / B0    # = 0.20

hcr_df <- data.frame(
  B      = B_seq,
  F_HCR1 = Fmsy,
  F_HCR2 = ifelse(B_seq >= Btrig, Fmsy,
            ifelse(B_seq >= Blim,  Fmsy * (B_seq - Blim) / (Btrig - Blim), 0))
)

p_hcr <- ggplot(hcr_df, aes(x = B / B0)) +
  annotate("rect", xmin = 0,    xmax = 0.20, ymin = 0, ymax = Fmsy * 1.7,
           fill = "#FFCCCC", alpha = 0.4) +
  annotate("rect", xmin = 0.20, xmax = 0.40, ymin = 0, ymax = Fmsy * 1.7,
           fill = "#FFEECC", alpha = 0.4) +
  annotate("rect", xmin = 0.40, xmax = 1.10, ymin = 0, ymax = Fmsy * 1.7,
           fill = "#CCFFCC", alpha = 0.3) +
  annotate("text", x = 0.10, y = Fmsy * 1.55,
           label = "Zona\ncrítica",      size = 3, color = "red3") +
  annotate("text", x = 0.30, y = Fmsy * 1.55,
           label = "Zona de\nprecaución", size = 3, color = "goldenrod4") +
  annotate("text", x = 0.75, y = Fmsy * 1.55,
           label = "Zona\nsegura",       size = 3, color = "darkgreen") +
  # HCR1 — F constante (azul)
  geom_line(aes(y = F_HCR1), color = "#2166AC", linewidth = 1.2) +
  # HCR2 — Rampa (rojo)
  geom_line(aes(y = F_HCR2), color = "#D6604D", linewidth = 1.2) +
  geom_vline(xintercept = 0.40, linetype = "dotted", color = "grey50") +
  geom_vline(xintercept = 0.20, linetype = "dotted", color = "grey50") +
  annotate("text", x = 0.42, y = 0, label = "Btrig = B40%",
           color = "grey40", size = 3, hjust = 0, vjust = -0.3) +
  annotate("text", x = 0.22, y = 0, label = "Blim = B20%",
           color = "grey40", size = 3, hjust = 0, vjust = -0.3) +
  annotate("text", x = 1.05, y = Fmsy * 1.08,
           label = sprintf("HCR1: Fmsy = %.3f", Fmsy),
           color = "#2166AC", size = 3.2, hjust = 1) +
  annotate("text", x = 0.60, y = Fmsy * 0.55,
           label = "HCR2: Rampa",
           color = "#D6604D", size = 3.2, hjust = 0) +
  scale_x_continuous(limits = c(0, 1.1), labels = scales::percent_format()) +
  scale_y_continuous(limits = c(0, Fmsy * 1.7)) +
  labs(
    x        = "B / B0",
    y        = "Mortalidad por pesca (F)"
  ) +
  theme_bw(base_size = 12) +
  theme(panel.grid.minor = element_blank())

p_hcr
ggsave(file.path(out_dir, "PASO1_HCR_plot.png"),
       p_hcr, width = 9, height = 5, dpi = 150)
message("Guardado: PASO1_HCR_plot.png")


# =============================================================================
# PARTE A — OpenMSE (MSEtool)
# =============================================================================
# MSEtool implementa el OM con incertidumbre sobre parámetros biológicos
# (rangos en vez de valores puntuales). Esto refleja la incertidumbre de
# estimación del modelo de evaluación.
#
# PREGUNTA: ¿qué diferencia hay entre incertidumbre de parámetros (aquí)
# e incertidumbre de proceso (sigmaR)?

# ── A1. Crecimiento / morfometría ─────────────────────────────────────────────

# Edad máxima — usar directamente rep$accuage (más robusto que ageselex$Ageis)
age_max <- as.numeric(rep$accuage)
if (!is.finite(age_max) || age_max <= 0) age_max <- 40
message(sprintf("Edad máxima del modelo: %d años", age_max))

vb_pars  <- rep$parameters |> filter(grepl("L_at_Amin|L_at_Amax|VonBert_K", Label))
Linf_val <- vb_pars |> filter(grepl("L_at_Amax", Label)) |> pull(Value)
K_val    <- vb_pars |> filter(grepl("VonBert_K",  Label)) |> pull(Value)
if (length(Linf_val) == 0) Linf_val <- 60
if (length(K_val)    == 0) K_val    <- 0.2

lw_pars <- rep$parameters |> filter(grepl("Wtlen", Label))
a_lw <- if (nrow(lw_pars) >= 2) lw_pars$Value[1] else 0.01
b_lw <- if (nrow(lw_pars) >= 2) lw_pars$Value[2] else 3.0

mat_df  <- rep$endgrowth[, c("Len_Beg", "Len_Mat")]
mat_df  <- mat_df[!is.na(mat_df$Len_Mat) & !is.na(mat_df$Len_Beg), ]
L50_val <- tryCatch(approx(mat_df$Len_Mat, mat_df$Len_Beg, xout = 0.50)$y,
                    error = function(e) Linf_val * 0.5)
L95_val <- tryCatch(approx(mat_df$Len_Mat, mat_df$Len_Beg, xout = 0.95)$y,
                    error = function(e) Linf_val * 0.6)
if (is.na(L50_val)) L50_val <- Linf_val * 0.5
if (is.na(L95_val)) L95_val <- Linf_val * 0.6

cat(sprintf(
  "\nVon Bertalanffy: Linf = %.1f  K = %.3f  age_max = %d\n",
  Linf_val, K_val, age_max))
cat(sprintf("Madurez: L50 = %.1f  L95 = %.1f\n", L50_val, L95_val))


# ── A2. Objeto Stock ──────────────────────────────────────────────────────────
# Cada parámetro se define como rango [min, max] para reflejar incertidumbre.
# OpenMSE muestrea uniformemente dentro de cada rango.

stock_om <- new("Stock")
stock_om@Name        <- "Simple_SS3"
stock_om@Common_Name <- "Pesqueria Simple"
stock_om@Species     <- "sp_simple"
stock_om@maxage      <- as.numeric(age_max)
stock_om@M           <- c(M_val * 0.8, M_val * 1.2)
stock_om@Msd         <- c(0, 0)
stock_om@h           <- c(max(0.21, h - 0.1), min(0.99, h + 0.1))
stock_om@R0          <- R0
stock_om@SRrel       <- 1L
stock_om@Perr        <- c(sigmaR * 0.8, sigmaR * 1.2)
stock_om@AC          <- c(0, 0.3)
stock_om@Linf        <- c(Linf_val * 0.9, Linf_val * 1.1)
stock_om@K           <- c(K_val * 0.8, K_val * 1.2)
stock_om@t0          <- c(-0.1, -0.1)
stock_om@LenCV       <- c(0.1, 0.15)
stock_om@a           <- a_lw
stock_om@b           <- b_lw
stock_om@D           <- c(max(0.05, Bcurr/B0 - 0.10), min(0.95, Bcurr/B0 + 0.10))
stock_om@L50         <- c(L50_val * 0.9, L50_val * 1.1)
stock_om@L50_95      <- c(L95_val - L50_val, (L95_val - L50_val) * 1.2)

cat(sprintf("\nAgotamiento inicial D = [%.2f, %.2f]  (Bcurr/B0 = %.2f)\n",
            stock_om@D[1], stock_om@D[2], Bcurr/B0))


# ── A3. Flota, Obs, Imp ───────────────────────────────────────────────────────
fleet_om <- new("Fleet")
fleet_om@Name      <- "Flota_unica"
fleet_om@nyears    <- as.numeric(end_yr - rep$startyr + 1)
fleet_om@EffYears  <- c(rep$startyr, end_yr)
fleet_om@EffLower  <- c(0.01, 0.01)
fleet_om@EffUpper  <- c(1.00, 1.00)
fleet_om@Esd       <- c(0.1, 0.3)
fleet_om@qinc      <- c(0, 0)
fleet_om@qcv       <- c(0, 0.1)
sel_L50            <- Linf_val * 0.5
fleet_om@L5        <- c(sel_L50 * 0.7, sel_L50 * 0.9)
fleet_om@LFS       <- c(sel_L50,       sel_L50 * 1.1)
fleet_om@Vmaxlen   <- c(1, 1)
fleet_om@isRel     <- FALSE
obs_om <- Generic_Obs
imp_om <- Perfect_Imp


# ── A4. OM ────────────────────────────────────────────────────────────────────
OM_simple <- new("OM", Stock = stock_om, Fleet = fleet_om,
                 Obs = obs_om, Imp = imp_om)

# NOTA: nsim = 20 es suficiente para el ejercicio de clase.
# Para resultados robustos usar nsim >= 200
# (con nsim = 20, P(B > B40%) tiene resolución de 0.05)
OM_simple@nsim     <- 20L
OM_simple@proyears <- 30L
OM_simple@seed     <- 42L


# ── A5. MPs ───────────────────────────────────────────────────────────────────
# HCR1: FMSYref — MP nativo de MSEtool (F = Fmsy perfecto, sin retroalimentación)
# HCR2: Rampa lineal — F decrece proporcionalmente cuando B < Btrig
#
# La rampa usa Data@Depletion (B/B0 actual) para calcular f_mult en cada año.
# Data@MPrec = captura más reciente — usada como proxy de VB * Fmsy para escalar TAC.
#
# f_mult = 1                          si B/B0 >= Btrig_rel (0.40)
# f_mult = (B/B0 - Blim_rel) /
#          (Btrig_rel - Blim_rel)     si Blim_rel <= B/B0 < Btrig_rel
# f_mult = 0                          si B/B0 < Blim_rel (0.20)

local({
  .Btrig_rel <- Btrig_rel
  .Blim_rel  <- Blim_rel

  Ramp_MP <<- function(x, Data, reps = 1, ...) {
    Rec <- new("Rec")

    # Depletion (B/B0) — el nombre del slot varía entre versiones de MSEtool:
    # >= 2.3: "Depletion" / anteriores: "Dep"
    dep <- tryCatch({
      sn <- slotNames(Data)
      if ("Depletion" %in% sn) Data@Depletion[x]
      else if ("Dep"        %in% sn) Data@Dep[x]
      else 0.5   # fallback conservador: asumir stock en zona segura
    }, error = function(e) 0.5)

    f_mult <- ifelse(dep >= .Btrig_rel, 1.0,
              ifelse(dep >= .Blim_rel,
                     (dep - .Blim_rel) / (.Btrig_rel - .Blim_rel),
                     0.0))

    # Captura de referencia — MPrec si existe, sino última fila de Cat
    cat_ref <- tryCatch(
      Data@MPrec[x],
      error = function(e) Data@Cat[x, ncol(Data@Cat)]
    )

    Rec@TAC <- rep(max(0, f_mult * cat_ref), reps)
    return(Rec)
  }
})
class(Ramp_MP) <- "MP"
cat(sprintf("\nHCR2 (Rampa): Btrig = B%.0f%%  Blim = B%.0f%%\n",
            Btrig_rel * 100, Blim_rel * 100))


# ── A6. Correr MSE ────────────────────────────────────────────────────────────
cat("\nCorriendo OpenMSE...\n")
mse_result <- runMSE(OM  = OM_simple,
                     MPs = c("FMSYref", "Ramp_MP"),
                     silent = FALSE)

# API MSEtool >= 3.x: runMSE() puede devolver Hist en el primer paso
if (is(mse_result, "Hist")) {
  Hist_obj   <- mse_result
  mse_result <- runMSE(Hist_obj, MPs = c("FMSYref", "Ramp_MP"))
}
stopifnot(is(mse_result, "MSE"))
cat(sprintf("MSE completado: %d sims x %d años x %d MPs\n",
            mse_result@nsim, mse_result@proyears, length(mse_result@MPs)))


# ── A7. Métricas ──────────────────────────────────────────────────────────────
B40_OM  <- B40

# Detectar dimensión de MPs en el array (varía entre versiones de MSEtool)
ssb_dims <- dim(mse_result@SSB)
nMP_mse  <- length(mse_result@MPs)
mp_axis  <- which(ssb_dims == nMP_mse)[1]

get_mp <- function(arr3d, mp_idx) {
  if (mp_axis == 3L) arr3d[, , mp_idx] else arr3d[, mp_idx, ]
}

P_B40_Fmsy  <- mean(get_mp(mse_result@SSB,   1) > B40_OM, na.rm = TRUE)
P_B40_Ramp  <- mean(get_mp(mse_result@SSB,   2) > B40_OM, na.rm = TRUE)
C_mean_Fmsy <- mean(get_mp(mse_result@Catch, 1),          na.rm = TRUE)
C_mean_Ramp <- mean(get_mp(mse_result@Catch, 2),          na.rm = TRUE)

cat(sprintf(
  "\nResultados OpenMSE:\n  HCR1 (F cte): P(B>B40%%) = %.2f  Captura media = %.0f t\n",
  P_B40_Fmsy, C_mean_Fmsy))
cat(sprintf(
  "  HCR2 (Rampa): P(B>B40%%) = %.2f  Captura media = %.0f t\n",
  P_B40_Ramp, C_mean_Ramp))

# PREGUNTA: ¿cuál HCR cumple el criterio P(B > B40%) >= 0.60?
# ¿Cómo cambia el resultado si aumentas nsim a 200?


# ── A8. Gráficos OpenMSE ──────────────────────────────────────────────────────
png(file.path(out_dir, "A_openMSE_summary.png"), width = 10, height = 7,
    units = "in", res = 150)
plot(mse_result)
dev.off()

# Histórico SS3 para superposición
hist_ssb_om <- rep$derived_quants |>
  dplyr::filter(grepl("^SSB_[0-9]{4}$", Label)) |>
  dplyr::mutate(Yr  = as.integer(sub("SSB_", "", Label)),
                val = Value / B0) |>
  dplyr::filter(!is.na(Yr), Yr >= rep$startyr, Yr <= end_yr) |>
  dplyr::arrange(Yr)

hist_catch_om <- rep$catch |>
  dplyr::group_by(Yr) |>
  dplyr::summarise(val = sum(Obs, na.rm = TRUE), .groups = "drop") |>
  dplyr::filter(Yr >= rep$startyr, Yr <= end_yr)

proj_yrs_om <- (end_yr + 1):(end_yr + OM_simple@proyears)
vline_om    <- end_yr + 0.5
x_hist_min  <- min(hist_ssb_om$Yr)
n_worm      <- 40
col_mp      <- c("FMSYref" = "#2166AC", "Rampa HCR" = "#D6604D")

build_worm_df <- function(arr3d, mp_idx, mp_name, B0_ref, scale = TRUE) {
  mat <- get_mp(arr3d, mp_idx)
  if (scale) mat <- mat / B0_ref
  pyr <- proj_yrs_om
  qt  <- t(apply(mat, 2, quantile, probs = c(0.10, 0.25, 0.50, 0.75, 0.90),
                 na.rm = TRUE))
  qt_df <- as.data.frame(qt)
  names(qt_df) <- c("q10", "q25", "q50", "q75", "q90")
  qt_df$Yr <- pyr; qt_df$MP <- mp_name
  traj_df  <- do.call(rbind, lapply(seq_len(min(n_worm, nrow(mat))), function(i) {
    data.frame(Yr = pyr, val = mat[i, ], sim = i, MP = mp_name)
  }))
  list(qt = qt_df, traj = traj_df)
}

wF <- build_worm_df(mse_result@SSB, 1, "FMSYref",          B40_OM / 0.40)
wC <- build_worm_df(mse_result@SSB, 2, "Rampa HCR", B40_OM / 0.40)
qt_ssb_om   <- rbind(wF$qt,   wC$qt)
traj_ssb_om <- rbind(wF$traj, wC$traj)

p_worm_om <- ggplot() +
  geom_line(data = hist_ssb_om, aes(x = Yr, y = val),
            color = "black", linewidth = 1.1) +
  geom_line(data = traj_ssb_om,
            aes(x = Yr, y = val, group = sim, color = MP),
            alpha = 0.10, linewidth = 0.30) +
  geom_ribbon(data = qt_ssb_om,
              aes(x = Yr, ymin = q10, ymax = q90, fill = MP), alpha = 0.15) +
  geom_ribbon(data = qt_ssb_om,
              aes(x = Yr, ymin = q25, ymax = q75, fill = MP), alpha = 0.25) +
  geom_line(data = qt_ssb_om,
            aes(x = Yr, y = q50, color = MP), linewidth = 1) +
  geom_vline(xintercept = vline_om, linetype = "dotted", color = "gray50") +
  geom_hline(yintercept = 0.40, linetype = "dashed",
             color = "forestgreen", linewidth = 0.8) +
  geom_hline(yintercept = 0.20, linetype = "dashed",
             color = "red", linewidth = 0.8) +
  annotate("text", x = x_hist_min, y = 0.42,
           label = "B40%", color = "forestgreen", size = 3.2, hjust = 0) +
  annotate("text", x = x_hist_min, y = 0.22,
           label = "B20%", color = "red",         size = 3.2, hjust = 0) +
  facet_wrap(~MP) +
  scale_color_manual(values = col_mp) +
  scale_fill_manual(values  = col_mp) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Año", y = "SSB / B0") +
  theme_bw(base_size = 11) +
  theme(legend.position = "none", panel.grid.minor = element_blank(),
        strip.background = element_rect(fill = "gray92"))

ggsave(file.path(out_dir, "A_worm_SSB.png"),
       p_worm_om, width = 12, height = 5, dpi = 150)
message("Guardado: A_worm_SSB.png")


# Worm Catch
build_catch_df <- function(arr3d, mp_idx, mp_name) {
  mat <- get_mp(arr3d, mp_idx)
  pyr <- proj_yrs_om
  qt  <- t(apply(mat, 2, quantile, probs = c(0.10, 0.25, 0.50, 0.75, 0.90),
                 na.rm = TRUE))
  qt_df <- as.data.frame(qt)
  names(qt_df) <- c("q10", "q25", "q50", "q75", "q90")
  qt_df$Yr <- pyr; qt_df$MP <- mp_name
  traj_df  <- do.call(rbind, lapply(seq_len(min(n_worm, nrow(mat))), function(i) {
    data.frame(Yr = pyr, val = mat[i, ], sim = i, MP = mp_name)
  }))
  list(qt = qt_df, traj = traj_df)
}

cF <- build_catch_df(mse_result@Catch, 1, "FMSYref")
cC <- build_catch_df(mse_result@Catch, 2, "Rampa HCR")
qt_cat_om   <- rbind(cF$qt, cC$qt)
traj_cat_om <- rbind(cF$traj, cC$traj)

p_worm_catch <- ggplot() +
  geom_line(data = hist_catch_om, aes(x = Yr, y = val / 1e3),
            color = "black", linewidth = 1.1) +
  geom_line(data = traj_cat_om,
            aes(x = Yr, y = val / 1e3, group = sim, color = MP),
            alpha = 0.10, linewidth = 0.30) +
  geom_ribbon(data = qt_cat_om,
              aes(x = Yr, ymin = q10 / 1e3, ymax = q90 / 1e3, fill = MP),
              alpha = 0.15) +
  geom_ribbon(data = qt_cat_om,
              aes(x = Yr, ymin = q25 / 1e3, ymax = q75 / 1e3, fill = MP),
              alpha = 0.25) +
  geom_line(data = qt_cat_om,
            aes(x = Yr, y = q50 / 1e3, color = MP), linewidth = 1) +
  geom_vline(xintercept = vline_om, linetype = "dotted", color = "gray50") +
  geom_hline(yintercept = MSY / 1e3, linetype = "dashed",
             color = "forestgreen", linewidth = 0.8) +
  annotate("text", x = x_hist_min, y = MSY / 1e3 * 1.04,
           label = "MSY (SS3)", color = "forestgreen", size = 3.2, hjust = 0) +
  facet_wrap(~MP) +
  scale_color_manual(values = col_mp) +
  scale_fill_manual(values  = col_mp) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Año", y = "Captura (miles t)") +
  theme_bw(base_size = 11) +
  theme(legend.position = "none", panel.grid.minor = element_blank(),
        strip.background = element_rect(fill = "gray92"))

ggsave(file.path(out_dir, "A_worm_Catch.png"),
       p_worm_catch, width = 12, height = 5, dpi = 150)

# P(B > B40%) por año
prob_yr <- function(arr3d, mp_idx, mp_name, threshold) {
  mat <- get_mp(arr3d, mp_idx)
  data.frame(Yr   = proj_yrs_om,
             prob = apply(mat > threshold, 2, mean, na.rm = TRUE),
             MP   = mp_name)
}

df_prob <- rbind(
  prob_yr(mse_result@SSB, 1, "FMSYref",          B40_OM),
  prob_yr(mse_result@SSB, 2, "Rampa HCR", B40_OM)
)

p_prob <- ggplot(df_prob, aes(x = Yr, y = prob, color = MP)) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0.60, linetype = "dashed", color = "gray40") +
  annotate("text", x = proj_yrs_om[1], y = 0.63,
           label = "Objetivo P = 0.60", color = "gray40", size = 3.2, hjust = 0) +
  scale_color_manual(values = c("FMSYref" = "#2166AC",
                                "Rampa HCR" = "#D6604D")) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = "Año", y = "P(SSB > B40%)", color = "HCR") +
  theme_bw(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())

ggsave(file.path(out_dir, "A_prob_B40.png"),
       p_prob, width = 9, height = 5, dpi = 150)
message("Guardado: A_prob_B40.png")


# ── A8f. Panel tipo plotAdvice — OpenMSE ──────────────────────────────────────
# Equivalente al B_plotAdvice.png de FLR:
# 4 paneles: SSB/Bmsy, F/Fmsy, Captura, Reclutamiento
# Negro = historia SS3 | ribbons = proyección por HCR
#
# Bmsy de referencia: desde derived_quants de SS3 (independiente de FLR/FLBRP)
# F histórica: suma de flotas en rep$timeseries
# Reclutamiento proyectado: no disponible en MSEtool → solo historia SS3

Bmsy_ss3 <- rep$derived_quants |>
  dplyr::filter(Label == "SSB_MSY") |> pull(Value)
if (length(Bmsy_ss3) == 0 || !is.finite(Bmsy_ss3)) Bmsy_ss3 <- B0 * 0.327

# Referencias biológicas en escala Bmsy_ss3
Blim_ss3 <- B20 / Bmsy_ss3   # = 0.20 * B0 / Bmsy
Bpa_ss3  <- B40 / Bmsy_ss3   # = 0.40 * B0 / Bmsy = Btrig / Bmsy

# ── Histórico SS3 en escala relativa ─────────────────────────────────────────

hist_ssb_bm <- data.frame(
  Yr  = hist_ssb_om$Yr,
  q50 = hist_ssb_om$val * B0 / Bmsy_ss3   # hist_ssb_om = SSB/B0 → * B0/Bmsy
)

# F total histórica / Fmsy
f_cols <- grep("^F:_", names(rep$timeseries), value = TRUE)
hist_F_bm <- rep$timeseries |>
  dplyr::filter(Yr >= rep$startyr, Yr <= end_yr) |>
  dplyr::mutate(F_total = rowSums(dplyr::across(dplyr::all_of(f_cols)),
                                   na.rm = TRUE)) |>
  dplyr::select(Yr, q50 = F_total) |>
  dplyr::mutate(q50 = q50 / Fmsy)

# Reclutamiento histórico
hist_rec_om <- rep$timeseries |>
  dplyr::filter(Yr >= rep$startyr, Yr <= end_yr) |>
  dplyr::select(Yr, q50 = Recruit_0)

# ── Proyección OpenMSE ────────────────────────────────────────────────────────

# SSB/Bmsy proyectada
build_worm_bm <- function(arr3d, mp_idx, mp_name) {
  mat <- get_mp(arr3d, mp_idx) / Bmsy_ss3
  qt  <- t(apply(mat, 2, quantile, probs = c(.10,.25,.50,.75,.90), na.rm = TRUE))
  qt_df <- as.data.frame(qt)
  names(qt_df) <- c("q10","q25","q50","q75","q90")
  qt_df$Yr <- proj_yrs_om; qt_df$MP <- mp_name
  qt_df
}

df_ssb_bm <- rbind(build_worm_bm(mse_result@SSB, 1, "FMSYref"),
                   build_worm_bm(mse_result@SSB, 2, "Rampa HCR"))

# F/Fmsy proyectada — slot @F_FMSY disponible en MSEtool >= 2.x
build_worm_ff <- function(mse, mp_idx, mp_name) {
  tryCatch({
    mat <- get_mp(mse@F_FMSY, mp_idx)
    qt  <- t(apply(mat, 2, quantile, probs = c(.10,.25,.50,.75,.90), na.rm = TRUE))
    qt_df <- as.data.frame(qt); names(qt_df) <- c("q10","q25","q50","q75","q90")
    qt_df$Yr <- proj_yrs_om; qt_df$MP <- mp_name
    qt_df
  }, error = function(e) NULL)
}

df_F_om <- rbind(build_worm_ff(mse_result, 1, "FMSYref"),
                 build_worm_ff(mse_result, 2, "Rampa HCR"))

# ── Helper base_traj (reutiliza la función de PARTE B si ya está definida) ────
# Se define localmente para evitar dependencia del orden de ejecución

base_traj_om <- function(df_proj, hist_df, ylab_txt, reflines = NULL) {
  p <- ggplot() +
    geom_ribbon(data = df_proj,
                aes(x = Yr, ymin = q10, ymax = q90, fill = MP), alpha = 0.12) +
    geom_ribbon(data = df_proj,
                aes(x = Yr, ymin = q25, ymax = q75, fill = MP), alpha = 0.25) +
    geom_line(data = df_proj,
              aes(x = Yr, y = q50, color = MP), linewidth = 0.9) +
    geom_line(data = hist_df,
              aes(x = Yr, y = q50), color = "black", linewidth = 1.1) +
    geom_vline(xintercept = end_yr + 0.5, linetype = "dotted", color = "gray60") +
    scale_fill_manual(values  = col_mp) +
    scale_color_manual(values = col_mp) +
    labs(x = NULL, y = ylab_txt, fill = NULL, color = NULL) +
    theme_bw(base_size = 11) +
    theme(legend.position = "none", panel.grid.minor = element_blank())
  if (!is.null(reflines)) p <- p + reflines
  p
}

# Panel 1: SSB / Bmsy
p_ssb_om <- base_traj_om(
  df_ssb_bm, hist_ssb_bm, "SSB / Bmsy",
  reflines = list(
    geom_hline(yintercept = 1.0,      linetype = "dashed",  
               color = "forestgreen", 
               linewidth = 0.7),
    geom_hline(yintercept = Bpa_ss3,  linetype = "dotdash", 
               color = "goldenrod",  
               linewidth = 0.7),
    geom_hline(yintercept = Blim_ss3, linetype = "dashed",  
               color = "red",         
               linewidth = 0.7),
    annotate("text", x = min(hist_ssb_bm$Yr), y = 1.04,
             label = "Bmsy", color = "forestgreen", size = 3, hjust = 0),
    annotate("text", x = min(hist_ssb_bm$Yr), y = Bpa_ss3 + 0.04,
             label = "Bpa",  color = "goldenrod",   size = 3, hjust = 0),
    annotate("text", x = min(hist_ssb_bm$Yr), y = Blim_ss3 + 0.04,
             label = "Blim", color = "red",         size = 3, hjust = 0)
  )
)

# Panel 2: F / Fmsy
p_F_om <- if (!is.null(df_F_om)) {
  base_traj_om(
    df_F_om, hist_F_bm, "F / Fmsy",
    reflines = list(
      geom_hline(yintercept = 1.0, linetype = "dashed",
                 color = "forestgreen", linewidth = 0.7),
      annotate("text", x = min(hist_F_bm$Yr), y = 1.05,
               label = "Fmsy", color = "forestgreen", size = 3, hjust = 0)
    )
  )
} else {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5,
             label = "F/Fmsy no disponible\nen esta versión de MSEtool",
             size = 4.5, color = "grey40", hjust = 0.5) +
    theme_void()
}

# Panel 3: Captura (t)
df_cat_bm <- rbind(cF$qt, cC$qt)   # ya construidos en A8b

p_cat_om <- base_traj_om(
  df_cat_bm,
  data.frame(Yr = hist_catch_om$Yr, q50 = hist_catch_om$val),
  "Captura (t)",
  reflines = list(
    geom_hline(yintercept = MSY, linetype = "dashed",
               color = "forestgreen", linewidth = 0.7),
    annotate("text", x = min(hist_catch_om$Yr), y = MSY * 1.05,
             label = "MSY (SS3)", color = "forestgreen", size = 3, hjust = 0)
  )
)

# Panel 4: Reclutamiento proyectado desde S-R Beverton-Holt (SS3) × SSB proyectado
# OpenMSE no expone rec directamente → se calcula R = BH(SSB_proj)
# con banda de incertidumbre ±1.96·sigmaR en escala log
#
# BH S-R (convención SS3):
# R = (4 · h · R0 · SSB) / (B0·(1−h) + SSB·(5h−1))

bh_rec <- function(ssb, h_val, R0_val, B0_val) {
  pmax(0, (4 * h_val * R0_val * ssb) /
            (B0_val * (1 - h_val) + ssb * (5 * h_val - 1)))
}

build_rec_bh <- function(arr3d, mp_idx, mp_name) {
  ssb_mat <- get_mp(arr3d, mp_idx)          # [nsim × proyears]
  rec_mat2 <- apply(ssb_mat, c(1, 2), bh_rec,
                    h_val = h, R0_val = R0, B0_val = B0)  # [nsim × proyears]
  qt <- t(apply(rec_mat2, 2, quantile,
                probs = c(.10, .25, .50, .75, .90), na.rm = TRUE))
  qt_df <- as.data.frame(qt)
  names(qt_df) <- c("q10", "q25", "q50", "q75", "q90")
  qt_df$Yr <- proj_yrs_om; qt_df$MP <- mp_name
  qt_df
}

df_rec_bh <- rbind(build_rec_bh(mse_result@SSB, 1, "FMSYref"),
                   build_rec_bh(mse_result@SSB, 2, "Rampa HCR"))

p_rec_om <- base_traj_om(
  df_rec_bh, hist_rec_om, "Reclutamiento (N)",
  reflines = NULL
) +
  labs(caption = "Proyección: R = BH(SSB proyectado) · parámetros SS3")

# Panel combinado
p_advice_om <- (p_ssb_om + p_F_om + p_cat_om + p_rec_om) +
  plot_layout(ncol = 2) +
  plot_annotation(
    title    = "OpenMSE — Stock status: histórico (SS3) + proyección MSE",
    theme = theme(plot.title    = element_text(size = 13, face = "bold"))
  )

p_advice_om
ggsave(file.path(out_dir, "A_plotAdvice_om.png"),
       p_advice_om, width = 13, height = 9, dpi = 150)
message("Guardado: A_plotAdvice_om.png")


# ── A9. Métricas completas OpenMSE — paralelas a FLR ─────────────────────────
# Calcula las mismas 6 métricas que compute_perf_df() de PARTE B.
# Bmsy_ss3 ya definido en A8f.

compute_perf_om <- function(mse, mp_idx, hcr_name,
                            B40, Bmsy, Fmsy_v, MSY_v, burn_in = 5) {
  n_yrs  <- mse@proyears
  perf_i <- (burn_in + 1):n_yrs

  B_mat <- get_mp(mse@SSB,   mp_idx)[, perf_i]  # [nsim × años post burn-in]
  C_mat <- get_mp(mse@Catch, mp_idx)[, perf_i]

  # F/Fmsy — disponible en MSEtool >= 2.x como slot @F_FMSY
  F_mat <- tryCatch(
    get_mp(mse@F_FMSY, mp_idx)[, perf_i],
    error = function(e) {
      message("F_FMSY no disponible — F/Fmsy = NA")
      NULL
    }
  )

  n_s <- nrow(B_mat)

  data.frame(
    HCR      = hcr_name,
    sim      = seq_len(n_s),
    F_Fmsy   = if (!is.null(F_mat))
                 apply(F_mat, 1, median, na.rm = TRUE)
               else rep(NA_real_, n_s),
    B_Bmsy   = apply(B_mat / Bmsy,  1, median, na.rm = TRUE),
    C_MSY    = apply(C_mat / MSY_v, 1, median, na.rm = TRUE),
    AAV      = sapply(seq_len(n_s), function(i) {
                 c_i <- C_mat[i, ]
                 mean(abs(diff(c_i)) / pmax(c_i[-length(c_i)], 1e-6),
                      na.rm = TRUE)
               }),
    P_Blim   = apply(B_mat < 0.25 * Bmsy, 1, mean, na.rm = TRUE),
    P_80Bmsy = apply(B_mat > 0.8 * Bmsy,  1, mean, na.rm = TRUE)
  )
}

perf_om_Fc  <- compute_perf_om(mse_result, 1, "F constante",
                                B40_OM, Bmsy_ss3, Fmsy, MSY)
perf_om_Cc  <- compute_perf_om(mse_result, 2, "Rampa HCR",
                                B40_OM, Bmsy_ss3, Fmsy, MSY)
perf_om_all <- bind_rows(perf_om_Fc, perf_om_Cc)


# ── A9b. Boxplots OpenMSE (mismo estilo que FLR) ──────────────────────────────
perf_om_long <- perf_om_all |>
  pivot_longer(cols = c(F_Fmsy, B_Bmsy, C_MSY, AAV, P_Blim, P_80Bmsy),
               names_to = "stat", values_to = "value") |>
  mutate(stat = factor(stat,
                       levels = c("F_Fmsy","B_Bmsy","C_MSY","AAV","P_Blim","P_80Bmsy"),
                       labels = c("F / Fmsy","B / Bmsy","Catch / MSY",
                                  "AAV (capturas)","P(B < Blim)","P(B > 0.8·Bmsy)")))

targets_om <- data.frame(
  stat = c("F / Fmsy","B / Bmsy","Catch / MSY",
           "AAV (capturas)","P(B < Blim)","P(B > 0.8·Bmsy)"),
  tgt  = c(1.0, 1.0, 1.0,  NA,   0.05, 0.8),
  lim  = c(NA,  0.25, 0.95, 0.30, NA,   NA)
)

p_bp_om <- ggplot(perf_om_long, aes(x = HCR, y = value, fill = HCR)) +
  geom_boxplot(width = 0.5, outlier.size = 0.6, outlier.alpha = 0.5) +
  geom_hline(data = targets_om |> filter(!is.na(tgt)),
             aes(yintercept = tgt), linetype = "dashed",
             color = "forestgreen", linewidth = 0.7) +
  geom_hline(data = targets_om |> filter(!is.na(lim)),
             aes(yintercept = lim), linetype = "dashed",
             color = "red", linewidth = 0.7) +
  facet_wrap(~stat, scales = "free_y", ncol = 3) +
  scale_fill_manual(values = col_mp) +
  labs(title    = "Performance OpenMSE — comparación de HCRs",
      x = NULL, y = "Métrica", fill = "HCR") +
  theme_bw(base_size = 11) +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(),
        legend.position = "bottom", panel.grid.minor = element_blank(),
        strip.background = element_rect(fill = "gray92"))

ggsave(file.path(out_dir, "A_performance_BP.png"),
       p_bp_om, width = 12, height = 8, dpi = 150)
message("Guardado: A_performance_BP.png")


# ── A9c. Comparación directa OpenMSE vs FLR ───────────────────────────────────
# Se ejecuta DESPUÉS de PARTE B (los objetos perf_Fc/perf_Ramp deben existir).
# Combinar ambos frameworks en un único boxplot para comparación directa.
# NOTA: llamar este bloque al final del script, tras completar PARTE B.

build_comparison_plot <- function(perf_om, perf_flr_Fc, perf_flr_Cc) {
  stats_cols <- c("F_Fmsy","B_Bmsy","C_MSY","AAV","P_Blim","P_80Bmsy")
  stat_labels <- c("F / Fmsy","B / Bmsy","Catch / MSY",
                   "AAV (capturas)","P(B < Blim)","P(B > 0.8·Bmsy)")

  flr_all <- bind_rows(perf_flr_Fc, perf_flr_Cc) |>
    mutate(Framework = "FLR")
  om_all  <- perf_om |>
    mutate(Framework = "OpenMSE")

  comp <- bind_rows(flr_all, om_all) |>
    pivot_longer(cols = all_of(stats_cols),
                 names_to = "stat", values_to = "value") |>
    mutate(
      stat = factor(stat, levels = stats_cols, labels = stat_labels),
      HCR_FW = paste0(sub(" \\(.*", "", HCR), "\n", Framework)
    )

  targets_c <- data.frame(
    stat = stat_labels,
    tgt  = c(1.0, 1.0, 1.0,  NA,   0.05, 0.8),
    lim  = c(NA,  0.25, 0.95, 0.30, NA,   NA)
  )

  ggplot(comp, aes(x = HCR_FW, y = value, fill = Framework)) +
    geom_boxplot(width = 0.55, outlier.size = 0.5, outlier.alpha = 0.4,
                 aes(color = HCR)) +
    geom_hline(data = targets_c |> filter(!is.na(tgt)),
               aes(yintercept = tgt), linetype = "dashed",
               color = "forestgreen", linewidth = 0.6) +
    geom_hline(data = targets_c |> filter(!is.na(lim)),
               aes(yintercept = lim), linetype = "dashed",
               color = "red", linewidth = 0.6) +
    facet_wrap(~stat, scales = "free_y", ncol = 3) +
    scale_fill_manual(values  = c("OpenMSE" = "#CCEEFF", "FLR" = "#FFE0CC")) +
    scale_color_manual(values = c("F constante" = "#2166AC",
                                  "Rampa HCR" = "#D6604D"),
                       guide  = "none") +
    labs(
          x = NULL, y = "Métrica", fill = "Framework") +
    theme_bw(base_size = 11) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank(),
          strip.background = element_rect(fill = "gray92"),
          axis.text.x = element_text(size = 8))
}


# =============================================================================
# PARTE B — FLR (FLCore + FLasher + FLBRP + ss3om)
# =============================================================================
# FLR lee directamente el modelo SS3 via ss3om y calcula los puntos de
# referencia con FLBRP. Las proyecciones se hacen con fwd() de FLasher.
#
# PREGUNTA: ¿en qué se diferencia el OM de OpenMSE del de FLR?
# ¿Cuál tiene más control sobre la estructura poblacional?

# ── B1. FLStock desde SS3 ────────────────────────────────────────────────────
cat("\nCargando FLStock desde SS3...\n")
stk <- ss3om::readFLSss3(model_dir)
stk <- simplify(stk)
stk@m.spwn[]       <- 0
stk@harvest.spwn[] <- 0

# Relación stock-recluta ajustada con FLBRP (Beverton-Holt)
# NOTA: usamos fmle() sobre el FLStock — más robusto que readFLSRss3()
#       que puede no estar disponible en todas las versiones de ss3om
sr_fit <- fmle(as.FLSR(stk, model = "bevholt"))


# ── B2. Puntos de referencia FLBRP ───────────────────────────────────────────
cat("Calculando puntos de referencia FLR...\n")
brp_obj  <- brp(FLBRP(stk, sr = sr_fit))
Fmsy_flr <- c(refpts(brp_obj)["msy",    "harvest"])
Bmsy_flr <- c(refpts(brp_obj)["msy",    "ssb"])
MSY_flr  <- c(refpts(brp_obj)["msy",    "yield"])
B0_flr   <- c(refpts(brp_obj)["virgin", "ssb"])
B40_flr  <- 0.40 * B0_flr
Blim_flr <- 0.25 * Bmsy_flr
Bpa_flr  <- 0.50 * Bmsy_flr


# =============================================================================
# PASO F — Comparar puntos de referencia SS3 vs FLR
# =============================================================================
# Los dos frameworks estiman los mismos puntos de referencia pero parten
# de supuestos distintos. Entender las diferencias es clave para interpretar
# los resultados del MSE.
#
# SS3: puntos de referencia por perfil de F sobre el modelo ajustado completo
# FLR: puntos de referencia por brp() sobre S-R ajustada con BH via FMLE
#
# PREGUNTA: ¿por qué difieren B0_ss3 y B0_flr?
# ¿Qué implicación tiene para la interpretación de B/Bmsy?

refpts_comp <- tibble::tibble(
  Parámetro  = c("B0",  "Bmsy", "Fmsy", "MSY"),
  SS3        = round(c(B0, B0 * 0.327, Fmsy, MSY), 1),   # Bmsy/B0 = 0.327 del modelo
  FLR        = round(c(B0_flr, Bmsy_flr, Fmsy_flr, MSY_flr), 1),
  Dif_pct    = round((c(B0_flr, Bmsy_flr, Fmsy_flr, MSY_flr) -
                       c(B0, B0 * 0.327, Fmsy, MSY)) /
                      c(B0, B0 * 0.327, Fmsy, MSY) * 100, 1)
)

cat("\n=== Comparación puntos de referencia SS3 vs FLR ===\n")
print(refpts_comp)
cat("\nNota: diferencias > 10% merecen investigación.\n")
cat("Causa más común: diferente forma de la S-R (BH vs. otros) o sigma_R.\n")


# ── B3. Configurar proyección ─────────────────────────────────────────────────
n_sim    <- 20    # aumentar a 200+ para producción
n_years  <- 30
proj_yrs <- (end_yr + 1):(end_yr + n_years)

stk_proj <- stf(stk, nyears = n_years)
hist_yrs <- as.numeric(dimnames(stk)$year)

hist_ssb_rel  <- data.frame(Yr = hist_yrs,
                            q50 = as.numeric(ssb(stk))   / Bmsy_flr,
                            tipo = "SS3 historico")
hist_F_rel    <- data.frame(Yr = hist_yrs,
                            q50 = as.numeric(fbar(stk))  / Fmsy_flr,
                            tipo = "SS3 historico")
hist_catch_df <- data.frame(Yr = hist_yrs,
                            q50 = as.numeric(catch(stk)),
                            tipo = "SS3 historico")
hist_rec_df   <- data.frame(Yr = hist_yrs,
                            q50 = as.numeric(rec(stk)),
                            tipo = "SS3 historico")

# Desvíos de reclutamiento lognormales (corrección Jensen: media = 1 sin sesgo)
set.seed(42)
rec_devs <- rlnorm(n_sim * n_years,
                   meanlog = -0.5 * sigmaR^2,
                   sdlog   = sigmaR)
rec_mat  <- matrix(rec_devs, nrow = n_years, ncol = n_sim)


# ── B4. Función MSE FLR ───────────────────────────────────────────────────────
# Acepta Fval (HCR1) o Cval (HCR2) — no ambos.
# Devuelve SSB, Catch, Fbar y Rec para cada sim x año.

run_flr_mse <- function(stk_base, sr, Fval = NULL, Cval = NULL,
                        proj_yrs, rec_mat, n_sim) {
  n_yrs   <- length(proj_yrs)
  rec_age <- as.character(dims(stk_base)$min)

  stk_iter <- propagate(stk_base, n_sim)

  res_arr <- array(NA, dim = c(1, n_yrs, 1, 1, 1, n_sim))
  for (i in seq_len(n_sim)) res_arr[1, , 1, 1, 1, i] <- log(rec_mat[, i])

  res_flq <- FLQuant(
    res_arr,
    dimnames = list(age    = rec_age,
                    year   = as.character(proj_yrs),
                    unit   = "unique", season = "all",
                    area   = "unique",
                    iter   = as.character(seq_len(n_sim)))
  )

  if (!is.null(Fval)) {
    ctrl <- fwdControl(data.frame(year = proj_yrs, quant = "fbar",  value = Fval))
  } else {
    ctrl <- fwdControl(data.frame(year = proj_yrs, quant = "catch", value = Cval))
  }

  stk_out  <- fwd(stk_iter, sr = sr_fit, residuals = res_flq, control = ctrl)

  ssb_mat   <- matrix(as.numeric(ssb(stk_out)[,  ac(proj_yrs)]), nrow = n_yrs, ncol = n_sim)
  cat_mat   <- matrix(as.numeric(catch(stk_out)[, ac(proj_yrs)]), nrow = n_yrs, ncol = n_sim)
  fbar_mat  <- matrix(as.numeric(fbar(stk_out)[,  ac(proj_yrs)]), nrow = n_yrs, ncol = n_sim)
  rec_pmat  <- matrix(as.numeric(rec(stk_out)[,   ac(proj_yrs)]), nrow = n_yrs, ncol = n_sim)

  list(SSB = ssb_mat, Catch = cat_mat, Fbar = fbar_mat, Rec = rec_pmat,
       years = proj_yrs, B0 = B0_flr)
}


# ── B5. Correr MSE ────────────────────────────────────────────────────────────
cat("\nCorriendo FLR MSE — HCR1 (F = Fmsy)...\n")
res_Fconst <- run_flr_mse(stk_base = stk_proj, sr = sr_fit,
                           Fval     = Fmsy_flr,
                           proj_yrs = proj_yrs,
                           rec_mat  = rec_mat, n_sim = n_sim)

# ── Función MSE FLR con rampa — loop por simulación ──────────────────────────
# fwdControl con columna iter no funciona en todas las versiones de FLasher.
# Solución robusta: proyectar cada simulación de forma independiente.
# stk_base tiene 1 iter; se copia fresca para cada sim → sin conflictos.
# Con n_sim = 20 y n_years = 30: ~600 llamadas a fwd(), < 1 minuto.

run_flr_mse_ramp <- function(stk_base, sr, proj_yrs, rec_mat, n_sim,
                              Fmsy_r, Btrig_abs, Blim_abs) {
  n_yrs   <- length(proj_yrs)
  rec_age <- as.character(dims(stk_base)$min)

  ssb_mat  <- matrix(NA, nrow = n_yrs, ncol = n_sim)
  cat_mat  <- matrix(NA, nrow = n_yrs, ncol = n_sim)
  fbar_mat <- matrix(NA, nrow = n_yrs, ncol = n_sim)
  rec_pmat <- matrix(NA, nrow = n_yrs, ncol = n_sim)

  for (sim_i in seq_len(n_sim)) {
    stk_sim <- stk_base   # copia fresca — 1 iter

    for (y in seq_along(proj_yrs)) {
      yr      <- proj_yrs[y]
      prev_yr <- if (y == 1) proj_yrs[1] - 1 else proj_yrs[y - 1]

      # SSB del año anterior para esta simulación
      curr_ssb <- c(ssb(stk_sim)[, ac(prev_yr)])

      # Ramp F
      f_t <- max(1e-6,
               ifelse(curr_ssb >= Btrig_abs, Fmsy_r,
               ifelse(curr_ssb >= Blim_abs,
                      Fmsy_r * (curr_ssb - Blim_abs) / (Btrig_abs - Blim_abs),
                      0)))

      # Residual de reclutamiento — escalar para esta sim y año
      res_flq <- FLQuant(
        log(rec_mat[y, sim_i]),
        dimnames = list(age    = rec_age,
                        year   = ac(yr),
                        unit   = "unique", season = "all",
                        area   = "unique", iter   = "1")
      )

      ctrl <- fwdControl(data.frame(year = yr, quant = "fbar", value = f_t))
      stk_sim <- fwd(stk_sim, sr = sr, residuals = res_flq, control = ctrl)
    }

    ssb_mat[,  sim_i] <- c(ssb(stk_sim)[,  ac(proj_yrs)])
    cat_mat[,  sim_i] <- c(catch(stk_sim)[, ac(proj_yrs)])
    fbar_mat[, sim_i] <- c(fbar(stk_sim)[,  ac(proj_yrs)])
    rec_pmat[, sim_i] <- c(rec(stk_sim)[,   ac(proj_yrs)])

    if (sim_i %% 5 == 0)
      cat(sprintf("  sim %d / %d completada\n", sim_i, n_sim))
  }

  list(SSB = ssb_mat, Catch = cat_mat, Fbar = fbar_mat, Rec = rec_pmat,
       years = proj_yrs, B0 = B0_flr)
}

cat("Corriendo FLR MSE — HCR2 (Rampa HCR)...\n")
res_Ramp <- run_flr_mse_ramp(stk_base  = stk_proj, sr = sr_fit,
                              proj_yrs  = proj_yrs,
                              rec_mat   = rec_mat,  n_sim = n_sim,
                              Fmsy_r    = Fmsy_flr,
                              Btrig_abs = B40_flr,
                              Blim_abs  = 0.25 * Bmsy_flr)


# ── B6. Métricas de desempeño ─────────────────────────────────────────────────
compute_metrics <- function(res, B40, burn_in = 5) {
  B <- res$SSB[(burn_in + 1):nrow(res$SSB), ]
  C <- res$Catch[(burn_in + 1):nrow(res$Catch), ]
  list(
    P_B40        = mean(B > B40, na.rm = TRUE),
    P_collapse   = mean(B < 0.1 * B40, na.rm = TRUE),
    mean_catch   = mean(C, na.rm = TRUE),
    median_catch = median(C, na.rm = TRUE),
    AAV          = mean(abs(apply(C, 2, diff)) /
                        pmax(C[-nrow(C), ], 1e-6), na.rm = TRUE)
  )
}

met_Fc <- compute_metrics(res_Fconst, B40_flr)
met_Ramp <- compute_metrics(res_Ramp, B40_flr)


# ── B7. Tabla resumen ─────────────────────────────────────────────────────────
tabla_metrics <- data.frame(
  HCR           = c("F constante (Fmsy)",
                    "Rampa HCR"),
  P_B40         = round(c(met_Fc$P_B40,      met_Ramp$P_B40),     2),
  P_colapso     = round(c(met_Fc$P_collapse, met_Ramp$P_collapse), 3),
  Captura_media = round(c(met_Fc$mean_catch, met_Ramp$mean_catch), 0),
  AAV           = round(c(met_Fc$AAV,        met_Ramp$AAV),        3),
  Cumple_B40    = c(met_Fc$P_B40 >= 0.6, met_Ramp$P_B40 >= 0.6)
)
cat("\n=== Tabla de métricas de desempeño (FLR) ===\n")
print(tabla_metrics)


# =============================================================================
# B8. GRÁFICOS FLR — estilo Winker/GFCM ShortCut MSE
# =============================================================================

col_hcr  <- c("F constante"       = "#2166AC",
               "Rampa HCR" = "#D6604D")
vline_yr <- end_yr + 0.5

# Función de cuantiles por año
qtraj <- function(mat, years, scale = 1) {
  rel <- mat / scale
  data.frame(Yr  = years,
             q10 = apply(rel, 1, quantile, 0.10, na.rm = TRUE),
             q25 = apply(rel, 1, quantile, 0.25, na.rm = TRUE),
             q50 = apply(rel, 1, quantile, 0.50, na.rm = TRUE),
             q75 = apply(rel, 1, quantile, 0.75, na.rm = TRUE),
             q90 = apply(rel, 1, quantile, 0.90, na.rm = TRUE))
}

df_ssb   <- bind_rows(qtraj(res_Fconst$SSB,   proj_yrs, Bmsy_flr) |> mutate(HCR = "F constante"),
                      qtraj(res_Ramp$SSB,   proj_yrs, Bmsy_flr) |> mutate(HCR = "Rampa HCR"))
df_F     <- bind_rows(qtraj(res_Fconst$Fbar,  proj_yrs, Fmsy_flr) |> mutate(HCR = "F constante"),
                      qtraj(res_Ramp$Fbar,  proj_yrs, Fmsy_flr) |> mutate(HCR = "Rampa HCR"))
df_catch <- bind_rows(qtraj(res_Fconst$Catch, proj_yrs)            |> mutate(HCR = "F constante"),
                      qtraj(res_Ramp$Catch, proj_yrs)            |> mutate(HCR = "Rampa HCR"))
df_rec   <- bind_rows(qtraj(res_Fconst$Rec,   proj_yrs)            |> mutate(HCR = "F constante"),
                      qtraj(res_Ramp$Rec,   proj_yrs)            |> mutate(HCR = "Rampa HCR"))

# Helper: ribbon + mediana + histórico
base_traj <- function(df_proj, hist_df, ylab_txt, reflines = NULL) {
  p <- ggplot() +
    geom_ribbon(data = df_proj,
                aes(x = Yr, ymin = q10, ymax = q90, fill = HCR), alpha = 0.12) +
    geom_ribbon(data = df_proj,
                aes(x = Yr, ymin = q25, ymax = q75, fill = HCR), alpha = 0.25) +
    geom_line(data = df_proj,
              aes(x = Yr, y = q50, color = HCR), linewidth = 0.9) +
    geom_line(data = hist_df,
              aes(x = Yr, y = q50), color = "black", linewidth = 1.1) +
    geom_vline(xintercept = vline_yr, linetype = "dotted", color = "gray60") +
    scale_fill_manual(values  = col_hcr) +
    scale_color_manual(values = col_hcr) +
    labs(x = NULL, y = ylab_txt, fill = NULL, color = NULL) +
    theme_bw(base_size = 11) +
    theme(legend.position = "none", panel.grid.minor = element_blank())
  if (!is.null(reflines)) p <- p + reflines
  p
}

p_ssb_flr <- base_traj(
  df_ssb, hist_ssb_rel, "SSB / Bmsy",
  reflines = list(
    geom_hline(yintercept = 1.0, linetype = "dashed",
               color = "forestgreen", linewidth = 0.7),
    geom_hline(yintercept = Bpa_flr  / Bmsy_flr, linetype = "dotdash",
               color = "goldenrod", linewidth = 0.7),
    geom_hline(yintercept = Blim_flr / Bmsy_flr, linetype = "dashed",
               color = "red", linewidth = 0.7),
    annotate("text", x = min(hist_yrs), y = 1.03,
             label = "Bmsy", color = "forestgreen", size = 3, hjust = 0),
    annotate("text", x = min(hist_yrs), y = Bpa_flr  / Bmsy_flr + 0.03,
             label = "Bpa",  color = "goldenrod",   size = 3, hjust = 0),
    annotate("text", x = min(hist_yrs), y = Blim_flr / Bmsy_flr + 0.03,
             label = "Blim", color = "red",         size = 3, hjust = 0)
  )
)

p_F_flr <- base_traj(
  df_F, hist_F_rel, "F / Fmsy",
  reflines = list(
    geom_hline(yintercept = 1.0, linetype = "dashed",
               color = "forestgreen", linewidth = 0.7),
    annotate("text", x = min(hist_yrs), y = 1.05,
             label = "Fmsy", color = "forestgreen", size = 3, hjust = 0)
  )
)

p_catch_flr <- base_traj(df_catch, hist_catch_df, "Captura (t)") +
  geom_hline(yintercept = MSY_flr, linetype = "dashed",
             color = "forestgreen", linewidth = 0.7) +
  annotate("text", x = min(hist_yrs), y = MSY_flr * 1.04,
           label = "MSY (FLR)", color = "forestgreen", size = 3, hjust = 0)

p_rec_flr <- base_traj(df_rec, hist_rec_df, "Reclutamiento (N)")

p_advice <- (p_ssb_flr + p_F_flr + p_catch_flr + p_rec_flr) +
  plot_layout(ncol = 2) +
  plot_annotation(
    title    = "FLR — Stock status: histórico (SS3) + proyección MSE",
    theme = theme(plot.title    = element_text(size = 13, face = "bold"))
  )

ggsave(file.path(out_dir, "B_plotAdvice.png"),
       p_advice, width = 13, height = 9, dpi = 150)
message("Guardado: B_plotAdvice.png")


# ── B8b. Performance boxplots ─────────────────────────────────────────────────
burn_in  <- 5
perf_idx <- (burn_in + 1):n_years

compute_perf_df <- function(res, hcr_name, Bmsy, Fmsy_r, MSY_r, Blim, Bpa) {
  B_m    <- res$SSB[perf_idx, ]       # renombrado para evitar sobreescribir F/FALSE
  Fbar_m <- res$Fbar[perf_idx, ]
  C_m    <- res$Catch[perf_idx, ]
  n_s    <- ncol(B_m)
  data.frame(
    HCR      = hcr_name,
    sim      = seq_len(n_s),
    F_Fmsy   = apply(Fbar_m / Fmsy_r, 2, median, na.rm = TRUE),
    B_Bmsy   = apply(B_m    / Bmsy,   2, median, na.rm = TRUE),
    C_MSY    = apply(C_m    / MSY_r,  2, median, na.rm = TRUE),
    AAV      = apply(abs(apply(C_m, 2, diff)) /
                     pmax(C_m[-nrow(C_m), ], 1e-6),
                     2, mean, na.rm = TRUE),
    P_Blim   = apply(B_m < Blim,         2, mean, na.rm = TRUE),
    P_80Bmsy = apply(B_m > 0.8 * Bmsy,   2, mean, na.rm = TRUE)
  )
}

perf_Fc  <- compute_perf_df(res_Fconst, "F constante",
                             Bmsy_flr, Fmsy_flr, MSY_flr, Blim_flr, Bpa_flr)
perf_Ramp  <- compute_perf_df(res_Ramp, "Rampa HCR",
                             Bmsy_flr, Fmsy_flr, MSY_flr, Blim_flr, Bpa_flr)
perf_all <- bind_rows(perf_Fc, perf_Ramp)

perf_long <- perf_all |>
  pivot_longer(cols = c(F_Fmsy, B_Bmsy, C_MSY, AAV, P_Blim, P_80Bmsy),
               names_to = "stat", values_to = "value") |>
  mutate(stat = factor(stat,
                       levels = c("F_Fmsy","B_Bmsy","C_MSY","AAV","P_Blim","P_80Bmsy"),
                       labels = c("F / Fmsy","B / Bmsy","Catch / MSY",
                                  "AAV (capturas)","P(B < Blim)","P(B > 0.8·Bmsy)")))

targets <- data.frame(
  stat = c("F / Fmsy","B / Bmsy","Catch / MSY",
           "AAV (capturas)","P(B < Blim)","P(B > 0.8·Bmsy)"),
  tgt  = c(1.0, 1.0, 1.0,  NA,   0.05, 0.8),
  lim  = c(NA,  0.25, 0.95, 0.30, NA,   NA)
)

p_bp <- ggplot(perf_long, aes(x = HCR, y = value, fill = HCR)) +
  geom_boxplot(width = 0.5, outlier.size = 0.6, outlier.alpha = 0.5) +
  geom_hline(data = targets |> filter(!is.na(tgt)),
             aes(yintercept = tgt), linetype = "dashed",
             color = "forestgreen", linewidth = 0.7) +
  geom_hline(data = targets |> filter(!is.na(lim)),
             aes(yintercept = lim), linetype = "dashed",
             color = "red", linewidth = 0.7) +
  facet_wrap(~stat, scales = "free_y", ncol = 3) +
  scale_fill_manual(values = col_hcr) +
  labs(title    = "Performance — comparación de HCRs",
        x = NULL, y = "Métrica", fill = "HCR") +
  theme_bw(base_size = 11) +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(),
        legend.position = "bottom", panel.grid.minor = element_blank(),
        strip.background = element_rect(fill = "gray92"))

ggsave(file.path(out_dir, "B_performance_BP.png"),
       p_bp, width = 12, height = 8, dpi = 150)
message("Guardado: B_performance_BP.png")


# ── B8c. Kobe plot ────────────────────────────────────────────────────────────
# Trayectoria mediana en espacio B/Bmsy x F/Fmsy, coloreada por año

kobe_df <- bind_rows(
  data.frame(
    HCR    = "F constante",
    Year   = proj_yrs,
    B_Bmsy = apply(res_Fconst$SSB,  1, median, na.rm = TRUE) / Bmsy_flr,
    F_Fmsy = apply(res_Fconst$Fbar, 1, median, na.rm = TRUE) / Fmsy_flr
  ),
  data.frame(
    HCR    = "Rampa HCR",
    Year   = proj_yrs,
    B_Bmsy = apply(res_Ramp$SSB,  1, median, na.rm = TRUE) / Bmsy_flr,
    F_Fmsy = apply(res_Ramp$Fbar, 1, median, na.rm = TRUE) / Fmsy_flr
  )
)

# Punto de inicio (año final histórico)
kobe_start <- data.frame(
  HCR    = c("F constante", "Rampa HCR"),
  B_Bmsy = as.numeric(ssb(stk)[, ac(end_yr)]) / Bmsy_flr,
  F_Fmsy = as.numeric(fbar(stk)[, ac(end_yr)]) / Fmsy_flr,
  Year   = end_yr,
  label  = as.character(end_yr)
)

kobe_ends <- kobe_df |>
  group_by(HCR) |>
  slice_tail(n = 1) |>
  mutate(label = as.character(Year))

p_kobe <- ggplot() +
  # Cuadrantes Kobe
  annotate("rect", xmin = 0,   xmax = 1, ymin = 0,   ymax = 1,
           fill = "#FFC300", alpha = 0.25) +   # overfished + overfishing
  annotate("rect", xmin = 1,   xmax = Inf, ymin = 0, ymax = 1,
           fill = "#2ECC71", alpha = 0.20) +   # safe
  annotate("rect", xmin = 0,   xmax = 1, ymin = 1,   ymax = Inf,
           fill = "#E74C3C", alpha = 0.20) +   # critical
  annotate("rect", xmin = 1,   xmax = Inf, ymin = 1, ymax = Inf,
           fill = "#F39C12", alpha = 0.15) +   # overfishing only
  # Líneas de referencia
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey50") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "grey50") +
  # Trayectorias medianas
  geom_path(data = kobe_df,
            aes(x = B_Bmsy, y = F_Fmsy, color = HCR, group = HCR),
            linewidth = 1.0, arrow = arrow(length = unit(0.25, "cm"),
                                            type = "open", ends = "last")) +
  # Puntos de inicio y fin
  geom_point(data = kobe_start, aes(x = B_Bmsy, y = F_Fmsy), shape = 21,
             size = 4, fill = "white", color = "black", stroke = 1.2) +
  geom_point(data = kobe_ends, aes(x = B_Bmsy, y = F_Fmsy, color = HCR),
             size = 4, shape = 16) +
  ggrepel::geom_text_repel(data = bind_rows(kobe_start |> rename(color = HCR),
                                             kobe_ends  |> rename(color = HCR)),
                           aes(x = B_Bmsy, y = F_Fmsy, label = label, color = color),
                           size = 3, show.legend = FALSE) +
  scale_color_manual(values = col_hcr) +
  scale_x_continuous(limits = c(0, NA)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(
    title    = "Kobe plot — trayectoria mediana de proyección",
    x        = "B / Bmsy",
    y        = "F / Fmsy",
    color    = "HCR"
  ) +
  theme_bw(base_size = 12) +
  theme(legend.position  = "bottom",
        panel.grid.minor = element_blank())

p_kobe
ggsave(file.path(out_dir, "B_kobe_plot.png"),
       p_kobe, width = 8, height = 7, dpi = 150)
message("Guardado: B_kobe_plot.png")

# PREGUNTA: ¿en cuál cuadrante del Kobe empieza la proyección?
# ¿Ambas HCRs llevan el stock al cuadrante verde? ¿En cuántos años?


# ── B8d. Trade-off rendimiento / conservación ─────────────────────────────────
hcr1_label <- "F constante\n(Fmsy)"
hcr2_label <- "Rampa HCR\n(con retroalimentación)"

df_tradeoff <- data.frame(
  HCR           = c(hcr1_label, hcr2_label),
  P_B40         = c(met_Fc$P_B40,     met_Ramp$P_B40),
  Captura_media = c(met_Fc$mean_catch, met_Ramp$mean_catch) / 1e3
)
color_tradeoff <- setNames(c("#2166AC", "#D6604D"), c(hcr1_label, hcr2_label))

p_tradeoff <- ggplot(df_tradeoff,
                     aes(x = Captura_media, y = P_B40, color = HCR, label = HCR)) +
  geom_point(size = 6) +
  ggrepel::geom_text_repel(size = 3.5, show.legend = FALSE, box.padding = 0.6) +
  geom_hline(yintercept = 0.60, linetype = "dashed", color = "gray40") +
  annotate("text", x = min(df_tradeoff$Captura_media), y = 0.63,
           label = "Objetivo: P(B > B40%) = 0.60",
           color = "gray40", size = 3.2, hjust = 0) +
  scale_color_manual(values = color_tradeoff) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(title    = "Trade-off: rendimiento vs. conservación",
       x        = "Captura media (miles de t)",
       y        = "P(SSB > B40%)",
       color    = NULL) +
  theme_bw(base_size = 12) +
  theme(legend.position = "none")

ggsave(file.path(out_dir, "B_tradeoff.png"),
       p_tradeoff, width = 7, height = 5, dpi = 150)
message("Guardado: B_tradeoff.png")

# PREGUNTA FINAL: compara P_B40 entre OpenMSE (PARTE A) y FLR (PARTE B).
# ¿Son similares? ¿A qué atribuirías las diferencias si las hay?


# =============================================================================
# COMPARACIÓN FINAL — OpenMSE vs FLR (mismas métricas)
# =============================================================================
# Requiere que perf_Fc y perf_Ramp (FLR) ya existan.
# perf_om_all (OpenMSE) se calculó en sección A9.

p_comp_fw <- build_comparison_plot(perf_om_all, perf_Fc, perf_Ramp)
p_comp_fw

ggsave(file.path(out_dir, "comp_OpenMSE_vs_FLR.png"),
       p_comp_fw, width = 13, height = 8, dpi = 150)
message("Guardado: comp_OpenMSE_vs_FLR.png")

# PREGUNTA: ¿Las métricas son similares entre OpenMSE y FLR para cada HCR?
# ¿En qué métrica divergen más? ¿A qué lo atribuyes?
# (Pista: diferencia en Bmsy de referencia y en la S-R utilizada)


# ── B9. Guardar resultados ─────────────────────────────────────────────────────
save(res_Fconst, res_Ramp,
     tabla_metrics, perf_Fc, perf_Ramp,
     perf_om_all,
     B0_flr, B40_flr, Bmsy_flr, Fmsy_flr, MSY_flr,
     Blim_flr, Bpa_flr, refpts_comp,
     met_Fc, met_Ramp, Ccurr,
     file = file.path(model_dir, "MSE_results.RData"))


# ── Resumen final ─────────────────────────────────────────────────────────────
message("\n=== Script completado. Outputs en: ", out_dir, " ===")
message("  PASO1_HCR_plot.png        — visualización de las HCRs")
message("  A_worm_SSB.png            — worm plot SSB (OpenMSE)")
message("  A_worm_Catch.png          — worm plot capturas (OpenMSE)")
message("  A_prob_B40.png            — P(B > B40%) por año (OpenMSE)")
message("  A_performance_BP.png      — boxplots 6 métricas (OpenMSE)")
message("  B_plotAdvice.png          — panel 4 variables (FLR)")
message("  B_performance_BP.png      — boxplots 6 métricas (FLR)")
message("  B_kobe_plot.png           — Kobe plot trayectoria (FLR)")
message("  B_tradeoff.png            — trade-off rendimiento/conservación (FLR)")
message("  comp_OpenMSE_vs_FLR.png   — comparación directa ambos frameworks")
