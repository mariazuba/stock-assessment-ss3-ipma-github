# ============================================================
# Diagnósticos del modelo SS3
# Curso SS3 — IEO/CSIC 2026
# ============================================================

library(r4ss)
library(ss3diags)
library(here)

# Define los path

modelo_dir <- here::here("model_examples", "simple")
exe        <- "ss3"          # ejecutable dentro de modelo_dir
fig_dir    <- here("fig")

# Ejecutar solo si el modelo no tiene ejecutable.
#r4ss::get_ss3_exe(dir = modelo_dir)

# En Windows normalmente:
# exe <- "ss3.exe"

# En Linux/Mac normalmente:
# exe <- "ss3"


# ---- Correr modelo -----------------------------------------

r4ss::run(
  dir             = modelo_dir,
  exe             = exe,
  skipfinished    = FALSE,
  show_in_console = TRUE
)

replist <- SS_output(dir = modelo_dir)

# ---- metricas de Convergencia ------------------------------------------

grad_val  <- round(replist$maximum_gradient_component, 5)
npar_val  <- as.numeric(replist$N_estimated_parameters[1])
aic_val   <- round(2 * npar_val + 2 * replist$likelihoods_used["TOTAL", "values"], 1)

# ---- Residuos ----------------------------------------------

SSplotIndices(replist, subplots = 2)       # ajuste obs vs esperado de los índices de abundancia
SSplotIndices(replist, subplots = 3)       # residuos temporales de los índices
SSplotComps(replist, subplots = 1)         # burbujas de Pearson para composiciones de tallas
SSplotJABBAres(replist, "age")             # residuos JABBA para composiciones de edad
SSplotJABBAres(replist, "cpue")            # residuos JABBA para índices de abundancia (CPUE)
SSplotRunstest(replist, subplots = "cpue")  # runs test — detecta autocorrelación en residuos de tallas

# ---- Perfil de verosimilitud (R0) --------------------------

profile_dir <- here("model_examples",  # directorio de trabajo para el perfil de verosimilitud de R0
                    "simple", 
                    "profile_R0")
dir.create(profile_dir, 
           showWarnings = FALSE, 
           recursive = TRUE)      # crea directorio si no existe

archivos <- c("data.ss",
              "forecast.ss",
              "starter.ss")                           # archivos base necesarios (sin control, se copia aparte)

file.copy(file.path(modelo_dir, archivos),
          file.path(profile_dir, archivos),
          overwrite = TRUE)                           # copia archivos base al directorio del perfil

file.copy(file.path(modelo_dir, "control.ss_new"),
          file.path(profile_dir, "control.ss_new"),
          overwrite = TRUE)                           # copia control actualizado (.ss_new) como base del perfil


# Ejecutar solo si profile_dir no tiene ejecutable:
# r4ss::get_ss3_exe(dir = profile_dir)

starter                 <- SS_readstarter(file.path(profile_dir,  # lee starter.ss del directorio del perfil
                                                    "starter.ss"))
starter$ctlfile         <- "control_modified.ss"                    # apunta al control que será modificado en cada paso del perfil
starter$init_values_src <- 0                                        # valores iniciales desde control file (no desde .par)
starter$prior_like      <- 1                                        # incluye verosimilitud de priors en el perfil
SS_writestarter(starter, dir = profile_dir, overwrite = TRUE)       # escribe starter.ss modificado

R0_vec <- seq(8.0, 11.0, by = 0.25)                      # fijarse  en el rango según parámetros en .ctl

profile <- profile(
  dir           = profile_dir,
  exe           = exe,
  masterctlfile = "control.ss_new",
  newctlfile    = "control_modified.ss",
  string        = "SR_LN(R0)",
  profilevec    = R0_vec
)

prof_models  <- SSgetoutput(dirvec = profile_dir,
                            keyvec = 1:length(R0_vec),
                            getcovar = FALSE)
prof_summary <- SSsummarize(prof_models)

Base    <- SS_output(dir = modelo_dir, covar = FALSE, verbose = FALSE)
R0_base <- round(Base$parameters$Value[grep("SR_LN.R0.", Base$parameters$Label)], 2)

if (!dir.exists(fig_dir)) dir.create(fig_dir)

png(file.path(fig_dir, "profile_R0_total.png"), width = 7, height = 4.5, res = 300, units = "in")
SSplotProfile(prof_summary,
              profile.string = "R0",
              profile.label  = expression(log(italic(R)[0])),
              add_cutoff     = TRUE,
              cutoff_prob    = 0.95)
abline(v = R0_base, lty = 2, col = "red")
dev.off()

png(file.path(fig_dir, "profile_R0_piner3.png"), width = 7, height = 4.5, res = 300, units = "in")
PinerPlot(prof_summary,
          profile.string = "R0",
          component      = "Length_like",
          main           = "Contribución por flota — tallas",
          add_cutoff     = TRUE,
          cutoff_prob    = 0.95)
abline(v = R0_base, lty = 2, col = "red")
dev.off()

# ---- Retrospectivo -----------------------------------------

retro(
  dir          = modelo_dir,
  oldsubdir    = "",
  newsubdir    = "Retrospective",
  years        = 0:-5,
  exe          = exe,
  extras       = "-nox",
  skipfinished = FALSE
)

retroModels <- SSgetoutput(
  dirvec = here("model_examples", 
                "simple",
                "Retrospective",
                paste0("retro", 0:-5))
)

retroSummary <- SSsummarize(retroModels)

png(file.path(fig_dir, "retrospectivo.png"), width = 7, height = 4.5, res = 300, units = "in")
SSplotRetro(retroSummary,
            add          = TRUE,
            forecast     = FALSE,
            legend       = TRUE,
            verbose      = FALSE,
            subplots     = "F",
            legendlabels = paste("Peel", 0:5))
dev.off()

# saca valor  por metodos
r4ss::SSmohnsrho(retroSummary)


# ---- Hindcast ----------------------------------------------

par(mfrow = c(1, 2), mar = c(5, 4, 2, 1))
hci0 <- SSplotHCxval(retroSummary, add = TRUE, verbose = FALSE, legendcex = 0.7)

# ---- Jitter ------------------------------------------------

jitter_dir <- here("model_examples", "simple", "jitter")           # directorio de trabajo para jitter
plots_dir  <- here("model_examples", "simple", "jitter", "plots")  # directorio para guardar figuras

dir.create(jitter_dir, showWarnings = FALSE, recursive = TRUE)     # crea directorio jitter si no existe
dir.create(plots_dir,  showWarnings = FALSE, recursive = TRUE)     # crea directorio de figuras si no existe

archivos <- c("starter.ss",
              "forecast.ss", 
              "ss3.par",
              "control.ss",
              "data.ss")             # archivos necesarios del modelo base

file.copy(file.path(modelo_dir, archivos),
          file.path(jitter_dir, archivos),
          overwrite = TRUE)        # copia archivos del modelo base al directorio jitter

# Ejecutar solo si jitter_dir no tiene ejecutable:
#r4ss::get_ss3_exe(dir = jitter_dir)

starter <- SS_readstarter(file.path(jitter_dir, "starter.ss"))  # lee archivo starter.ss
starter$init_values_src <- 1                                     # indica que los valores iniciales vienen del .par
starter$jitter_fraction  <- 0.1                                  # fracción de perturbación aleatoria sobre parámetros (10%)
SS_writestarter(starter, dir = jitter_dir, overwrite = TRUE)     # escribe starter.ss modificado en directorio jitter

Njitter <- 10  #para  asesoría 100-200

# run jittering

jit.likes <- jitter(
  dir             = jitter_dir,
  Njitter         = Njitter,
  jitter_fraction = 0.1,
  init_values_src = 1,
  exe             = exe,
  extras          = "-nox",
  skipfinished    = FALSE
)

witch_j       <- SSgetoutput(keyvec = 1:Njitter, 
                             getcomp = FALSE, 
                             dirvec = jitter_dir, 
                             getcovar = FALSE)  # lee salidas de cada corrida jitter (sin composiciones ni covarianzas)
witch_j_valid <- witch_j[sapply(witch_j, length) > 1]  # filtra corridas que convergieron (descarta salidas vacías o fallidas)

witch_j_summary <- SSsummarize(witch_j_valid)

n_valid <- length(witch_j_valid)

png(file.path(plots_dir, "Jittering_results.png"), 
    width = 960, height = 960)
par(mfrow = c(2,2), mai = c(.6,.6,.3,.2), mex = .5)
plot(1:n_valid,
     witch_j_summary$likelihoods[witch_j_summary$likelihoods$Label == "TOTAL", 1:n_valid],
     ylab = "LL", xlab = "T jitter",
     ylim = c(0, max(na.omit(jit.likes)) * 1.05))
mtext(side = 3, line = 0, "Jittering")
abline(h = Base$likelihoods_used[1,1], col = 2)
SSplotComparisons(witch_j_summary, subplots = c(2, 8, 18),
                  pch = "", legend = FALSE, lwd = 1, new = FALSE,
                  plotdir = plots_dir, ylimAdj = 1)
mtext(outer = TRUE, side = 3, line = -2.5, "Jitter results")
dev.off()

jitter.min <- which(
  witch_j_summary$likelihoods[witch_j_summary$likelihoods$Label == "TOTAL", 1:n_valid] ==
    min(na.omit(jit.likes))
)
cat("LL mínimo jitter:", min(na.omit(jit.likes)), "\n")
cat("LL modelo base:  ", Base$likelihoods_used[1,1], "\n")
cat("Runs en mínimo:  ", length(jitter.min), "\n")

# ---- Tabla resumen de diagnósticos -------------------------

# RMSE de tallas (extrae valor "Combined")
rmse_len <- SSplotJABBAres(replist, "len", 
                           plot = T)
rmse_val <- round(rmse_len$RMSE.perc[rmse_len$indices == "Combined"], 1)

# MASE del hindcast
hcxval   <- SSplotHCxval(retroSummary, plot = FALSE)
mase_val <- round(mean(hcxval$MASE, na.rm = TRUE), 2)

# Rho de Mohn (última fila = rho combinado)
rho_tab  <- SSmohnsrho(retroSummary)
rho_ssb  <- round(rho_tab$SSB, 2)
rho_f    <- round(rho_tab$F,   2)

# Métricas de verosimilitud

like_tot  <- round(replist$likelihoods_used["TOTAL",       "values"], 1)
like_surv <- round(replist$likelihoods_used["Survey",      "values"], 1)
like_len  <- round(replist$likelihoods_used["Length_comp", "values"], 1)

# Construir data frame
diag_table <- data.frame(
  Metrica = c(
    "Gradiente final",
    "N parámetros",
    "AIC",
    "Verosimilitud total",
    "Verosim. crucero",
    "Verosim. tallas",
    "RMSE tallas (%)",
    "MASE",
    "Rho SSB",
    "Rho F"
  ),
  Valor = c(
    grad_val, npar_val, aic_val,
    like_tot, like_surv, like_len,
    rmse_val, mase_val, rho_ssb, rho_f
  ),
  Interpretacion = c(
    ifelse(grad_val  < 0.001, "✓ Convergencia OK (< 0.001)", "✗ Revisar convergencia"),
    "—",
    "Menor = mejor ajuste relativo",
    "—",
    "Componente índices",
    "Componente composiciones",
    ifelse(rmse_val  < 20,  "✓ < 20% — ajuste satisfactorio",
           ifelse(rmse_val  < 30,  "⚠ 20–30% — ajuste aceptable",
                  "✗ > 30% — revisar modelo")),
    ifelse(mase_val  < 1,   "✓ < 1 — buena capacidad predictiva",
           "✗ > 1 — modelo no adecuado"),
    ifelse(abs(rho_ssb) < 0.30, "✓ |ρ| < 0.30 — sin sesgo retrospectivo",
           "✗ |ρ| > 0.30 — sesgo retrospectivo"),
    ifelse(abs(rho_f)   < 0.30, "✓ |ρ| < 0.30 — F estable",
           "✗ |ρ| > 0.30 — F con sesgo")
  )
)
print(diag_table)
write.csv(diag_table, file.path(fig_dir, "diagnosticos_resumen.csv"), row.names = FALSE)



