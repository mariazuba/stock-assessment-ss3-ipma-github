# =============================================================
# diagnostico2.R para hacer diagnosticos comparativos
# Análisis retrospectivo — modelos simple, simple_long, simple_with_discard
# =============================================================
library(r4ss)
library(ss3diags)
library(here)
library(dplyr)

# ---- Paths --------------------------------------------------
dir_simple         <- here::here("model_examples", "simple")
dir_simple_long    <- here::here("model_examples", "simple_long")
dir_simple_discard <- here::here("model_examples", "simple_with_discard")

modelos <- list(
  simple         = dir_simple,
  simple_long    = dir_simple_long,
  simple_discard = dir_simple_discard
)

# Ejecutar solo si los modelos no tienen ejecutable
r4ss::get_ss3_exe(dir = dir_simple)
r4ss::get_ss3_exe(dir = dir_simple_long)
r4ss::get_ss3_exe(dir = dir_simple_discard)

# En Windows: exe <- "ss3.exe"
# En Mac/Linux: exe <- "ss3"
exe <- "ss3"

# ---- 0. Correr modelos base ---------------------------------
for (nm in names(modelos)) {
  message("Corriendo modelo: ", nm)
  r4ss::run(
    dir             = modelos[[nm]],
    exe             = exe,
    skipfinished    = FALSE,
    show_in_console = TRUE
  )
}

# ---- 1. Correr análisis retrospectivo -----------------------
for (nm in names(modelos)) {
  message("Corriendo retro: ", nm)
  r4ss::retro(
    dir          = modelos[[nm]],
    oldsubdir    = "",
    newsubdir    = "Retrospective",
    years        = 0:-5,
    exe          = exe,
    extras       = "-nox",
    skipfinished = FALSE
  )
}

# ---- 2. Leer outputs ----------------------------------------
retroModels_simple  <- SSgetoutput(
  dirvec = file.path(dir_simple,         "Retrospective", paste0("retro", 0:-5))
)
retroModels_long    <- SSgetoutput(
  dirvec = file.path(dir_simple_long,    "Retrospective", paste0("retro", 0:-5))
)
retroModels_discard <- SSgetoutput(
  dirvec = file.path(dir_simple_discard, "Retrospective", paste0("retro", 0:-5))
)

# ---- 3. Summarize -------------------------------------------
retroSummary_simple  <- SSsummarize(retroModels_simple)
retroSummary_long    <- SSsummarize(retroModels_long)
retroSummary_discard <- SSsummarize(retroModels_discard)

# ---- 4. Plots SSB -------------------------------------------
par(mfrow = c(1, 3), mar = c(5, 4, 2, 1))

SSplotRetro(retroSummary_simple,
            add = TRUE, forecast = FALSE, legend = TRUE,
            verbose = FALSE, subplots = "SSB")
title(main = "simple")

SSplotRetro(retroSummary_long,
            add = TRUE, forecast = FALSE, legend = TRUE,
            verbose = FALSE, subplots = "SSB")
title(main = "simple_long")

SSplotRetro(retroSummary_discard,
            add = TRUE, forecast = FALSE, legend = TRUE,
            verbose = FALSE, subplots = "SSB")
title(main = "simple_with_discard")
# ---- 5. Leer replist de cada modelo base --------------------
replist_simple  <- SS_output(dir = dir_simple,         covar = FALSE, verbose = FALSE)
replist_long    <- SS_output(dir = dir_simple_long,    covar = FALSE, verbose = FALSE)
replist_discard <- SS_output(dir = dir_simple_discard, covar = FALSE, verbose = FALSE)

replists <- list(
  simple               = replist_simple,
  simple_long          = replist_long,
  simple_with_discard  = replist_discard
)

# ---- 6. Tabla comparativa por modelo ------------------------
diag_compare <- bind_rows(lapply(names(replists), function(nm) {
  
  rep <- replists[[nm]]
  
  # Convergencia
  grad_val <- round(rep$maximum_gradient_component, 5)
  npar_val <- as.numeric(rep$N_estimated_parameters[1])
  
  # Likelihood
  like_tot  <- round(rep$likelihoods_used["TOTAL",       "values"], 1)
  like_surv <- round(rep$likelihoods_used["Survey",      "values"], 1)
  like_len  <- round(rep$likelihoods_used["Length_comp", "values"], 1)
  
  # AIC
  aic_val <- round(2 * npar_val + 2 * like_tot, 1)
  
  # RMSE tallas
  rmse_len <- SSplotJABBAres(rep, "len", plot = TRUE)
  rmse_val <- round(rmse_len$RMSE.perc[rmse_len$indices == "Combined"], 1)
  
  data.frame(
    Model      = nm,
    Grad       = grad_val,
    N_par      = npar_val,
    AIC        = aic_val,
    LL_total   = like_tot,
    LL_survey  = like_surv,
    LL_length  = like_len,
    RMSE_len   = rmse_val
  )
}))

# ---- 7. Tabla Rho (Mohn's rho) ------------------------------
tablebias_combined <- bind_rows(
  data.frame(Model = "simple",
             Quant = "SSB",
             Rho   = SShcbias(retroSummary_simple,  quant = "SSB", verbose = FALSE)),
  data.frame(Model = "simple",
             Quant = "F",
             Rho   = SShcbias(retroSummary_simple,  quant = "F",   verbose = FALSE)),
  data.frame(Model = "simple_long",
             Quant = "SSB",
             Rho   = SShcbias(retroSummary_long,    quant = "SSB", verbose = FALSE)),
  data.frame(Model = "simple_long",
             Quant = "F",
             Rho   = SShcbias(retroSummary_long,    quant = "F",   verbose = FALSE)),
  data.frame(Model = "simple_with_discard",
             Quant = "SSB",
             Rho   = SShcbias(retroSummary_discard, quant = "SSB", verbose = FALSE)),
  data.frame(Model = "simple_with_discard",
             Quant = "F",
             Rho   = SShcbias(retroSummary_discard, quant = "F",   verbose = FALSE))
)

rho_wide <- tablebias_combined %>%
  filter(Rho.peel == "Combined") %>%
  select(Model, Quant, Rho.Rho) %>%
  tidyr::pivot_wider(names_from = Quant, values_from = Rho.Rho) %>%
  rename(Rho_SSB = SSB, Rho_F = `F`)

# ---- 8. Tabla final unificada -------------------------------
tabla_final <- left_join(diag_compare, rho_wide, by = "Model")
print(tabla_final)
