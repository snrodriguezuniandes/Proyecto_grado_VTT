# Compara el HNNGP binario con dos coordenadas: hogar vs. dirección del viaje.
# Los dos usan la MISMA muestra, la MISMA partición 80/20 y los mismos priors
# (semilla 42), así que la única diferencia es la coordenada.
#
# Uso (con la carpeta hnngp-bogota-2019/ como carpeta de trabajo):
#   source("scripts/comparar_coordenadas.R")
#
# Si una coordenada ya tiene su modelo guardado en results/, se salta y solo se compara.

library(rstan)
library(HDInterval)

ANIO           <- 2019      # 2019 o 2023
USAR_MUESTRA   <- TRUE
VECINOS        <- 10
CORRER_MODELOS <- TRUE

# Si el modelo de una coordenada ya está guardado en results/, no se vuelve a correr.
if (CORRER_MODELOS) {
  for (COORDENADA in c("hogar", "direccion")) {
    archivo <- paste0("results/hnngp_", ANIO, "_", COORDENADA, "_M", VECINOS,
                      if (USAR_MUESTRA) "_muestra" else "_completa", ".rds")
    if (file.exists(archivo)) {
      cat("Ya existe", archivo, "- no se vuelve a correr\n")
    } else {
      source("scripts/fit_hnngp_bogota_2019.R")
    }
  }
}

# ---------------------------------------------------------------------------
# Tabla comparativa
# ---------------------------------------------------------------------------
resumen <- function(coord) {
  archivo <- paste0("results/hnngp_", ANIO, "_", coord, "_M", VECINOS,
                    if (USAR_MUESTRA) "_muestra" else "_completa", ".rds")
  r    <- readRDS(archivo)
  fit  <- r$fit; sd <- r$stan_data
  post <- rstan::extract(fit, pars = c("beta", "sigmasq", "phi", "log_lik"))
  test <- which(sd$mask == 0)

  vtt  <- (post$beta[, 2] / post$beta[, 3]) * 60 * 1000
  hdi_vtt <- hdi(vtt, credMass = 0.95)

  # Precisión en prueba (probabilidad media de la elección observada > 0,5)
  acc  <- mean(colMeans(exp(post$log_lik[, test, drop = FALSE])) > 0.5)

  # Log-verosimilitud predictiva en prueba (más alta = mejor)
  ll_test <- sum(log(colMeans(exp(post$log_lik[, test, drop = FALSE]))))

  # Convergencia (resumen de Stan)
  s <- summary(fit, pars = c("beta", "sigmasq", "phi"))$summary

  data.frame(
    anio            = ANIO,
    coordenada      = coord,
    VTT_mediana     = round(median(vtt)),
    VTT_HDI_bajo    = round(hdi_vtt[1]),
    VTT_HDI_alto    = round(hdi_vtt[2]),
    precision_test  = round(acc, 3),
    loglik_test     = round(ll_test, 1),
    sigmasq_mediana = round(median(post$sigmasq), 3),
    phi_mediana     = round(median(post$phi), 2),
    Rhat_max        = round(max(s[, "Rhat"]), 3),
    ESS_min         = round(min(s[, "n_eff"])),
    divergencias    = sum(get_divergent_iterations(fit))
  )
}

comparacion <- rbind(resumen("hogar"), resumen("direccion"))
print(t(comparacion))

write.csv(comparacion, paste0("results/comparacion_coordenadas_", ANIO, ".csv"),
          row.names = FALSE)
cat("\nGuardado en results/comparacion_coordenadas_", ANIO, ".csv\n", sep = "")
