# Resume un modelo HNNGP guardado en results/ en dos CSV pequeños:
#   results/resumen_coef_<nombre>.csv     coeficientes (media, sd, 2.5%, 50%, 97.5%, n_eff, Rhat)
#   results/resumen_general_<nombre>.csv  VTT, precisión, log-verosimilitud, divergencias, tiempos
#
# Uso (con la carpeta hnngp-bogota-2019/ como carpeta de trabajo):
#   ARCHIVO <- "results/hnngp_2019_hogar_M10_completa.rds"
#   source("scripts/resumen_resultados.R")

library(rstan)
library(HDInterval)

if (!exists("ARCHIVO")) ARCHIVO <- "results/hnngp_2019_hogar_M10_completa.rds"
nombre <- sub("^hnngp_", "", sub("\\.rds$", "", basename(ARCHIVO)))
cat("Leyendo", ARCHIVO, "...\n")

r   <- readRDS(ARCHIVO)
fit <- r$fit; sd <- r$stan_data
rm(r); invisible(gc())

# Coeficientes
s <- summary(fit, pars = c("beta", "sigmasq", "phi"),
             probs = c(0.025, 0.5, 0.975))$summary
coef <- data.frame(parametro = rownames(s), round(s, 4), row.names = NULL)
coef$nombre <- c("ASC (TP)", "tiempo (min)", "costo (miles COP)", "sin vehículo",
                 "ingreso alto", "zona central (GEO_GROUP1_D=1)", "hombre",
                 "sigmasq", "phi")[seq_len(nrow(coef))]
write.csv(coef, paste0("results/resumen_coef_", nombre, ".csv"), row.names = FALSE)
print(coef)

# VTT (COP/hora)
b   <- rstan::extract(fit, "beta")$beta
vot <- (b[, 2] / b[, 3]) * 60 * 1000
h   <- hdi(vot, credMass = 0.95)

# Precisión y log-verosimilitud en el 20% de prueba
test <- which(sd$mask == 0)
ll   <- as.matrix(fit, pars = "log_lik")[, test, drop = FALSE]
p_obs <- colMeans(exp(ll))
rm(ll); invisible(gc())

tiempos <- get_elapsed_time(fit)
general <- data.frame(
  modelo           = nombre,
  viajes           = sd$N,
  viajes_prueba    = length(test),
  pct_TP           = round(100 * mean(sd$Y), 1),
  VTT_mediana      = round(median(vot)),
  VTT_HDI_bajo     = round(h[1]),
  VTT_HDI_alto     = round(h[2]),
  VTT_media        = round(mean(vot)),
  pct_draws_costo_pos = round(100 * mean(b[, 3] >= 0), 2),
  precision_test   = round(mean(p_obs > 0.5), 3),
  loglik_test      = round(sum(log(p_obs)), 1),
  divergencias     = sum(get_divergent_iterations(fit)),
  draws            = nrow(b),
  Rhat_max         = round(max(s[, "Rhat"]), 3),
  ESS_min          = round(min(s[, "n_eff"])),
  horas_cadena_max = round(max(rowSums(tiempos)) / 3600, 1)
)
write.csv(general, paste0("results/resumen_general_", nombre, ".csv"), row.names = FALSE)
print(t(general))
cat("\nGuardados: results/resumen_coef_", nombre, ".csv y results/resumen_general_",
    nombre, ".csv\n", sep = "")
