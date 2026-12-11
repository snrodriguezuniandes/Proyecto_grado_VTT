# Sensibilidad de la coordenada del proceso gaussiano - HNNGP binario
# PRUEBA CON MUESTRA DE 500 VIAJES (4 cadenas x 3.000 iteraciones, 10 vecinos)
# Hogar vs. dirección del viaje (destino - hogar), 2019 y 2023.
# Lee results/comparacion_coordenadas_<año>.csv de cada carpeta y arma una sola tabla.
#
# Uso (con la carpeta "Resultados (comparaciones años)" como carpeta de trabajo):
#   source("tabla_sensibilidad_coordenada_muestra500.R")

leer <- function(anio) {
  read.csv(paste0("../hnngp-bogota-", anio, "/results/comparacion_coordenadas_", anio, ".csv"))
}
d <- rbind(leer(2019), leer(2023))

miles <- function(x) format(x, big.mark = ".", scientific = FALSE, trim = TRUE)
col <- function(i) c(
  "VTT mediana (COP/h del año)"     = miles(d$VTT_mediana[i]),
  "VTT HDI 95% (COP/h del año)"     = paste(miles(d$VTT_HDI_bajo[i]), "a", miles(d$VTT_HDI_alto[i])),
  "Precisión en prueba"             = sprintf("%.1f%%", 100 * d$precision_test[i]),
  "Log-verosimilitud en prueba"     = d$loglik_test[i],
  "sigma2 (mediana)"                = d$sigmasq_mediana[i],
  "phi (mediana)"                   = d$phi_mediana[i],
  "R-hat máximo"                    = d$Rhat_max[i],
  "ESS mínimo"                      = miles(d$ESS_min[i]),
  "Divergencias"                    = miles(d$divergencias[i])
)

tabla <- data.frame(Indicador = names(col(1)), check.names = FALSE)
for (i in seq_len(nrow(d))) {
  tabla[[paste(d$anio[i], d$coordenada[i])]] <- unname(col(i))
}

cat("Sensibilidad de la coordenada - prueba con muestra de 500 viajes",
    "(4 cadenas x 3.000 iteraciones, 10 vecinos)\n\n")
print(tabla, right = FALSE, row.names = FALSE)

write.csv2(tabla, "tabla_sensibilidad_coordenada_muestra500_2019_2023.csv",
           row.names = FALSE, fileEncoding = "UTF-8")
cat("\nGuardada en tabla_sensibilidad_coordenada_muestra500_2019_2023.csv\n")
