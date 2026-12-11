# Tabla comparativa del HNNGP binario: 2019 vs 2023
# Lee los resumen_*.csv que deja resumen_resultados.R en cada carpeta y arma una sola tabla.
#
# Uso (con la carpeta HNNGP/comparaciones/ como carpeta de trabajo):
#   setwd("~/MIIA/TRABAJO DE GRADO I/TESIS/HNNGP/comparaciones")
#   source("tabla_comparativa_binario.R")

IPC_2023_A_2019 <- 0.754   # IPC dic-2019 / IPC dic-2023 (mismo factor del parqueo)

leer <- function(anio) {
  carpeta <- paste0("../hnngp-bogota-", anio, "/results/")
  list(
    coef = read.csv(paste0(carpeta, "resumen_coef_", anio, "_hogar_M10_completa.csv")),
    gen  = read.csv(paste0(carpeta, "resumen_general_", anio, "_hogar_M10_completa.csv"))
  )
}

columna <- function(anio) {
  r <- leer(anio); co <- r$coef; g <- r$gen
  fila <- function(p) co[co$parametro == p, ]
  txt  <- function(p, d = 4) {
    x <- fila(p)
    sprintf(paste0("%.", d, "f (%.", d, "f a %.", d, "f)"), x$mean, x$X2.5., x$X97.5.)
  }
  bt <- fila("beta[2]")
  factor <- if (anio == 2023) IPC_2023_A_2019 else 1
  c(
    "Viajes (prueba)"                    = sprintf("%s (%s)", format(g$viajes, big.mark = "."),
                                                   format(g$viajes_prueba, big.mark = ".")),
    "% transporte público"               = paste0(g$pct_TP, "%"),
    "VTT mediana (COP/h del año)"        = format(g$VTT_mediana, big.mark = "."),
    "VTT HDI 95% (COP/h del año)"        = paste(format(g$VTT_HDI_bajo, big.mark = "."), "a",
                                                 format(g$VTT_HDI_alto, big.mark = ".")),
    "VTT mediana (COP/h de 2019)"        = format(round(g$VTT_mediana * factor), big.mark = "."),
    "Tiempo (por minuto)"                = txt("beta[2]"),
    "Prob. tiempo < 0 (aprox. normal)"   = sprintf("%.1f%%", 100 * pnorm(0, bt$mean, bt$sd)),
    "Costo (por mil COP)"                = txt("beta[3]"),
    "ASC transporte público"             = txt("beta[1]", 2),
    "Sin vehículo"                       = txt("beta[4]", 2),
    "Ingreso alto"                       = txt("beta[5]", 2),
    "Zona central (GEO_GROUP1_D = 1)"    = txt("beta[6]", 2),
    "Hombre"                             = txt("beta[7]", 2),
    "sigma2 (efecto espacial)"           = txt("sigmasq", 2),
    "phi (escala espacial)"              = txt("phi", 1),
    "Precisión en prueba"                = sprintf("%.1f%%", 100 * g$precision_test),
    "Log-verosimilitud en prueba"        = g$loglik_test,
    "Divergencias"                       = g$divergencias,
    "R-hat máximo"                       = g$Rhat_max,
    "ESS mínimo"                         = format(g$ESS_min, big.mark = "."),
    "Horas (cadena más lenta)"           = g$horas_cadena_max
  )
}

tabla <- data.frame(Indicador = names(columna(2019)),
                    `2019` = unname(columna(2019)),
                    `2023` = unname(columna(2023)),
                    check.names = FALSE)
print(tabla, right = FALSE, row.names = FALSE)

# CSV con ; y UTF-8 para que Excel en español lo abra bien
write.csv2(tabla, "tabla_binario_2019_2023.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("\nGuardada en HNNGP/comparaciones/tabla_binario_2019_2023.csv\n")
