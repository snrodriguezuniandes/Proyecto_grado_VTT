library(rstan)

base <- "C:/Users/usuario/OneDrive/Desktop/Maestria/TESIS/RESULTADOS/HNNGP-20261128T203800Z-1-001/HNNGP/HNNGP BINOMIAL"
salida <- "C:/Users/usuario/OneDrive/Desktop/Maestria/TESIS/RESULTADOS"

for (anio in c(2019, 2023)) {
  archivo <- sprintf("%s/%d/results/hnngp_%d_hogar_M10_completa.rds", base, anio, anio)
  if (!file.exists(archivo)) stop("No encuentro el archivo completo de ", anio, ": ", archivo)
  
  x <- readRDS(archivo)
  fit <- if (inherits(x, "stanfit")) x else x$fit
  post <- rstan::extract(fit, pars = "beta")$beta
  colnames(post) <- c("asc", "tiempo", "costo", "sin_veh", "ingreso_alto", "centro", "hombre")
  write.csv(post, sprintf("%s/cadenas_beta_%d.csv", salida, anio), row.names = FALSE)
  
  cat(anio, "- muestras:", nrow(post),
      "- mediana VTT:", round(median(post[, "tiempo"] / post[, "costo"] * 60000)), "\n")
  rm(x, fit, post); gc()
}
