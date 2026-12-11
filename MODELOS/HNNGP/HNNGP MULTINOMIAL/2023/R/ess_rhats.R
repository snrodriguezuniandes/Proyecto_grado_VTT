# Effective sample size (ESS) and Gelman–Rubin R-hat - IIA multinomial HNNGP (4 alternativas)
# Mismo cálculo que el ess_rhats.R de Daniel (sns::ess "coda","ise" sumado por cadena
# y asbio::R.hat), pero toma las cadenas e iteraciones de la corrida
# (CADENAS, ITERACIONES, WARMUP del script) en vez de tenerlas fijas.

# Requires: sns, asbio
library(sns)
library(asbio)

iterations <- if (exists("ITERACIONES")) ITERACIONES else 6000
warmup     <- if (exists("WARMUP")) WARMUP else 1000
cadenas    <- fit@sim[["samples"]]

# Parameter names as stored in the Stan samples list
par_list <- c(
  "beta[1]", "beta[2]",
  "gm[1]", "gm[2]", "gm[3]", "gm[4]",
  "asc_car", "asc_public", "asc_moto",
  "sigmasq", "phi"
)

par_labels <- c(
  "beta[1]"    = "beta_t (time)",
  "beta[2]"    = "beta_c (cost)",
  "gm[1]"      = "gamma_Income",
  "gm[2]"      = "gamma_Male",
  "gm[3]"      = "gamma_Vehicle",
  "gm[4]"      = "gamma_Manhattan",
  "asc_car"    = "ASC_car",
  "asc_public" = "ASC_transit",
  "asc_moto"   = "ASC_moto",
  "sigmasq"    = "sigmasq",
  "phi"        = "phi"
)

ess_rhat <- data.frame(
  parameter = character(0),
  ESS = numeric(0),
  R_hat = numeric(0),
  stringsAsFactors = FALSE
)

for (par in par_list) {
  # Toma las últimas (iterations - warmup) muestras: sirve con o sin calentamiento guardado
  posts <- lapply(cadenas, function(ch) {
    x <- ch[[par]]; n <- length(x)
    x[(n - (iterations - warmup) + 1):n]
  })

  ess_total <- sum(sapply(posts, function(z) ess(z, method = c("coda", "ise"))))
  rhat      <- R.hat(do.call(cbind, posts))

  ess_rhat <- rbind(
    ess_rhat,
    data.frame(parameter = par_labels[[par]], ESS = ess_total, R_hat = rhat)
  )
}

print(ess_rhat)
