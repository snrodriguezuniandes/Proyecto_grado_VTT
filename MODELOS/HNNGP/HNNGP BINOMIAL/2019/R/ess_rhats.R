# Effective sample size (ESS) and Gelman–Rubin R-hat
# Mismo cálculo que el ess_rhats.R de Daniel (sns::ess "coda","ise" sumado por cadena
# y asbio::R.hat), pero toma las cadenas e iteraciones de la corrida
# (CADENAS, ITERACIONES, WARMUP del script) en vez de tenerlas fijas.

# Requires: sns, asbio
library(sns)
library(asbio)

iterations <- if (exists("ITERACIONES")) ITERACIONES else 6000
warmup     <- if (exists("WARMUP")) WARMUP else 1000
post_start <- warmup + 1
cadenas    <- fit@sim[["samples"]]

# Parameter names as stored in the Stan samples list
par_list <- c(
  "beta[1]", "beta[2]", "beta[3]", "beta[4]",
  "beta[5]", "beta[6]", "beta[7]",
  "sigmasq", "phi"
)

# Friendly labels for printing
par_labels <- c(
  "beta[1]" = "beta_0 (ASC)",
  "beta[2]" = "beta_t (time)",
  "beta[3]" = "beta_c (cost)",
  "beta[4]" = "gamma_Vehicle",
  "beta[5]" = "gamma_Income",
  "beta[6]" = "gamma_Manhattan",
  "beta[7]" = "gamma_Male",
  "sigmasq" = "sigmasq",
  "phi"     = "phi"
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
