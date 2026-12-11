# HNNGP binario - Bogotá 2019 y 2023 (transporte público = 1 vs. carro = 0)
# Es el script de Daniel (hnngp-tutorial/scripts/fit_hnngp.R) con SOLO estos cambios:
#   - lee data/hnngp_binario_<ANIO>.csv (2019 o 2023)
#   - opciones arriba: año, muestra, coordenada, vecinos, cadenas e iteraciones
#   - el VTT se reporta en COP/hora del año de la encuesta (el costo viene en miles de COP)
#   - precisión en el 20% de prueba al final
# Lo demás (especificación, priors, phi, máscara 80/20) queda igual que Daniel.
#
# Uso (con la carpeta hnngp-bogota-2019/ como carpeta de trabajo):
#   source("scripts/fit_hnngp_bogota_2019.R")

library(rstan)
library(HDInterval)

source("R/NNMatrix.R")

# ---------------------------------------------------------------------------
# 0. OPCIONES (lo único que normalmente se cambia)
#    Si una ya existe en la sesión (la define comparar_coordenadas.R), se respeta.
# ---------------------------------------------------------------------------
if (!exists("ANIO"))         ANIO         <- 2019      # 2019 o 2023
if (!exists("USAR_MUESTRA")) USAR_MUESTRA <- TRUE      # TRUE = prueba con 500 viajes
if (!exists("COORDENADA"))   COORDENADA   <- "hogar"   # "hogar" o "direccion"
if (!exists("VECINOS"))      VECINOS      <- 10        # Daniel (7/11): menos vecinos para la base completa
CADENAS     <- 4
WARMUP      <- 1000
ITERACIONES <- if (USAR_MUESTRA) 3000 else 6000      # 6000 en la corrida completa (Daniel, 5/11)

cat("Año:", ANIO, "| Muestra:", USAR_MUESTRA, "| Coordenada:", COORDENADA,
    "| Vecinos:", VECINOS, "| Cadenas:", CADENAS, "| Iteraciones:", ITERACIONES, "\n")

# ---------------------------------------------------------------------------
# 1. Data
# ---------------------------------------------------------------------------
my_data <- read.csv(paste0("data/hnngp_binario_", ANIO, ".csv"), header = TRUE,
                    sep = ",", dec = ".", check.names = FALSE)
my_data <- my_data[complete.cases(my_data), ]

# Binary outcome: transit (PMODE_R3 == 2) vs driving
y    <- as.integer(my_data$PMODE_R3 == 2)
male <- as.integer(my_data$GENDER == "Male")
t    <- (my_data$T_Transit - my_data$T_Driving) / 60   # segundos -> minutos
c    <- my_data$Cost_Transit - my_data$Cost_Driving    # miles de COP del año
veh  <- as.integer(my_data$HHVEH_R == 0)
hinc <- as.integer(my_data$INCOM_R == 4)
manh <- as.integer(my_data$GEO_GROUP1_D == 1)

# Coordenada del proceso gaussiano:
#   "hogar"     = coordenada exacta del hogar (Daniel, 20/10: "con orígenes está bien")
#   "direccion" = destino - hogar, como el código de Daniel
#                 (ojo: en 2019 el destino es el centroide de la ZAT; en 2023 es exacto)
s_o <- my_data[, c("INTPTLAT", "INTPTLONG")]
s_d <- my_data[, c("DLAT", "DLONG")]
s   <- if (COORDENADA == "hogar") as.matrix(s_o) else as.matrix(s_d - s_o)

X <- cbind(1, t, c, veh, hinc, manh, male)
N <- nrow(X)

if (USAR_MUESTRA) {
  set.seed(42); idx <- sample(N, 500); y <- y[idx]; X <- X[idx, ]; s <- s[idx, ]; N <- nrow(X)
}
cat("Viajes en el modelo:", N, "\n")

# Train / test mask (1 = training)
train_prop <- 0.8
set.seed(42)
mask <- sample(c(1L, 0L), N, replace = TRUE, prob = c(train_prop, 1 - train_prop))

# ---------------------------------------------------------------------------
# 2. Nearest-neighbor matrix (NNGP)
#    Prueba del 7/11 (tutorial, 500 viajes): 1 cálculo del modelo tarda 0,0138 s
#    con 20 vecinos y 0,0044 s con 10 (unas 3 veces más rápido).
# ---------------------------------------------------------------------------
M <- VECINOS
NN.matrix <- NNMatrix(
  coords = s,
  n.neighbors = M,
  n.omp.threads = 2,
  ord = order(s[, 1])
)

# ---------------------------------------------------------------------------
# 3. Priors (iguales a Daniel)
# ---------------------------------------------------------------------------
P  <- ncol(X) - 1
uB <- rep(0, P + 1)
uB[4] <- 3.42                 # informative prior mean for no-vehicle indicator
VB <- diag(P + 1)
ss <- 0.5                     # sigma ~ Normal(1, ss)  [half via <lower=0>]
st <- 0.001                   # unused when tausq is fixed in the Stan file
ap <- 3; bp <- 0.5            # phi ~ Gamma(ap, bp)

# ---------------------------------------------------------------------------
# 4. Stan data (observations ordered by NN ordering)
# ---------------------------------------------------------------------------
stan_data <- list(
  N = N, M = M, P = P,
  Y = y[NN.matrix$ord],
  X = X[NN.matrix$ord, , drop = FALSE],
  NN_ind = NN.matrix$NN_ind,
  NN_dist = NN.matrix$NN_dist,
  NN_distM = NN.matrix$NN_distM,
  mask = mask[NN.matrix$ord],
  uB = uB, VB = VB, ss = ss, st = st, ap = ap, bp = bp
)

# ---------------------------------------------------------------------------
# 5. MCMC
# ---------------------------------------------------------------------------
options(mc.cores = parallel::detectCores())
rstan_options(auto_write = TRUE)

# Para ahorrar memoria (8/11): no se guardan y_est ni el calentamiento.
# El modelo es el mismo; solo cambia qué se guarda. La precisión se calcula con log_lik:
# exp(log_lik) es la probabilidad que el modelo le da a la elección observada.
parameters <- c("beta", "sigmasq", "phi", "log_lik")

fit <- stan(
  file = "stan/nngp_binary.stan",
  data = stan_data,
  pars = parameters,
  chains = CADENAS,
  iter = ITERACIONES,
  warmup = WARMUP,
  refresh = 50,
  save_warmup = FALSE,
  verbose = FALSE
)

dir.create("results", showWarnings = FALSE)
archivo_fit <- paste0("results/hnngp_", ANIO, "_", COORDENADA, "_M", M,
                      if (USAR_MUESTRA) "_muestra" else "_completa", ".rds")
saveRDS(list(fit = fit, stan_data = stan_data), archivo_fit)
cat("Guardado en:", archivo_fit, "\n")

print(fit, pars = c("beta", "sigmasq", "phi"))
# beta[1] ASC | beta[2] tiempo | beta[3] costo | beta[4] sin vehículo
# beta[5] ingreso alto | beta[6] GEO_GROUP1_D == 1 | beta[7] hombre

# ---------------------------------------------------------------------------
# 6. Posterior summaries of interest
# ---------------------------------------------------------------------------
post <- rstan::extract(fit, pars = c("beta", "sigmasq", "phi"))

# VTT: (beta_t / beta_c) * 60 = miles de COP/hora; * 1000 = COP/hora (pesos del año)
vot <- (post$beta[, 2] / post$beta[, 3]) * 60 * 1000
cat("\nVTT", ANIO, "(COP/hora) media:", round(mean(vot)), " mediana:", round(median(vot)), "\n")
cat("VTT HDI 95%:", paste(round(hdi(vot, credMass = 0.95)), collapse = " a "), "\n")

# Precisión en el 20% de prueba: acierta si la probabilidad media que el modelo
# le da a la elección observada es mayor que 0,5
log_lik  <- rstan::extract(fit, "log_lik")$log_lik
test_idx <- which(stan_data$mask == 0)
p_obs    <- colMeans(exp(log_lik[, test_idx, drop = FALSE]))
cat("Precisión en prueba:", round(mean(p_obs > 0.5), 3), "\n")
rm(log_lik); invisible(gc())
cat("Divergencias:", sum(get_divergent_iterations(fit)), "\n")

# ---------------------------------------------------------------------------
# 7. ESS and R-hat (see R/ess_rhats.R)
# ---------------------------------------------------------------------------
source("R/ess_rhats.R")
