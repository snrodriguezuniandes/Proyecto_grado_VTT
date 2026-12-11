# HNNGP multinomial (IIA) con CUATRO alternativas - Bogotá
# 1 = carro, 2 = transporte público, 3 = moto, 4 = no motorizado (a pie + bici, base)
# Basado en el script multinomial de Daniel, con el modelo de 4 alternativas que él pidió
# (correo del 10/11/2026): stan/nngp_multinomial4.stan.
# Cada alternativa lleva SUS propios atributos para todos los viajes (el carro los del
# carro, la moto los de la moto), así que no dependen de lo que eligió la persona.
#
# Uso (con la carpeta del multinomial de 4 alternativas como carpeta de trabajo):
#   source("scripts/fit_hnngp_multi4.R")

library(rstan)
library(HDInterval)

source("R/NNMatrix.R")

# ---------------------------------------------------------------------------
# 0. OPCIONES (si una ya existe en la sesión, se respeta)
# ---------------------------------------------------------------------------
if (!exists("ANIO"))         ANIO         <- 2023      # 2019 o 2023
if (!exists("USAR_MUESTRA")) USAR_MUESTRA <- FALSE     # FALSE = toda la data (TRUE = prueba con 500)
if (!exists("COORDENADA"))   COORDENADA   <- "hogar"   # "hogar" o "direccion"
if (!exists("VECINOS"))      VECINOS      <- 10
CADENAS     <- 4
WARMUP      <- 1000
ITERACIONES <- if (USAR_MUESTRA) 3000 else 6000

cat("MULTINOMIAL 4 ALTERNATIVAS | Año:", ANIO, "| Muestra:", USAR_MUESTRA,
    "| Coordenada:", COORDENADA, "| Vecinos:", VECINOS, "| Cadenas:", CADENAS,
    "| Iteraciones:", ITERACIONES, "\n")

# ---------------------------------------------------------------------------
# 1. Data
# ---------------------------------------------------------------------------
my_data <- read.csv(paste0("data/hnngp_multi4_", ANIO, ".csv"), header = TRUE,
                    sep = ",", dec = ".", check.names = FALSE)

columnas <- c("PMODE_R3", "T_Driving", "Cost_Driving", "T_Transit", "Cost_Transit",
              "T_Moto", "Cost_Moto", "T_Walking", "T_Bicycling",
              "INCOM_R", "GENDER", "HHVEH_R", "GEO_GROUP1_D",
              "INTPTLAT", "INTPTLONG", "DLAT", "DLONG")
faltan <- setdiff(columnas, names(my_data))
if (length(faltan) > 0) stop("Faltan columnas en el CSV: ", paste(faltan, collapse = ", "))

my_data <- my_data[complete.cases(my_data[, columnas]), ]

# PMODE_R3: 1 carro, 2 TP, 3 moto, 97 no motorizado  ->  y: 1, 2, 3, 4
y <- match(my_data$PMODE_R3, c(1, 2, 3, 97))
if (anyNA(y)) stop("Hay códigos de PMODE_R3 distintos de 1, 2, 3 y 97.")

# Tiempos en segundos -> minutos. Costos en miles de COP del año.
X_car    <- cbind(time = my_data$T_Driving / 60, cost = my_data$Cost_Driving)
X_public <- cbind(time = my_data$T_Transit / 60, cost = my_data$Cost_Transit)
X_moto   <- cbind(time = my_data$T_Moto / 60,    cost = my_data$Cost_Moto)
X_non    <- cbind(time = (my_data$T_Walking + my_data$T_Bicycling) / 120, cost = 0)

# Socioeconómicos: en la utilidad del CARRO, como en el modelo de Daniel
Socio <- cbind(
  high_inc  = as.integer(my_data$INCOM_R == 4),
  male      = as.integer(my_data$GENDER == "Male"),
  no_veh    = as.integer(my_data$HHVEH_R == 0),
  manhattan = as.integer(my_data$GEO_GROUP1_D == 1)
)

s_o <- as.matrix(my_data[, c("INTPTLAT", "INTPTLONG")])
s_d <- as.matrix(my_data[, c("DLAT", "DLONG")])
s   <- if (COORDENADA == "hogar") s_o else s_d - s_o
N   <- nrow(s)

if (USAR_MUESTRA) {
  set.seed(42); keep <- sample(N, 500)
  y <- y[keep]
  X_car    <- X_car[keep, , drop = FALSE]
  X_public <- X_public[keep, , drop = FALSE]
  X_moto   <- X_moto[keep, , drop = FALSE]
  X_non    <- X_non[keep, , drop = FALSE]
  Socio    <- Socio[keep, , drop = FALSE]
  s <- s[keep, , drop = FALSE]
  N <- nrow(s)
}
cat("Viajes en el modelo:", N, "| reparto (1 carro, 2 TP, 3 moto, 4 no motorizado):",
    paste(names(table(y)), table(y), sep = "=", collapse = "  "), "\n")

# Train / test mask (1 = training)
train_prop <- 0.8
set.seed(42)
mask <- sample(c(1L, 0L), N, replace = TRUE, prob = c(train_prop, 1 - train_prop))

# ---------------------------------------------------------------------------
# 2. Nearest-neighbor matrix (NNGP)
# ---------------------------------------------------------------------------
M <- VECINOS
NN.matrix <- NNMatrix(coords = s, n.neighbors = M, n.omp.threads = 2, ord = order(s[, 1]))

# ---------------------------------------------------------------------------
# 3. Priors (iguales a Daniel)
# ---------------------------------------------------------------------------
P  <- ncol(X_car); S <- ncol(Socio)
uB <- rep(0, P); VB <- diag(P)
ugm <- rep(0, S); Vgm <- diag(S)
ss <- 0.5; st <- 0.001; ap <- 3; bp <- 0.5

# ---------------------------------------------------------------------------
# 4. Stan data (todo ordenado con NN.matrix$ord)
# ---------------------------------------------------------------------------
ord <- NN.matrix$ord
stan_data <- list(
  N = N, M = M, P = P, S = S,
  y = y[ord],
  X_car    = X_car[ord, , drop = FALSE],
  X_public = X_public[ord, , drop = FALSE],
  X_moto   = X_moto[ord, , drop = FALSE],
  X_non    = X_non[ord, , drop = FALSE],
  Socio    = Socio[ord, , drop = FALSE],
  NN_ind = NN.matrix$NN_ind, NN_dist = NN.matrix$NN_dist, NN_distM = NN.matrix$NN_distM,
  mask = mask[ord],
  uB = uB, VB = VB, ugm = ugm, Vgm = Vgm,
  ss = ss, st = st, ap = ap, bp = bp
)

# ---------------------------------------------------------------------------
# 5. MCMC PARALELO CON ARCHIVOS INDIVIDUALES
# Ejecutar este script SOLO cuando no este corriendo el lanzador secuencial.
# ---------------------------------------------------------------------------
library(parallel)
rstan_options(auto_write = TRUE)
dir.create("results", showWarnings = FALSE)
carpeta_cadenas <- file.path("results", "cadenas_multi4_2023_hogar_M10")
dir.create(carpeta_cadenas, recursive = TRUE, showWarnings = FALSE)

if (ANIO != 2023 || USAR_MUESTRA || COORDENADA != "hogar" ||
    VECINOS != 10 || N != 13861 || CADENAS != 4 ||
    ITERACIONES != 6000 || WARMUP != 1000) {
  stop("Este archivo solo admite la corrida completa multi4 2023 hogar M10.")
}

archivo_datos <- file.path(carpeta_cadenas, "stan_data.rds")
if (file.exists(archivo_datos)) {
  if (!identical(readRDS(archivo_datos), stan_data)) {
    stop("Los datos no coinciden con los de la corrida guardada. No mezclar cadenas.")
  }
} else {
  saveRDS(stan_data, archivo_datos)
}

parametros <- c("beta", "gm", "asc_car", "asc_public", "asc_moto",
                "sigmasq", "phi", "y_est")
archivos <- file.path(carpeta_cadenas, sprintf("cadena_%d.rds", 1:4))

cadena_valida <- function(ruta) {
  if (!file.exists(ruta)) return(FALSE)
  f <- tryCatch(readRDS(ruta), error = function(e) NULL)
  ok <- !is.null(f) && inherits(f, "stanfit") &&
    f@sim$chains == 1 && f@sim$iter == 6000 && f@sim$warmup == 1000
  rm(f)
  ok
}

existentes <- vapply(archivos, cadena_valida, logical(1))
if (any(file.exists(archivos) & !existentes)) {
  stop("Hay archivos de cadena que no pasan la validacion. No se sobrescribiran.")
}
pendientes <- which(!existentes)
cat("Cadenas listas:", paste(which(existentes), collapse = ", "), "\n")
cat("Cadenas pendientes:", paste(pendientes, collapse = ", "), "\n")

if (length(pendientes)) {
  # Limite deliberado: 2 procesos simultaneos en un equipo de 16 GB de RAM.
  # Subir este numero consume mas memoria y puede hacer caer R/Windows.
  TRABAJADORES <- min(2L, length(pendientes))
  cat("Compilando/cargando el modelo UNA vez...\n")
  modelo <- rstan::stan_model(file = "stan/nngp_multinomial4.stan")
  cat("Lanzando", TRABAJADORES, "cadenas en paralelo.\n")
  cl <- parallel::makePSOCKcluster(TRABAJADORES,
                                    outfile = file.path(carpeta_cadenas, "trabajadores.log"))
  tryCatch({
    parallel::clusterEvalQ(cl, {library(rstan); NULL})
    # Se envian el modelo y los datos a los procesos de R independientes.
    parallel::clusterExport(cl, c("modelo", "stan_data", "parametros", "archivos",
                                  "ITERACIONES", "WARMUP"), envir = environment())
    resultados <- parallel::parLapplyLB(cl, pendientes, function(i) {
      inicio_i <- Sys.time()
      f <- rstan::sampling(object = modelo, data = stan_data,
        chains = 1, chain_id = i, seed = 42,
        iter = ITERACIONES, warmup = WARMUP, thin = 1,
        pars = parametros, cores = 1, refresh = 50,
        save_warmup = FALSE, verbose = FALSE)
      destino <- archivos[i]
      temporal <- paste0(destino, ".tmp")
      saveRDS(f, temporal)
      if (!file.rename(temporal, destino)) stop("No se pudo guardar: ", destino)
      list(cadena = i, archivo = destino,
           horas = as.numeric(difftime(Sys.time(), inicio_i, units = "hours")))
    })
    print(resultados)
  }, finally = parallel::stopCluster(cl))
}

if (!all(vapply(archivos, cadena_valida, logical(1)))) {
  stop("Todavia faltan cadenas completas; vuelve a ejecutar este lanzador.")
}
cat("Uniendo cuatro cadenas...\n")
fits <- lapply(archivos, readRDS)
fit <- rstan::sflist2stanfit(fits)
rm(fits)
gc()
archivo_fit <- "results/hnngp_multi4_2023_hogar_M10_completa.rds"
temporal <- paste0(archivo_fit, ".tmp")
saveRDS(list(fit = fit, stan_data = stan_data), temporal)
if (!file.rename(temporal, archivo_fit)) stop("No se pudo finalizar el guardado.")
cat("MODELO FINAL GUARDADO:", archivo_fit, "\n")
print(fit, pars = c("beta", "gm", "asc_car", "asc_public", "asc_moto", "sigmasq", "phi"))
post <- rstan::extract(fit, pars = "beta")
vtt <- (post$beta[, 1] / post$beta[, 2]) * 60 * 1000
cat("VTT mediana:", round(median(vtt)), "COP/h\n")
cat("VTT HDI 95%:", paste(round(HDInterval::hdi(vtt, credMass = 0.95)), collapse=" a "), "\n")
cat("Divergencias:", sum(rstan::get_divergent_iterations(fit)), "\n")
# La precision y ESS/Rhat se pueden calcular despues desde el RDS final,
# sin repetir el muestreo y sin cargar y_est en esta sesion.
