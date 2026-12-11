# ================================================================
# TESIS VTT BOGOTA - PROBIT SIMPLE Y PROBIT SAE, COMPARABLES CON EL HNNGP BINARIO
# Mismo CSV, misma muestra, mismas variables y misma particion 80/20 que el HNNGP binario.
#
# Modelo SAE:  y* = X b + u ,   u = rho * W u + e ,   e ~ N(0, 1)      TP si y* > 0
# X = constante, diferencia de tiempo y de costo (TP - carro), sin vehiculo,
#     ingreso alto, zona central y hombre (las mismas del HNNGP binario).
# VTT = b_tiempo / b_costo * 60 * 1000  (COP/hora; tiempo en minutos, costo en miles de COP)
#
# Paquete: ProbitSpatial. No modifica el CSV. Ejecutar el archivo completo.
# ================================================================

rm(list = ls())
library(Matrix)
library(RANN)
library(ProbitSpatial)

# -------- 0. PARAMETROS (cambiar solo esto) --------
ANIO      <- 2019     # 2019 o 2023
K_VECINOS <- 8        # vecinos de la matriz W (sensibilidad con 5 y 10)
RUTA_CSV  <- NULL     # NULL = escoger hnngp_binario_<ANIO>.csv con una ventana

if (!ANIO %in% c(2019, 2023)) stop("ANIO invalido")

# -------- 1. Lectura: el mismo CSV del HNNGP binario --------
if (is.null(RUTA_CSV)) {
  cat("Seleccione hnngp_binario_", ANIO, ".csv (el mismo que usa el HNNGP)\n", sep = "")
  RUTA_CSV <- file.choose()
}
if (!grepl(paste0("binario_", ANIO), basename(RUTA_CSV), fixed = TRUE))
  stop("Se selecciono el CSV incorrecto: se requiere hnngp_binario_", ANIO, ".csv")

my_data <- read.csv(RUTA_CSV, header = TRUE, sep = ",", dec = ".", check.names = FALSE)

columnas <- c("PMODE_R3", "T_Driving", "T_Transit", "Cost_Driving", "Cost_Transit",
              "HHVEH_R", "INCOM_R", "GEO_GROUP1_D", "GENDER", "INTPTLAT", "INTPTLONG")
faltan <- setdiff(columnas, names(my_data))
if (length(faltan) > 0) stop("Faltan columnas en el CSV: ", paste(faltan, collapse = ", "))
my_data <- my_data[complete.cases(my_data[, columnas]), ]

# -------- 2. Variables (las mismas del HNNGP binario) --------
db <- data.frame(
  tp      = as.integer(my_data$PMODE_R3 == 2),                         # 1 = TP, 0 = carro
  dt      = (my_data$T_Transit - my_data$T_Driving) / 60,              # minutos (TP - carro)
  dc      = my_data$Cost_Transit - my_data$Cost_Driving,               # miles de COP (TP - carro)
  sin_veh = as.integer(my_data$HHVEH_R == 0),
  ing_alt = as.integer(my_data$INCOM_R == 4),
  central = as.integer(my_data$GEO_GROUP1_D == 1),
  hombre  = as.integer(my_data$GENDER == "Male")
)
xy <- as.matrix(my_data[, c("INTPTLONG", "INTPTLAT")])                 # coordenada del hogar
N  <- nrow(db)

# -------- 3. Particion 80/20: la misma del HNNGP (semilla 42, mismo orden de filas) --------
set.seed(42)
mask <- sample(c(1L, 0L), N, replace = TRUE, prob = c(0.8, 0.2))
tr <- which(mask == 1); te <- which(mask == 0)

esperado <- if (ANIO == 2019) c(8624, 1717) else c(8942, 1783)
cat("Viajes:", N, "| prueba:", length(te), "| TP:", round(100 * mean(db$tp)), "%\n")
if (N != esperado[1] || length(te) != esperado[2])
  warning("La muestra o la particion no coinciden con el HNNGP binario (esperado ",
          esperado[1], " viajes y ", esperado[2], " de prueba). Revisar antes de comparar.")

formula_mod <- tp ~ dt + dc + sin_veh + ing_alt + central + hombre
db_tr <- db[tr, ]; db_te <- db[te, ]

# -------- 4. Matrices W de k vecinos (normalizadas por filas) --------
# W_tr: vecinos de cada viaje de entrenamiento entre los demas viajes de entrenamiento.
# W_te: vecinos de cada viaje de prueba entre los viajes de entrenamiento.
crear_W <- function(nn, n_fila, n_col, k) {
  Matrix::sparseMatrix(i = rep(seq_len(n_fila), each = k), j = as.vector(t(nn)),
                       x = 1 / k, dims = c(n_fila, n_col))
}
nn_tr <- RANN::nn2(xy[tr, ], k = K_VECINOS + 1)$nn.idx
nn_tr <- t(sapply(seq_along(tr), function(i) { v <- nn_tr[i, ]; v[v != i][seq_len(K_VECINOS)] }))
W_tr  <- as(crear_W(nn_tr, length(tr), length(tr), K_VECINOS), "generalMatrix")
nn_te <- RANN::nn2(data = xy[tr, ], query = xy[te, ], k = K_VECINOS)$nn.idx
W_te  <- crear_W(nn_te, length(te), length(tr), K_VECINOS)
stopifnot(all(abs(Matrix::rowSums(W_tr) - 1) < 1e-12), all(Matrix::diag(W_tr) == 0))

# -------- 5. Probit simple (sin componente espacial), en entrenamiento --------
probit0 <- glm(formula_mod, data = db_tr, family = binomial(link = "probit"))
cat("\n================ PROBIT SIMPLE ================\n")
print(summary(probit0))

# Residuos generalizados (estimacion del error latente de cada viaje)
res_gen <- function(eta, y) ifelse(y == 1, dnorm(eta) / pnorm(eta), -dnorm(eta) / (1 - pnorm(eta)))

# I de Moran sobre los residuos del probit simple
r <- res_gen(predict(probit0, type = "link"), db_tr$tp); r <- r - mean(r)
moran <- function(r) as.numeric(crossprod(r, W_tr %*% r) / crossprod(r))
I_obs <- moran(r)
set.seed(123)
I_perm  <- replicate(499, moran(sample(r)))
p_moran <- (sum(I_perm >= I_obs) + 1) / (length(I_perm) + 1)
cat("\nI de Moran (residuos del probit simple):", round(I_obs, 4), " p-valor:", round(p_moran, 4), "\n")

# -------- 6. Probit SAE, en entrenamiento --------
cat("\n================ PROBIT SAE (SEM) ================\n")
t0 <- Sys.time()
fit_sae <- ProbitSpatialFit(formula_mod, data = db_tr, W = W_tr,
                            DGP = "SEM", method = "full-lik", varcov = "varcov")
cat("Tiempo de estimacion:", format(Sys.time() - t0), "\n")
summary(fit_sae, covar = FALSE)   # significancia por prueba LR (los EE del Hessiano no son confiables)

ll0_tr  <- as.numeric(logLik(probit0))
llS_tr  <- -fit_sae@loglik
LR      <- 2 * (llS_tr - ll0_tr)
p_LR    <- pchisq(LR, 1, lower.tail = FALSE)
b_sae   <- fit_sae@coeff[names(coef(probit0))]   # mismo orden que el probit simple
if (anyNA(b_sae)) stop("No se encontraron todos los coeficientes en fit_sae@coeff: ",
                       paste(names(fit_sae@coeff), collapse = ", "))
rho     <- fit_sae@rho

# -------- 7. Prediccion en el 20% de prueba --------
X_tr <- model.matrix(formula_mod, db_tr)
X_te <- model.matrix(formula_mod, db_te)

# Probit simple: P(TP) = Phi(x b)
p0 <- pnorm(as.vector(X_te %*% coef(probit0)))

# Probit SAE: el error de cada viaje de prueba se predice con el de sus vecinos de entrenamiento,
# E[u_i] = rho * sum_j w_ij u_j, donde u_j se estima con el residuo generalizado del viaje j.
# Es el mismo principio del HNNGP: el efecto espacial de la prueba sale de los viajes cercanos.
u_tr <- res_gen(as.vector(X_tr %*% b_sae), db_tr$tp)
pS   <- pnorm(as.vector(X_te %*% b_sae) + rho * as.vector(W_te %*% u_tr))

metricas <- function(p, y) {
  p <- pmin(pmax(p, 1e-12), 1 - 1e-12)
  c(precision = mean((p > 0.5) == (y == 1)),
    loglik    = sum(y * log(p) + (1 - y) * log(1 - p)))
}
m0 <- metricas(p0, db_te$tp)
mS <- metricas(pS, db_te$tp)

# -------- 8. VTT --------
vtt <- function(b) unname(b["dt"] / b["dc"] * 60 * 1000)
for (b in list(coef(probit0), b_sae))
  if (!(b["dt"] < 0 && b["dc"] < 0)) cat("ADVERTENCIA: signos no esperados en tiempo o costo; el VTT no es valido.\n")

cat("\n=========================================\n")
cat("PROBIT BINARIO", ANIO, "| k =", K_VECINOS, "| coordenada: hogar\n")
cat("Viajes:", N, "| entrenamiento:", length(tr), "| prueba:", length(te),
    "| referencia (todos TP):", round(100 * mean(db_te$tp), 1), "%\n")
cat(sprintf("Probit simple  VTT = %8.0f COP/h | precision prueba = %5.1f%% | loglik prueba = %8.1f\n",
            vtt(coef(probit0)), 100 * m0["precision"], m0["loglik"]))
cat(sprintf("Probit SAE     VTT = %8.0f COP/h | precision prueba = %5.1f%% | loglik prueba = %8.1f\n",
            vtt(b_sae), 100 * mS["precision"], mS["loglik"]))
cat("rho:", round(rho, 4), "| LR:", round(LR, 2), " p =", signif(p_LR, 3), "\n")
cat("=========================================\n")

# -------- 9. Guardar resultados --------
carpeta_out <- file.path(dirname(RUTA_CSV), "output_PROBIT_igual_HNNGP")
dir.create(carpeta_out, showWarnings = FALSE, recursive = TRUE)

coefs <- data.frame(parametro = names(b_sae),
                    probit_simple = unname(coef(probit0)[names(b_sae)]),
                    probit_SAE    = unname(b_sae))
coefs <- rbind(coefs, data.frame(parametro = "rho", probit_simple = NA, probit_SAE = rho))
write.csv2(coefs, file.path(carpeta_out, paste0("coeficientes_probit_", ANIO, ".csv")),
           row.names = FALSE, fileEncoding = "UTF-8")

resumen <- data.frame(
  anio = ANIO, k = K_VECINOS, n = N, n_prueba = length(te),
  pct_TP_prueba = round(100 * mean(db_te$tp), 1),
  modelo = c("probit_simple", "probit_SAE"),
  b_tiempo = c(coef(probit0)["dt"], b_sae["dt"]),
  b_costo  = c(coef(probit0)["dc"], b_sae["dc"]),
  VTT_COP_h = c(vtt(coef(probit0)), vtt(b_sae)),
  rho = c(NA, rho),
  loglik_entrenamiento = c(ll0_tr, llS_tr), LR_rho = c(NA, LR), p_LR = c(NA, p_LR),
  precision_prueba = c(m0["precision"], mS["precision"]),
  loglik_prueba    = c(m0["loglik"], mS["loglik"]),
  moran_I = c(I_obs, NA), moran_p = c(p_moran, NA))
write.csv2(resumen, file.path(carpeta_out, paste0("resumen_probit_", ANIO, ".csv")),
           row.names = FALSE, fileEncoding = "UTF-8")
cat("Resultados guardados en:", carpeta_out, "\n")
