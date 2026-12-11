# ################################################################# #
#### MNL VERSION B - TODO API - 2019 / 2023                     ####
#### Tiempos API + costos calculados con distancia API            ####
#### Validacion 80/20 por individuo + modelo final 100%           ####
# ################################################################# #

rm(list = ls())

library(apollo)
library(dplyr)

apollo_initialise()

# ================================================================= #
# 0. CONFIGURACION
# ================================================================= #

ANIO <- 2019   # Cambiar a 2019 para correr el otro anio
SEED_SPLIT <- 20261121

setwd("C:/Users/usuario/OneDrive/Desktop/Maestria/TESIS/Modelos R/LOGIT/LOGIT FINAL/Data")

if (ANIO == 2023) {
  ARCHIVO <- "base_2023_VERSION_B.csv"
} else if (ANIO == 2019) {
  ARCHIVO <- "base_2019_VERSION_B.csv"
} else {
  stop("ANIO debe ser 2019 o 2023")
}

# ================================================================= #
# 1. CARGAR BASE B
# ================================================================= #

database_full <- read.csv(
  ARCHIVO,
  sep = ";",
  header = TRUE,
  check.names = FALSE
) %>%
  filter(modo_homologado_mod != "Otros")

# Version B = todos los tiempos que entran al modelo son API.
# Se eliminan viajes sin tiempo API para cualquiera de los cinco modos.
TIMES_API <- c(
  "t_wlk_min",
  "t_auto_API_min",
  "t_bici",
  "t_moto_min",
  "t_transit_min"
)

n_antes_api <- nrow(database_full)

database_full <- database_full %>%
  filter(if_all(all_of(TIMES_API), ~ !is.na(.))) %>%
  arrange(key_pers)

cat("\n========================================\n")
cat("BASE", ANIO, "- VERSION B TODO API\n")
cat("========================================\n")
cat("Viajes antes de exigir tiempos API completos:", n_antes_api, "\n")
cat("Viajes eliminados por tiempos API faltantes:", n_antes_api - nrow(database_full), "\n")
cat("Viajes finales:", nrow(database_full), "\n")
cat("Personas finales:", n_distinct(database_full$key_pers), "\n\n")
print(table(database_full$modo_homologado_mod))

# ================================================================= #
# 2. VARIABLES DEL MODELO
# ================================================================= #

# Costos 100% calculados a partir de insumos API del pipeline.
# Auto y moto: distancia API x costo por km.
# Transporte publico: tarifa general del anio.
# Se expresan en miles de COP para la estimacion.

database_full$cost_car_kcop <-
  database_full$costo_vj_drive_general_representativo / 1000

database_full$cost_motorc_kcop <-
  database_full$costo_vj_moto_general / 1000

database_full$cost_transit_kcop <-
  database_full$costo_vj_transit_general / 1000

# Estrato del hogar/origen

database_full$estrato_bajo_o <- ifelse(
  database_full$estra_hg %in% c(1, 2), 1, 0
)

database_full$estrato_medio_o <- ifelse(
  database_full$estra_hg %in% c(3, 4), 1, 0
)

database_full$estrato_alto_o <- ifelse(
  database_full$estra_hg %in% c(5, 6), 1, 0
)

# Sexo

database_full$mujer <- ifelse(
  database_full$sexo == "Mujer", 1, 0
)

# ================================================================= #
# 3. VALIDACIONES PREVIAS
# ================================================================= #

VARS_MODELO <- c(
  "key_pers", "modo_homologado_mod",
  "t_wlk_min", "t_auto_API_min", "t_bici", "t_moto_min", "t_transit_min",
  "cost_car_kcop", "cost_motorc_kcop", "cost_transit_kcop",
  "estrato_bajo_o", "estrato_alto_o", "mujer",
  "avail_wlk_ajustada", "avail_drive", "avail_bici", "avail_moto", "avail_transit"
)

faltantes_columnas <- setdiff(VARS_MODELO, names(database_full))
if (length(faltantes_columnas) > 0) {
  stop("Faltan columnas necesarias: ", paste(faltantes_columnas, collapse = ", "))
}

na_modelo <- colSums(is.na(database_full[, VARS_MODELO]))
if (any(na_modelo > 0)) {
  print(na_modelo[na_modelo > 0])
  stop("Hay NA en variables que entran al modelo")
}

# El modo observado siempre debe estar disponible.
problemas_avail <- c(
  walk = sum(database_full$modo_homologado_mod == "A pie" & database_full$avail_wlk_ajustada == 0),
  car = sum(database_full$modo_homologado_mod == "Auto" & database_full$avail_drive == 0),
  bicy = sum(database_full$modo_homologado_mod == "Bici" & database_full$avail_bici == 0),
  motorc = sum(database_full$modo_homologado_mod == "Moto" & database_full$avail_moto == 0),
  transit = sum(database_full$modo_homologado_mod == "Transporte publico" & database_full$avail_transit == 0)
)

cat("\nElegidos pero no disponibles:\n")
print(problemas_avail)

if (any(problemas_avail > 0)) {
  stop("Hay observaciones cuyo modo elegido aparece como no disponible")
}

# ================================================================= #
# 4. SPLIT 80/20 POR PERSONA
# ================================================================= #

set.seed(SEED_SPLIT)

ids <- unique(database_full$key_pers)
n_train_ids <- floor(0.80 * length(ids))
train_ids <- sample(ids, size = n_train_ids, replace = FALSE)

database_train <- database_full %>%
  filter(key_pers %in% train_ids) %>%
  arrange(key_pers)

database_test <- database_full %>%
  filter(!key_pers %in% train_ids) %>%
  arrange(key_pers)

cat("\n========================================\n")
cat("SPLIT 80/20 POR PERSONA\n")
cat("========================================\n")
cat("TRAIN - personas:", n_distinct(database_train$key_pers),
    "| viajes:", nrow(database_train), "\n")
cat("TEST  - personas:", n_distinct(database_test$key_pers),
    "| viajes:", nrow(database_test), "\n")
cat("Personas compartidas train/test:",
    length(intersect(unique(database_train$key_pers), unique(database_test$key_pers))), "\n")

# ================================================================= #
# 5. PARAMETROS MNL
# ================================================================= #

apollo_beta <- c(
  asc_walk        = 0,
  asc_car         = 0,
  asc_bicy        = 0,
  asc_motorc      = 0,
  asc_transit     = 0,

  b_mujer_w       = 0,
  b_mujer_t       = 0,
  b_mujer_b       = 0,
  b_mujer_m       = 0,

  b_SES_bajo_w_o  = 0,
  b_SES_alto_w_o  = 0,

  b_SES_bajo_t_o  = 0,
  b_SES_alto_t_o  = 0,

  b_SES_bajo_b_o  = 0,
  b_SES_alto_b_o  = 0,

  b_SES_bajo_m_o  = 0,
  b_SES_alto_m_o  = 0,

  b_tt             = 0,
  b_cost           = 0
)

apollo_fixed <- c("asc_car")

# ================================================================= #
# 6. FUNCION DE PROBABILIDADES
# ================================================================= #

apollo_probabilities <- function(apollo_beta, apollo_inputs, functionality = "estimate") {

  apollo_attach(apollo_beta, apollo_inputs)
  on.exit(apollo_detach(apollo_beta, apollo_inputs))

  P <- list()
  V <- list()

  # VERSION B: TIEMPOS API EXPLICITOS

  V[["walk"]] <-
    asc_walk +
    b_tt * t_wlk_min +
    b_SES_bajo_w_o * estrato_bajo_o +
    b_SES_alto_w_o * estrato_alto_o +
    b_mujer_w * mujer

  V[["car"]] <-
    asc_car +
    b_tt * t_auto_API_min +
    b_cost * cost_car_kcop

  V[["bicy"]] <-
    asc_bicy +
    b_tt * t_bici +
    b_SES_bajo_b_o * estrato_bajo_o +
    b_SES_alto_b_o * estrato_alto_o +
    b_mujer_b * mujer

  V[["motorc"]] <-
    asc_motorc +
    b_tt * t_moto_min +
    b_cost * cost_motorc_kcop +
    b_SES_bajo_m_o * estrato_bajo_o +
    b_SES_alto_m_o * estrato_alto_o +
    b_mujer_m * mujer

  V[["transit"]] <-
    asc_transit +
    b_tt * t_transit_min +
    b_cost * cost_transit_kcop +
    b_SES_bajo_t_o * estrato_bajo_o +
    b_SES_alto_t_o * estrato_alto_o +
    b_mujer_t * mujer

  mnl_settings <- list(
    alternatives = c(
      walk    = "A pie",
      car     = "Auto",
      bicy    = "Bici",
      motorc  = "Moto",
      transit = "Transporte publico"
    ),
    avail = list(
      walk    = avail_wlk_ajustada,
      car     = avail_drive,
      bicy    = avail_bici,
      motorc  = avail_moto,
      transit = avail_transit
    ),
    choiceVar = modo_homologado_mod,
    utilities = V
  )

  P[["model"]] <- apollo_mnl(mnl_settings, functionality)
  P <- apollo_panelProd(P, apollo_inputs, functionality)
  P <- apollo_prepareProb(P, apollo_inputs, functionality)

  return(P)
}

# ================================================================= #
# 7. ESTIMACION SOBRE TRAIN 80%
# ================================================================= #

database <- database_train

apollo_control <- list(
  modelName       = paste0("MNL_", ANIO, "_B_TODO_API_TRAIN80"),
  modelDescr      = paste0("MNL Bogota ", ANIO, " - Version B todo API - train 80%"),
  indivID         = "key_pers",
  panelData       = TRUE,
  outputDirectory = paste0("output_", ANIO, "_B_TODO_API_TRAIN80"),
  nCores          = 1
)

apollo_inputs <- apollo_validateInputs()

model_train <- apollo_estimate(
  apollo_beta,
  apollo_fixed,
  apollo_probabilities,
  apollo_inputs
)

apollo_modelOutput(
  model_train,
  modelOutput_settings = list(printOutliers = TRUE)
)

# ================================================================= #
# 8. PREDICCION MANUAL EN TEST 20%
# ================================================================= #

predict_mnl_test <- function(df, beta) {

  getb <- function(nombre) unname(beta[nombre])

  U <- cbind(
    walk =
      getb("asc_walk") +
      getb("b_tt") * df$t_wlk_min +
      getb("b_SES_bajo_w_o") * df$estrato_bajo_o +
      getb("b_SES_alto_w_o") * df$estrato_alto_o +
      getb("b_mujer_w") * df$mujer,

    car =
      getb("asc_car") +
      getb("b_tt") * df$t_auto_API_min +
      getb("b_cost") * df$cost_car_kcop,

    bicy =
      getb("asc_bicy") +
      getb("b_tt") * df$t_bici +
      getb("b_SES_bajo_b_o") * df$estrato_bajo_o +
      getb("b_SES_alto_b_o") * df$estrato_alto_o +
      getb("b_mujer_b") * df$mujer,

    motorc =
      getb("asc_motorc") +
      getb("b_tt") * df$t_moto_min +
      getb("b_cost") * df$cost_motorc_kcop +
      getb("b_SES_bajo_m_o") * df$estrato_bajo_o +
      getb("b_SES_alto_m_o") * df$estrato_alto_o +
      getb("b_mujer_m") * df$mujer,

    transit =
      getb("asc_transit") +
      getb("b_tt") * df$t_transit_min +
      getb("b_cost") * df$cost_transit_kcop +
      getb("b_SES_bajo_t_o") * df$estrato_bajo_o +
      getb("b_SES_alto_t_o") * df$estrato_alto_o +
      getb("b_mujer_t") * df$mujer
  )

  A <- cbind(
    walk    = df$avail_wlk_ajustada,
    car     = df$avail_drive,
    bicy    = df$avail_bici,
    motorc  = df$avail_moto,
    transit = df$avail_transit
  )

  U[A == 0] <- -Inf

  # Softmax estable numericamente
  maxU <- apply(U, 1, max)
  expU <- exp(U - maxU)
  expU[A == 0] <- 0
  probs <- expU / rowSums(expU)

  return(probs)
}

probs_test <- predict_mnl_test(database_test, model_train$estimate)

map_choice <- c(
  "A pie" = "walk",
  "Auto" = "car",
  "Bici" = "bicy",
  "Moto" = "motorc",
  "Transporte publico" = "transit"
)

actual_key <- unname(map_choice[database_test$modo_homologado_mod])
actual_col <- match(actual_key, colnames(probs_test))

if (any(is.na(actual_col))) {
  stop("Hay categorias de eleccion en TEST que no estan mapeadas")
}

p_elegida <- probs_test[cbind(seq_len(nrow(database_test)), actual_col)]
p_elegida <- pmax(p_elegida, 1e-300)

LL_test <- sum(log(p_elegida))
logloss_test <- -mean(log(p_elegida))

# LL de referencia: utilidades iguales entre alternativas disponibles
n_avail_test <- rowSums(cbind(
  database_test$avail_wlk_ajustada,
  database_test$avail_drive,
  database_test$avail_bici,
  database_test$avail_moto,
  database_test$avail_transit
))

LL0_test <- sum(log(1 / n_avail_test))
rho2_test <- 1 - (LL_test / LL0_test)

pred_key <- colnames(probs_test)[max.col(probs_test, ties.method = "first")]
reverse_map <- setNames(names(map_choice), map_choice)
pred_choice <- unname(reverse_map[pred_key])

accuracy_test <- mean(pred_choice == database_test$modo_homologado_mod)

majority_train <- names(which.max(table(database_train$modo_homologado_mod)))
accuracy_majority <- mean(database_test$modo_homologado_mod == majority_train)

cat("\n========================================\n")
cat("FIT OUT-OF-SAMPLE - TEST 20%\n")
cat("========================================\n")
cat("LL test:", round(LL_test, 3), "\n")
cat("LL(0) test:", round(LL0_test, 3), "\n")
cat("Rho2 test:", round(rho2_test, 4), "\n")
cat("Log-loss test:", round(logloss_test, 4), "\n")
cat("Accuracy test:", round(accuracy_test, 4), "\n")
cat("Baseline modo mayoritario (", majority_train, "):",
    round(accuracy_majority, 4), "\n", sep = "")
cat("Probabilidad promedio asignada al modo observado:",
    round(mean(p_elegida), 4), "\n")

cat("\nMatriz de confusion - TEST:\n")
print(table(
  Observado = database_test$modo_homologado_mod,
  Predicho = pred_choice
))

# ================================================================= #
# 9. MODELO FINAL CON 100% DE LOS DATOS
# ================================================================= #

database <- database_full %>% arrange(key_pers)

apollo_control <- list(
  modelName       = paste0("MNL_", ANIO, "_B_TODO_API_FINAL"),
  modelDescr      = paste0("MNL Bogota ", ANIO, " - Version B todo API - muestra completa"),
  indivID         = "key_pers",
  panelData       = TRUE,
  outputDirectory = paste0("output_", ANIO, "_B_TODO_API_FINAL"),
  nCores          = 1
)

apollo_inputs <- apollo_validateInputs()

model_final <- apollo_estimate(
  apollo_beta,
  apollo_fixed,
  apollo_probabilities,
  apollo_inputs
)

modelOutput_settings <- list(printOutliers = TRUE)

apollo_modelOutput(
  model_final,
  modelOutput_settings = modelOutput_settings
)

apollo_saveOutput(
  model_final,
  saveOutput_settings = list(printOutliers = TRUE)
)

# ================================================================= #
# 10. VTT DEL MODELO FINAL
# ================================================================= #

beta_time <- unname(model_final$estimate["b_tt"])
beta_cost <- unname(model_final$estimate["b_cost"])

# b_cost esta por miles de COP; b_tt esta por minuto.
VTT_COP_min <- (beta_time / beta_cost) * 1000
VTT_COP_hour <- VTT_COP_min * 60

cat("\n========================================\n")
cat("VALOR DEL AHORRO DE TIEMPO -", ANIO, "B TODO API\n")
cat("========================================\n")
cat("Beta tiempo:", beta_time, "\n")
cat("Beta costo:", beta_cost, "\n")
cat("VTT COP/min:", VTT_COP_min, "\n")
cat("VTT COP/hora:", VTT_COP_hour, "\n")

if (beta_time < 0 && beta_cost < 0) {
  cat("Signos economicos esperados: SI\n")
} else {
  cat("ATENCION: alguno de los signos de tiempo/costo no es el esperado.\n")
}
