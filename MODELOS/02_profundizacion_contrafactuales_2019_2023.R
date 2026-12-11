# =====================================================================
# TESIS VTT | FASE 2: CONTRAFACTUALES POR SEXO / ESTRATO + 2019 VS 2023
# Estimaciones existentes: MNL B TODO API 4 MODOS TT_ACTIVO_FINAL.
# No reentrena Apollo. Requiere R base y los archivos originales.
# =====================================================================

# PASO 0. RUTAS Y OPCIONES
DIR_DATA <- "C:/Users/usuario/OneDrive/Desktop/Maestria/TESIS/Modelos R/LOGIT/LOGIT FINAL/Data"
DIR_SALIDA <- file.path(DIR_DATA, "Resultados_contrafactuales_fase2")
dir.create(DIR_SALIDA, showWarnings = FALSE, recursive = TRUE)
ANIOS <- c(2019, 2023)
B_SIM <- 300L      # muestras Monte Carlo de betas para IC, si hay matriz robusta disponible
SEED_IC <- 20261124L
set.seed(SEED_IC)
MODOS <- c("active", "car", "motorc", "transit")

# Alternativa de referencia: auto; costo en miles de COP del ano del modelo.
# No combinar aumentos nominales 2019/2023 como si fueran valores reales comparables.

# PASO 1. LECTURA / RECONSTRUCCION IDENTICA DE LAS DOS MUESTRAS
preparar <- function(anio) {
  f <- file.path(DIR_DATA, paste0("base_", anio, "_VERSION_B.csv"))
  stopifnot(file.exists(f))
  d <- read.csv(f, sep = ";", check.names = FALSE, stringsAsFactors = FALSE)
  tiempos <- c("t_wlk_min", "t_auto_API_min", "t_bici", "t_moto_min", "t_transit_min")
  d <- d[!is.na(d$modo_homologado_mod) & d$modo_homologado_mod != "Otros", , drop = FALSE]
  d <- d[complete.cases(d[, tiempos, drop = FALSE]), , drop = FALSE]
  d <- d[order(d$key_pers), , drop = FALSE]
  rownames(d) <- NULL
  d$modo_4 <- ifelse(d$modo_homologado_mod %in% c("A pie", "Bici"), "Activo", d$modo_homologado_mod)
  d$avail_active <- as.integer(d$avail_wlk_ajustada == 1 | d$avail_bici == 1)
  d$t_active_min <- ifelse(d$avail_wlk_ajustada == 1 & d$avail_bici == 1,
                           pmin(d$t_wlk_min, d$t_bici),
                           ifelse(d$avail_wlk_ajustada == 1, d$t_wlk_min,
                                  ifelse(d$avail_bici == 1, d$t_bici, 0)))
  d$cost_car_kcop <- d$costo_vj_drive_general_representativo / 1000
  d$cost_motorc_kcop <- d$costo_vj_moto_general / 1000
  d$cost_transit_kcop <- d$costo_vj_transit_general / 1000
  d$estrato_bajo_o <- as.integer(d$estra_hg %in% c(1, 2))
  d$estrato_alto_o <- as.integer(d$estra_hg %in% c(5, 6))
  d$mujer <- as.integer(d$sexo == "Mujer")
  d$grupo_estrato <- ifelse(d$estra_hg %in% c(1, 2), "Bajo (1-2)",
                      ifelse(d$estra_hg %in% c(3, 4), "Medio (3-4)",
                      ifelse(d$estra_hg %in% c(5, 6), "Alto (5-6)", "Sin clasificar")))
  v <- c("t_active_min", "t_auto_API_min", "t_moto_min", "t_transit_min",
         "cost_car_kcop", "cost_motorc_kcop", "cost_transit_kcop",
         "estrato_bajo_o", "estrato_alto_o", "mujer", "avail_active",
         "avail_drive", "avail_moto", "avail_transit")
  stopifnot(all(complete.cases(d[, v, drop = FALSE])))
  esperados <- if (anio == 2019) c(12114, 11896) else c(13861, 13741)
  stopifnot(nrow(d) == esperados[1], length(unique(d$key_pers)) == esperados[2])
  d
}

cargar_betas <- function(anio) {
  prefijo <- paste0("MNL_", anio, "_B_TODO_API_4MODOS_TT_ACTIVO_FINAL")
  carpeta <- file.path(DIR_DATA, paste0("output_", anio, "_B_TODO_API_4MODOS_TT_ACTIVO_FINAL"))
  fe <- file.path(carpeta, paste0(prefijo, "_estimates.csv"))
  fr <- file.path(carpeta, paste0(prefijo, "_model.rds"))
  if (!file.exists(fe)) stop("Falta estimates: ", fe)
  e <- read.csv(fe, row.names = 1, check.names = FALSE)
  betas <- setNames(e$Estimate, rownames(e))
  betas <- betas[!is.na(betas)]
  stopifnot(all(c("asc_car", "b_tt", "b_tt_active", "b_cost", "b_mujer_t", "b_mujer_m") %in% names(betas)))
  list(beta = betas, tabla = e, archivo_rds = fr, prefijo = prefijo)
}

# PASO 2. PROBABILIDADES (MISMAS UTILIDADES DEL SCRIPT DE FASE 1)
probabilidades <- function(d, b) {
  U <- cbind(
    active = b["asc_active"] + b["b_tt_active"] * d$t_active_min +
      b["b_SES_bajo_a_o"] * d$estrato_bajo_o +
      b["b_SES_alto_a_o"] * d$estrato_alto_o + b["b_mujer_active"] * d$mujer,
    car = b["asc_car"] + b["b_tt"] * d$t_auto_API_min + b["b_cost"] * d$cost_car_kcop,
    motorc = b["asc_motorc"] + b["b_tt"] * d$t_moto_min +
      b["b_cost"] * d$cost_motorc_kcop +
      b["b_SES_bajo_m_o"] * d$estrato_bajo_o +
      b["b_SES_alto_m_o"] * d$estrato_alto_o + b["b_mujer_m"] * d$mujer,
    transit = b["asc_transit"] + b["b_tt"] * d$t_transit_min +
      b["b_cost"] * d$cost_transit_kcop +
      b["b_SES_bajo_t_o"] * d$estrato_bajo_o +
      b["b_SES_alto_t_o"] * d$estrato_alto_o + b["b_mujer_t"] * d$mujer)
  A <- cbind(active = d$avail_active, car = d$avail_drive,
             motorc = d$avail_moto, transit = d$avail_transit)
  stopifnot(all(A %in% c(0, 1)), all(rowSums(A) >= 1))
  U[A == 0] <- -Inf
  v <- apply(U, 1, max)
  e <- exp(U - v)
  e[A == 0] <- 0
  p <- e / rowSums(e)
  stopifnot(all(is.finite(p)), max(abs(rowSums(p) - 1)) < 1e-9)
  p
}

# PASO 3. DEFINICION EXPLICITA DE INTERVENCIONES
# Solo se modifica costo_auto. El universo "afectados" se refiere al
# grupo geograficamente/temporalmente elegible, no solo a conductores.
# Conservamos disponibilidades en cada viaje.
marcar_escenarios <- function(d) {
  loc <- tolower(trimws(iconv(as.character(d$localidad_des), from = "", to = "ASCII//TRANSLIT")))
  centro <- !is.na(loc) & loc %in% c("santa fe", "santafe", "la candelaria", "candelaria")
  hora <- suppressWarnings(as.numeric(d$hora_ini))
  pico <- is.finite(hora) & ((hora >= 6 & hora < 9) | (hora >= 17 & hora < 20))
  lista <- list(
    list(nombre = "Tarifa TP +1000", tipo = "tarifa_tp", valor = 1000, elegibles = rep(TRUE, nrow(d))),
    list(nombre = "Auto centro +5000", tipo = "costo_auto", valor = 5000, elegibles = centro),
    list(nombre = "Auto hora pico +5000", tipo = "costo_auto", valor = 5000, elegibles = pico),
    list(nombre = "Moto +2000", tipo = "costo_moto", valor = 2000, elegibles = rep(TRUE, nrow(d))),
    list(nombre = "TP tiempo -5min", tipo = "tiempo_tp", valor = -5,
         elegibles = is.finite(d$t_transit_min) & d$t_transit_min >= 5)
  )
  lista
}

aplicar <- function(d, esc) {
  x <- d
  ix <- esc$elegibles
  if (esc$tipo == "tarifa_tp") x$cost_transit_kcop[ix] <- x$cost_transit_kcop[ix] + esc$valor / 1000
  if (esc$tipo == "costo_auto") x$cost_car_kcop[ix] <- x$cost_car_kcop[ix] + esc$valor / 1000
  if (esc$tipo == "costo_moto") x$cost_motorc_kcop[ix] <- x$cost_motorc_kcop[ix] + esc$valor / 1000
  if (esc$tipo == "tiempo_tp") x$t_transit_min[ix] <- x$t_transit_min[ix] + esc$valor
  stopifnot(all(x$cost_transit_kcop >= 0), all(x$cost_car_kcop >= 0),
            all(x$cost_motorc_kcop >= 0), all(x$t_transit_min >= 0))
  x
}

# PASO 4. RESUMEN POR SEXO, ESTRATO Y UNIVERSO
# Resultados por viaje (sin expansion), NO cambios en numero de viajeros.
resumir_escenario <- function(d, p0, p1, esc, anio) {
  grupos <- list("Toda la muestra" = rep(TRUE, nrow(d)),
                 "Solo elegibles" = esc$elegibles,
                 "Elegibles con auto disponible" = esc$elegibles & d$avail_drive == 1)
  for (s in c("Hombre", "Mujer")) {
    grupos[[paste0("Sexo: ", s, " / toda la muestra")]] <- d$sexo == s
    grupos[[paste0("Sexo: ", s, " / elegibles")]] <- d$sexo == s & esc$elegibles
  }
  for (g in c("Bajo (1-2)", "Medio (3-4)", "Alto (5-6)")) {
    grupos[[paste0("Estrato: ", g, " / toda la muestra")]] <- d$grupo_estrato == g
    grupos[[paste0("Estrato: ", g, " / elegibles")]] <- d$grupo_estrato == g & esc$elegibles
  }
  out <- list()
  for (gn in names(grupos)) {
    idx <- grupos[[gn]]
    idx[is.na(idx)] <- FALSE
    if (sum(idx) == 0) next
    out[[length(out)+1]] <- data.frame(
      anio = anio, escenario = esc$nombre, grupo = gn,
      modo = MODOS, n_viajes_grupo = sum(idx), n_elegibles_total = sum(esc$elegibles),
      base_pct = 100 * colMeans(p0[idx, , drop = FALSE]),
      escenario_pct = 100 * colMeans(p1[idx, , drop = FALSE]),
      cambio_pp = 100 * colMeans((p1-p0)[idx, , drop = FALSE]))
  }
  do.call(rbind, out)
}

# PASO 5. MATRIZ DE COVARIANZA ROBUSTA PARA INCERTIDUMBRE
# NUNCA sustituir una covarianza completa por una matriz diagonal: las
# correlaciones entre coeficientes importan para intervalos de escenarios.
leer_cov_robusta <- function(rds_path, nombres) {
  if (!file.exists(rds_path)) return(NULL)
  modelo <- tryCatch(readRDS(rds_path), error = function(e) NULL)
  if (is.null(modelo)) return(NULL)
  candidatos <- c("robvarcov", "robVarCov", "robust_varcov", "robustVarCov")
  for (cn in candidatos) {
    M <- modelo[[cn]]
    if (is.matrix(M) && all(nombres %in% rownames(M)) &&
        all(nombres %in% colnames(M))) {
      M <- M[nombres, nombres, drop = FALSE]
      if (all(is.finite(M)) && max(abs(M - t(M))) < 1e-6) return((M+t(M))/2)
    }
  }
  NULL
}

muestrear_betas <- function(beta, cov, n) {
  # asc_car = 0 es fijo; Apollo omite su covarianza.
  libres <- setdiff(names(beta), "asc_car")
  stopifnot(all(libres %in% rownames(cov)))
  S <- cov[libres, libres, drop = FALSE]
  ev <- eigen(S, symmetric = TRUE)
  if (min(ev$values) < -1e-8) stop("Matriz robusta no semidefinida positiva")
  raiz <- ev$vectors %*% diag(sqrt(pmax(ev$values, 0)), nrow = length(libres))
  z <- matrix(rnorm(n * length(libres)), nrow = n)
  muestras <- z %*% t(raiz)
  muestras <- sweep(muestras, 2, beta[libres], "+")
  colnames(muestras) <- libres
  muestras
}

ic_scenario <- function(d, esc, beta, S, anio, B = 300L) {
  if (is.null(S)) return(NULL)
  # incertidumbre de estimacion de betas, NO del muestreo complejo de viajes
  muestras <- muestrear_betas(beta, S, B)
  ix <- esc$elegibles
  ix[is.na(ix)] <- FALSE
  g <- list("Toda la muestra" = rep(TRUE, nrow(d)), "Solo elegibles" = ix)
  g[["Sexo: Hombre / elegibles"]] <- ix & d$sexo == "Hombre"
  g[["Sexo: Mujer / elegibles"]] <- ix & d$sexo == "Mujer"
  for (k in c("Bajo (1-2)", "Medio (3-4)", "Alto (5-6)")) {
    g[[paste0("Estrato: ", k, " / elegibles")]] <- ix & d$grupo_estrato == k
  }
  # Precomputar datos escenario
  d1 <- aplicar(d, esc)
  arr <- lapply(g, function(z) if (sum(z, na.rm=TRUE) > 0) matrix(NA_real_, B, length(MODOS)) else NULL)
  for (j in seq_len(B)) {
    bj <- beta
    bj[colnames(muestras)] <- muestras[j, ]
    pb <- probabilidades(d, bj)
    ps <- probabilidades(d1, bj)
    dd <- 100 * (ps - pb)
    for (nm in names(g)) {
      if (is.null(arr[[nm]])) next
      arr[[nm]][j, ] <- colMeans(dd[g[[nm]], , drop = FALSE], na.rm = TRUE)
    }
  }
  salida <- list()
  for (nm in names(arr)) {
    a <- arr[[nm]]
    if (is.null(a)) next
    salida[[length(salida)+1]] <- data.frame(anio = anio, escenario = esc$nombre,
      grupo = nm, modo = MODOS,
      ic95_inf_pp = apply(a, 2, quantile, probs = 0.025, na.rm = TRUE),
      ic95_sup_pp = apply(a, 2, quantile, probs = 0.975, na.rm = TRUE),
      B = B, tipo_incertidumbre = "Parametrica: matriz robusta, betas normales")
  }
  do.call(rbind, salida)
}

# PASO 6. BUCLE PRINCIPAL EN 2019 Y 2023
res_esc <- list(); res_ic <- list(); res_or <- list(); res_sexo <- list(); res_calidad <- list()
for (anio in ANIOS) {
  cat("\n==================== ANIO", anio, "====================\n")
  d <- preparar(anio)
  info <- cargar_betas(anio)
  b <- info$beta
  p <- probabilidades(d, b)
  codigos <- match(d$modo_4, c("Activo", "Auto", "Moto", "Transporte publico"))
  stopifnot(all(is.finite(codigos)))
  ll <- sum(log(p[cbind(seq_len(nrow(d)), codigos)]))
  ll_esperada <- if (anio == 2019) -7614.45 else -7196.14
  if (abs(ll - ll_esperada) > 0.03) stop("LL NO coincide: ", anio, " -> ", ll)
  cat("Validacion LL correcta:", ll, "\n")
  res_calidad[[length(res_calidad)+1]] <- data.frame(anio=anio, viajes=nrow(d), personas=length(unique(d$key_pers)), LL=ll)

  # ODDS RATIOS: mujer frente a hombre; denominador auto.
  coef_sexo <- c(active = "b_mujer_active", motorc = "b_mujer_m", transit = "b_mujer_t")
  tab <- info$tabla
  tmp <- do.call(rbind, lapply(names(coef_sexo), function(m) {
    param <- coef_sexo[[m]]
    v <- tab[param, "Estimate"]
    se <- tab[param, "Rob.std.err."]
    data.frame(anio=anio, alternativa_vs_auto=m, beta=v, OR=exp(v),
               IC95_inf_OR=exp(v-1.96*se), IC95_sup_OR=exp(v+1.96*se),
               SE_robusto=se)
  }))
  res_or[[length(res_or)+1]] <- tmp

  # Comparacion AJUSTADA: mismos viajes (hombres/mujeres) ambos perfiles.
  validos <- d$sexo %in% c("Hombre", "Mujer")
  dh <- d[validos, , drop=FALSE]; dm <- dh
  dh$mujer <- 0L; dm$mujer <- 1L
  ph <- probabilidades(dh, b); pm <- probabilidades(dm, b)
  res_sexo[[length(res_sexo)+1]] <- data.frame(
    anio=anio, modo=MODOS,
    hombre_pct=100*colMeans(ph), mujer_pct=100*colMeans(pm),
    diferencia_mujer_menos_hombre_pp=100*colMeans(pm-ph),
    n_perfiles=nrow(dh))

  escenarios <- marcar_escenarios(d)
  S <- leer_cov_robusta(info$archivo_rds, setdiff(names(b), "asc_car"))
  if (is.null(S)) warning("No se encontro matriz de covarianza robusta en el RDS de ", anio,
                           ". Se generaran resultados puntuales pero no IC.")
  for (esc in escenarios) {
    p1 <- probabilidades(aplicar(d, esc), b)
    res_esc[[length(res_esc)+1]] <- resumir_escenario(d, p, p1, esc, anio)
    if (!is.null(S)) res_ic[[length(res_ic)+1]] <- ic_scenario(d, esc, b, S, anio, B_SIM)
  }
}

# PASO 7. EXPORTACION
exportar <- function(obj, nombre) {
  write.csv(do.call(rbind, obj), file.path(DIR_SALIDA, nombre), row.names=FALSE, fileEncoding="UTF-8")
}
exportar(res_calidad, "00_validacion_2019_2023.csv")
exportar(res_or, "01_odds_ratios_2019_2023.csv")
# Comparacion formal aproximada entre anos: OR_2023 / OR_2019.
# Supone estimaciones independientes de ambos anos; no corrige diseno complejo.
or_completos <- do.call(rbind, res_or)
comparacion_or <- do.call(rbind, lapply(unique(or_completos$alternativa_vs_auto), function(m) {
  a <- or_completos[or_completos$alternativa_vs_auto == m, , drop = FALSE]
  b19 <- a[a$anio == 2019, , drop = FALSE]
  b23 <- a[a$anio == 2023, , drop = FALSE]
  dif <- b23$beta - b19$beta
  se_dif <- sqrt(b19$SE_robusto^2 + b23$SE_robusto^2)
  data.frame(alternativa_vs_auto=m,
    OR_2019=b19$OR, OR_2023=b23$OR,
    razon_OR_2023_sobre_2019=exp(dif),
    IC95_inf_razon_OR=exp(dif-1.96*se_dif),
    IC95_sup_razon_OR=exp(dif+1.96*se_dif),
    p_aprox=2*pnorm(-abs(dif/se_dif)))
}))
write.csv(comparacion_or,
          file.path(DIR_SALIDA, "05_comparacion_odds_ratios_entre_anos.csv"),
          row.names=FALSE, fileEncoding="UTF-8")
exportar(res_sexo, "02_comparacion_ajustada_sexo_2019_2023.csv")
exportar(res_esc, "03_escenarios_por_sexo_estrato_2019_2023.csv")
if (length(res_ic) > 0) exportar(res_ic, "04_intervalos_escenarios_2019_2023.csv")
cat("\nFINALIZADO. Archivos en: ", DIR_SALIDA, "\n", sep="")
cat("NOTA: Los cambios entre 2019 y 2023 NO son causales ni prueban variacion estadistica entre anos.\n")
cat("NOTA: escenarios 2019/2023 usan incrementos NOMINALES del ano correspondiente.\n")
cat("NOTA: los IC reflejan solo incertidumbre parametrica, no diseno muestral ni especificacion.\n")
