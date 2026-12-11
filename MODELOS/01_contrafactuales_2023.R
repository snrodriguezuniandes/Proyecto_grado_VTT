# ============================================================================
# TESIS VTT BOGOTA | CONTRAFACTUALES LOGIT MULTINOMIAL 2023
# Especificacion: VERSION B TODO API, 4 modos, TT_ACTIVO_FINAL
# No reestima Apollo. Reproduce utilidades y probabilidades con betas guardados.
# R base: no requiere paquetes adicionales.
# ============================================================================

# PASO 0. CONFIGURAR CARPETA
# Colocar en una MISMA carpeta este script, los archivos base_2023_VERSION_B.csv
# y MNL_2023_B_TODO_API_4MODOS_TT_ACTIVO_FINAL_estimates.csv.
# En RStudio: Session > Set Working Directory > To Source File Location.
# O ejecutar setwd("C:/ruta/a/la/carpeta") antes de source().

# =====================================================
# 1. RUTAS DE ARCHIVOS
# =====================================================

# Carpeta principal: base de datos y resultados
DIR_DATA <- "C:/Users/usuario/OneDrive/Desktop/Maestria/TESIS/Modelos R/LOGIT/LOGIT FINAL/Data"

# Carpeta donde están los betas estimados
DIR_BETAS <- file.path(
  DIR_DATA,
  "output_2023_B_TODO_API_4MODOS_TT_ACTIVO_FINAL"
)

# Archivos de entrada
ARCHIVO_BASE <- file.path(DIR_DATA, "base_2023_VERSION_B.csv")

ARCHIVO_BETAS <- file.path(
  DIR_BETAS,
  "MNL_2023_B_TODO_API_4MODOS_TT_ACTIVO_FINAL_estimates.csv"
)

# Carpeta de resultados
DIR_RESULTADOS <- file.path(DIR_DATA, "Resultados_contrafactuales_2023")

# Crear carpeta de resultados si no existe
dir.create(DIR_RESULTADOS, recursive = TRUE, showWarnings = FALSE)

# Verificar que existan los archivos
stopifnot(file.exists(ARCHIVO_BASE))
stopifnot(file.exists(ARCHIVO_BETAS))

if (!file.exists(ARCHIVO_BASE) || !file.exists(ARCHIVO_BETAS)) {
  stop("No encuentro la base o el CSV de estimates. Revisa getwd() y coloca los 3 archivos juntos.")
}
dir.create(CARPETA_SALIDA, showWarnings = FALSE, recursive = TRUE)

# PASO 1. CARGAR Y REPRODUCIR LA BASE DE ESTIMACION
base <- read.csv(ARCHIVO_BASE, sep = ";", header = TRUE,
                 check.names = FALSE, stringsAsFactors = FALSE)

TIMES_API <- c("t_wlk_min", "t_auto_API_min", "t_bici",
               "t_moto_min", "t_transit_min")
VARS_ORIG <- c("key_pers", "modo_homologado_mod", "sexo", "estra_hg",
               "avail_wlk_ajustada", "avail_bici", "avail_drive",
               "avail_moto", "avail_transit", TIMES_API,
               "costo_vj_drive_general_representativo",
               "costo_vj_moto_general", "costo_vj_transit_general")
stopifnot(all(VARS_ORIG %in% names(base)))

n_original <- nrow(base)
base <- base[!is.na(base$modo_homologado_mod) &
             base$modo_homologado_mod != "Otros", , drop = FALSE]
n_sin_otros <- nrow(base)
# Importante: este filtro estaba comentado en el script antiguo,
# pero es necesario para replicar exactamente el modelo TT_ACTIVO_FINAL.
base <- base[complete.cases(base[, TIMES_API, drop = FALSE]), , drop = FALSE]
base <- base[order(base$key_pers), , drop = FALSE]
row.names(base) <- NULL

base$modo_4 <- ifelse(base$modo_homologado_mod %in% c("A pie", "Bici"),
                      "Activo", base$modo_homologado_mod)
base$avail_active <- as.integer(base$avail_wlk_ajustada == 1 |
                                  base$avail_bici == 1)
base$t_active_min <- ifelse(
  base$avail_wlk_ajustada == 1 & base$avail_bici == 1,
  pmin(base$t_wlk_min, base$t_bici),
  ifelse(base$avail_wlk_ajustada == 1, base$t_wlk_min,
         ifelse(base$avail_bici == 1, base$t_bici, 0))
)
base$cost_car_kcop <- base$costo_vj_drive_general_representativo / 1000
base$cost_motorc_kcop <- base$costo_vj_moto_general / 1000
base$cost_transit_kcop <- base$costo_vj_transit_general / 1000
base$estrato_bajo_o <- as.integer(base$estra_hg %in% c(1, 2))
base$estrato_alto_o <- as.integer(base$estra_hg %in% c(5, 6))
# Reproducimos exactamente la codificacion de la estimacion original:
# toda categoria distinta de Mujer se codifico como 0.
# NO interpretar ese 0 como equivalente a 'Hombre' en analisis demograficos.
base$mujer <- as.integer(base$sexo == "Mujer")

VARS_MODEL <- c("t_active_min", "t_auto_API_min", "t_moto_min",
                "t_transit_min", "cost_car_kcop", "cost_motorc_kcop",
                "cost_transit_kcop", "estrato_bajo_o", "estrato_alto_o",
                "mujer", "avail_active", "avail_drive", "avail_moto",
                "avail_transit")
if (!all(complete.cases(base[, VARS_MODEL, drop = FALSE]))) {
  stop("Faltan datos en variables del modelo. No se pueden reproducir las probabilidades.")
}
if (nrow(base) != 13861L || length(unique(base$key_pers)) != 13741L) {
  stop("La muestra no coincide con la estimacion: esperados 13861 viajes / 13741 personas; obtenidos ",
       nrow(base), " / ", length(unique(base$key_pers)))
}
cat("MUESTRA | Original:", n_original,
    "| sin Otros:", n_sin_otros,
    "| final:", nrow(base), "\n")

# PASO 2. COEFICIENTES REALES Y UTILIDADES
est <- read.csv(ARCHIVO_BETAS, check.names = FALSE,
                stringsAsFactors = FALSE, row.names = 1)
stopifnot("Estimate" %in% names(est))
b <- setNames(as.numeric(est$Estimate), rownames(est))
NECESARIOS <- c("asc_active", "asc_car", "asc_motorc", "asc_transit",
                "b_mujer_active", "b_mujer_t", "b_mujer_m",
                "b_SES_bajo_a_o", "b_SES_alto_a_o",
                "b_SES_bajo_t_o", "b_SES_alto_t_o",
                "b_SES_bajo_m_o", "b_SES_alto_m_o",
                "b_tt", "b_tt_active", "b_cost")
stopifnot(all(NECESARIOS %in% names(b)), all(is.finite(b[NECESARIOS])))

# La variable de costo esta medida en MILES de pesos.
# El coeficiente del modo activo es b_tt_active (NO b_tt).
calcular_probabilidades <- function(df, coef = b) {
  U <- cbind(
    active = coef["asc_active"] + coef["b_tt_active"] * df$t_active_min +
      coef["b_SES_bajo_a_o"] * df$estrato_bajo_o +
      coef["b_SES_alto_a_o"] * df$estrato_alto_o +
      coef["b_mujer_active"] * df$mujer,
    car = coef["asc_car"] + coef["b_tt"] * df$t_auto_API_min +
      coef["b_cost"] * df$cost_car_kcop,
    motorc = coef["asc_motorc"] + coef["b_tt"] * df$t_moto_min +
      coef["b_cost"] * df$cost_motorc_kcop +
      coef["b_SES_bajo_m_o"] * df$estrato_bajo_o +
      coef["b_SES_alto_m_o"] * df$estrato_alto_o +
      coef["b_mujer_m"] * df$mujer,
    transit = coef["asc_transit"] + coef["b_tt"] * df$t_transit_min +
      coef["b_cost"] * df$cost_transit_kcop +
      coef["b_SES_bajo_t_o"] * df$estrato_bajo_o +
      coef["b_SES_alto_t_o"] * df$estrato_alto_o +
      coef["b_mujer_t"] * df$mujer
  )
  A <- cbind(active = df$avail_active, car = df$avail_drive,
             motorc = df$avail_moto, transit = df$avail_transit)
  if (!all(A %in% c(0, 1)) || any(rowSums(A) == 0)) {
    stop("Disponibilidades invalidas: debe existir al menos un modo por viaje.")
  }
  U[A == 0] <- -Inf
  maxU <- apply(U, 1, max)
  expU <- exp(U - maxU)
  expU[A == 0] <- 0
  P <- expU / rowSums(expU)
  if (any(!is.finite(P)) || any(abs(rowSums(P) - 1) > 1e-10)) {
    stop("Probabilidades invalidas")
  }
  P
}

P_base <- calcular_probabilidades(base)
modo_idx <- match(base$modo_4,
                  c("Activo", "Auto", "Moto", "Transporte publico"))
if (anyNA(modo_idx)) stop("Se encontro una eleccion sin correspondencia")
p_observada <- P_base[cbind(seq_len(nrow(base)), modo_idx)]
if (any(p_observada <= 0)) stop("Alguna alternativa observada figura no disponible")
LL_base <- sum(log(p_observada))
LL_ESPERADA <- -7196.14
cat("LOG-VEROSIMILITUD RECONSTRUIDA:", sprintf("%.6f", LL_base), "\n")
if (abs(LL_base - LL_ESPERADA) > 0.02) {
  stop("La LL reconstruida NO coincide con el modelo Apollo. No correr escenarios.")
}
cat("VALIDACION EXITOSA: modelo reproducido sin reestimar.\n")

write.csv(data.frame(key_pers = base$key_pers,
                     modo_observado = base$modo_4, P_base,
                     check.names = FALSE),
          file.path(CARPETA_SALIDA, "01_probabilidades_base_2023.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# PASO 3. SIMULADOR: MODIFICAR ATRIBUTOS, NO COEFICIENTES
# Todos los incrementos de costo son en COP 2023 (no miles).
# Los cambios en tiempo son en minutos.
# Vector afectados: TRUE/FALSE de longitud nrow(base).
simular <- function(nombre, df = base, afectados = rep(TRUE, nrow(base)),
                    costo_auto = 0, costo_moto = 0, costo_tp = 0,
                    tiempo_tp = 0) {
  if (length(afectados) != nrow(df) || anyNA(afectados)) {
    stop("El vector de viajes afectados tiene un largo incorrecto o NA")
  }
  afectados <- as.logical(afectados)
  df_esc <- df
  df_esc$cost_car_kcop[afectados] <-
    df_esc$cost_car_kcop[afectados] + costo_auto / 1000
  df_esc$cost_motorc_kcop[afectados] <-
    df_esc$cost_motorc_kcop[afectados] + costo_moto / 1000
  df_esc$cost_transit_kcop[afectados] <-
    df_esc$cost_transit_kcop[afectados] + costo_tp / 1000
  df_esc$t_transit_min[afectados] <-
    df_esc$t_transit_min[afectados] + tiempo_tp
  if (any(df_esc$cost_car_kcop < 0) ||
      any(df_esc$cost_motorc_kcop < 0) ||
      any(df_esc$cost_transit_kcop < 0) ||
      any(df_esc$t_transit_min < 0)) {
    stop("Un escenario produjo costos o tiempos negativos. Revisar.")
  }
  P_nueva <- calcular_probabilidades(df_esc)
  P_original <- calcular_probabilidades(df)

  extraer_resumen <- function(idx, universo) {
    if (!any(idx)) return(NULL)
    data.frame(escenario = nombre, universo = universo,
               modo = colnames(P_original),
               base_pct = 100 * colMeans(P_original[idx, , drop = FALSE]),
               escenario_pct = 100 * colMeans(P_nueva[idx, , drop = FALSE]),
               cambio_pp = 100 * (colMeans(P_nueva[idx, , drop = FALSE]) -
                                  colMeans(P_original[idx, , drop = FALSE])),
               n_viajes_universo = sum(idx),
               n_viajes_afectados_total = sum(afectados),
               row.names = NULL)
  }
  # Cambios entre toda la muestra y dentro del subgrupo afectado.
  # Los promedios son por viaje, SIN factores de expansion.
  rbind(extraer_resumen(rep(TRUE, nrow(df)), "Toda la muestra"),
        extraer_resumen(afectados, "Solo viajes afectados"))
}

resultados <- list()
agregar <- function(x) resultados[[length(resultados) + 1L]] <<- x

# Control: escenario de cero cambios debe arrojar 0 pp en los cuatro modos.
control <- simular("Control sin cambios")
stopifnot(all(abs(control$cambio_pp) < 1e-9))

# ESCENARIO A: tarifa del transporte publico (a toda la muestra)
for (aumento in c(-500, 500, 1000, 2000, 3000)) {
  agregar(simular(paste0("Tarifa TP ", ifelse(aumento > 0, "+", ""), aumento, " COP"),
                 costo_tp = aumento))
}

# ESCENARIO B: cobro a automoviles con DESTINO en Santa Fe o La Candelaria.
# IMPORTANTE: es una PROXY geografica del centro, NO la delimitacion de
# un cordon de peaje ni identifica viajes que atraviesan el centro.
if ("localidad_des" %in% names(base)) {
  localidad <- iconv(as.character(base$localidad_des), from = "", to = "ASCII//TRANSLIT")
  localidad <- tolower(trimws(localidad))
  centro <- !is.na(localidad) & localidad %in% c("santa fe", "santafe", "la candelaria", "candelaria")
  cat("Viajes con destino en localidades proxy centro:", sum(centro), "\n")
  if (sum(centro) > 0) {
    for (valor in c(2000, 5000, 10000)) {
      agregar(simular(paste0("Recargo auto al centro +", valor, " COP"),
                     afectados = centro, costo_auto = valor))
    }
  } else warning("No se identificaron destinos en Santa Fe/Candelaria. Revisar localidad_des")
} else warning("No hay columna localidad_des: no se simulo recargo al centro")

# ESCENARIO C: hora pico (06:00-09:00 o 17:00-20:00).
# hora_ini en esta base es hora decimal; ejemplo: 6.5 = 06:30.
# Se cobra SOLO al auto y SOLO a viajes dentro de la franja.
if ("hora_ini" %in% names(base)) {
  hora <- suppressWarnings(as.numeric(base$hora_ini))
  pico <- is.finite(hora) & ((hora >= 6 & hora < 9) | (hora >= 17 & hora < 20))
  cat("Viajes en franjas pico hipoteticas:", sum(pico), "\n")
  for (valor in c(2000, 5000)) {
    agregar(simular(paste0("Recargo auto hora pico +", valor, " COP"),
                   afectados = pico, costo_auto = valor))
  }
} else warning("No hay hora_ini: no se simulo cobro en hora pico")

# ESCENARIO D: mayores costos generalizados de motocicleta.
# Esto NO debe llamarse eliminacion de subsidio sin documentar un subsidio real.
for (valor in c(1000, 2000, 5000)) {
  agregar(simular(paste0("Costo moto +", valor, " COP"), costo_moto = valor))
}

# ESCENARIO E: mejorar tiempos de transporte publico en 5 o 10 min.
# Reducir el tiempo solo para viajes cuyo tiempo actual permite esa reduccion.
for (minutos in c(5, 10)) {
  elegibles <- base$t_transit_min >= minutos
  agregar(simular(paste0("Tiempo TP -", minutos, " min"),
                 afectados = elegibles, tiempo_tp = -minutos))
}

res <- do.call(rbind, resultados)
rownames(res) <- NULL
write.csv(res, file.path(CARPETA_SALIDA, "02_resultados_escenarios.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# PASO 4. ANALISIS POR SEXO (SOLO Hombre y Mujer)
# Descriptivo: grupos tienen atributos y disponibilidades distintos.
sexos_validos <- base$sexo %in% c("Hombre", "Mujer")
cat("Casos fuera de comparacion Hombre/Mujer:", sum(!sexos_validos), "\n")
tab_sexo <- do.call(rbind, lapply(c("Hombre", "Mujer"), function(s) {
  idx <- sexos_validos & base$sexo == s
  data.frame(sexo = s, modo = colnames(P_base),
             participacion_predicha_pct = 100 * colMeans(P_base[idx, , drop = FALSE]),
             n_viajes = sum(idx))
}))
write.csv(tab_sexo, file.path(CARPETA_SALIDA, "03_participacion_predicha_por_sexo.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# Odds ratios mujeres vs hombres, siempre contra la alternativa Auto.
# Nota: odds ratio NO es razon de probabilidades absolutas.
ors <- data.frame(
  comparacion = c("Activo vs auto", "Moto vs auto", "Transporte publico vs auto"),
  coeficiente_mujer = unname(b[c("b_mujer_active", "b_mujer_m", "b_mujer_t")]),
  OR = exp(unname(b[c("b_mujer_active", "b_mujer_m", "b_mujer_t")]))
)
write.csv(ors, file.path(CARPETA_SALIDA, "04_odds_ratios_sexo.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# Comparacion AJUSTADA: misma muestra, todos los atributos constantes,
# cambiando exclusivamente la dummy mujer del modelo estimado.
# Es una diferencia modelada, NO causal.
base_h <- base[sexos_validos, , drop = FALSE]
base_m <- base_h
base_h$mujer <- 0L
base_m$mujer <- 1L
p_h <- calcular_probabilidades(base_h)
p_m <- calcular_probabilidades(base_m)
comparacion_ajustada <- data.frame(
  modo = colnames(p_h),
  hombre_pct = 100 * colMeans(p_h),
  mujer_pct = 100 * colMeans(p_m),
  diferencia_mujer_menos_hombre_pp = 100 * (colMeans(p_m) - colMeans(p_h)),
  n_perfiles_comparados = nrow(base_h)
)
write.csv(comparacion_ajustada,
          file.path(CARPETA_SALIDA, "05_comparacion_ajustada_sexo.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# PASO 5. REPORTE DE CONTROL Y CONCLUSIONES PRELIMINARES
sink(file.path(CARPETA_SALIDA, "00_control_modelo.txt"))
cat("TESIS VTT - CONTROL REPRODUCCION LOGIT 2023 TT ACTIVO\n")
cat("Fecha:", as.character(Sys.Date()), "\n")
cat("Viajes:", nrow(base), "\nPersonas:", length(unique(base$key_pers)), "\n")
cat("LL reconstruida:", format(LL_base, digits = 12), "\n")
cat("LL reportada por Apollo: -7196.14\n")
cat("Probabilidades suman 1: ", all(abs(rowSums(P_base) - 1) < 1e-10), "\n")
cat("Beta costo por miles COP:", b["b_cost"], "\n")
cat("Beta tiempo motorizado:", b["b_tt"], "\n")
cat("Beta tiempo activo:", b["b_tt_active"], "\n")
cat("Promedio probabilidades base (%):\n")
print(round(colMeans(P_base) * 100, 4))
cat("\nADVERTENCIAS:\n")
cat("- Escenarios hipoteticos con COP de 2023, no tarifas oficiales.\n")
cat("- Resultados NO ponderados por factores de expansion.\n")
cat("- Solo viajes al trabajo en la muestra; no son totales de Bogotá.\n")
cat("- Sin ajustes endogenos de congestion, horarios, destino ni oferta.\n")
cat("- Cobro al centro usa destino en dos localidades: aproximacion.\n")
cat("- Cambios por sexo no deben interpretarse causalmente.\n")
sink()

cat("\n==========================================\n")
cat("FINALIZADO. Archivos guardados en:", normalizePath(CARPETA_SALIDA), "\n")
cat("==========================================\n")
cat("\nResumen de escenarios | Toda la muestra | Transporte publico:\n")
print(res[res$universo == "Toda la muestra" & res$modo == "transit",
          c("escenario", "base_pct", "escenario_pct", "cambio_pp", "n_viajes_afectados_total")],
      row.names = FALSE, digits = 5)
cat("\nOdds ratios por sexo:\n")
print(ors, row.names = FALSE)
