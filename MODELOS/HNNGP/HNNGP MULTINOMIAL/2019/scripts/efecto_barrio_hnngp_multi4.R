# ================================================================
# EFECTO BARRIO DEL HNNGP MULTINOMIAL (4 ALTERNATIVAS)
# Cuantos puntos porcentuales sube o baja la probabilidad de usar transporte publico
# por la ubicacion del hogar, una vez descontadas las variables del modelo.
#
#   efecto = P(TP | modelo completo) - P(TP | modelo sin efecto espacial)
#
# - P(TP | modelo completo): proporcion de las simulaciones de la posterior (y_est)
#   en que el viaje eligio transporte publico. Incluye el efecto espacial w(s).
# - P(TP | sin efecto espacial): misma utilidad con los coeficientes de la posterior,
#   el error del modelo (tau2 = 1) y sin w(s).
# Se usa este calculo porque las corridas no guardaron w(s) (u_raw) por memoria.
#
# Uso: poner la carpeta del modelo y la ruta del shapefile de ZAT en la seccion 0
#      y correr todo el archivo. No modifica el .rds ni el CSV.
# ================================================================

rm(list = ls())
library(sf)
library(dplyr)
library(ggplot2)

# -------- 0. PARAMETROS --------
ANIO     <- 2019
CARPETA  <- "C:/Users/User/OneDrive/Documents/MIIA/TRABAJO DE GRADO I/TESIS/HNNGP/hnngp-bogota-multi4-2019"
RUTA_ZAT <- NULL      # shapefile de ZAT (el mismo del kriging). NULL = escoger con una ventana
COL_ZAT  <- "ZAT"     # nombre de la columna con el codigo de la ZAT en el shapefile
N_SIM    <- 1000      # muestras de la posterior para la probabilidad sin efecto espacial
MIN_VIAJES_ZAT <- 5   # ZAT con menos viajes quedan en gris en el mapa
SOLO_PRUEBA <- TRUE   # TRUE = solo el 20% de prueba (recomendado, ver nota abajo)

# Nota: en los viajes de entrenamiento, la utilidad de cada viaje se estima usando su propia
# eleccion, asi que P(TP | modelo completo) mezcla el efecto barrio con el error individual
# del viaje. En los viajes de prueba la eleccion no entra al modelo y su utilidad se predice
# solo con los viajes vecinos, de modo que la diferencia refleja el efecto espacial.

setwd(CARPETA)
dir.create("results/efecto_barrio", showWarnings = FALSE, recursive = TRUE)

# -------- 1. Resultados del modelo --------
r   <- readRDS(paste0("results/hnngp_multi4_", ANIO, "_hogar_M10_completa.rds"))
sd  <- r$stan_data
sim <- attr(r$fit, "sim")$samples                  # se lee sin necesidad de cargar rstan
draws <- function(p) unlist(lapply(sim, function(ch) ch[[p]]), use.names = FALSE)
N <- sd$N
cat("Viajes en el modelo:", N, "\n")

# -------- 2. P(modo | modelo completo), desde y_est --------
cat("Calculando la probabilidad con efecto espacial (puede tardar unos minutos)...\n")
p_full <- matrix(NA_real_, N, 4)
for (i in seq_len(N)) {
  v <- draws(paste0("y_est[", i, "]"))
  p_full[i, ] <- tabulate(v, nbins = 4) / length(v)
}

# -------- 3. P(modo | sin efecto espacial) --------
cat("Calculando la probabilidad sin efecto espacial...\n")
B <- cbind(draws("beta[1]"), draws("beta[2]"))
G <- sapply(seq_len(sd$S), function(k) draws(paste0("gm[", k, "]")))
A <- cbind(draws("asc_car"), draws("asc_public"), draws("asc_moto"))

dc <- sd$X_car - sd$X_non
dp <- sd$X_public - sd$X_non
dm <- sd$X_moto - sd$X_non

set.seed(2026)
idx <- sample(nrow(B), min(N_SIM, nrow(B)))
p_sinw <- matrix(0, N, 4)
for (k in idx) {
  V <- cbind(A[k, 1] + dc %*% B[k, ] + sd$Socio %*% G[k, ],
             A[k, 2] + dp %*% B[k, ],
             A[k, 3] + dm %*% B[k, ],
             0)
  V[, 1:3] <- V[, 1:3] + matrix(rnorm(N * 3), N, 3)   # error del modelo, tau2 = 1
  m <- pmax(V[, 1], V[, 2], V[, 3], V[, 4])
  e <- exp(V - m)
  p_sinw <- p_sinw + e / rowSums(e)
}
p_sinw <- p_sinw / length(idx)

# -------- 4. Coordenadas del hogar en el mismo orden del modelo --------
columnas <- c("PMODE_R3", "T_Driving", "Cost_Driving", "T_Transit", "Cost_Transit",
              "T_Moto", "Cost_Moto", "T_Walking", "T_Bicycling",
              "INCOM_R", "GENDER", "HHVEH_R", "GEO_GROUP1_D",
              "INTPTLAT", "INTPTLONG", "DLAT", "DLONG")
d <- read.csv(paste0("data/hnngp_multi4_", ANIO, ".csv"), check.names = FALSE)
d <- d[complete.cases(d[, columnas]), ]
y   <- match(d$PMODE_R3, c(1, 2, 3, 97))
ord <- order(d$INTPTLAT)                          # el mismo orden que uso el modelo
if (nrow(d) != N || !all(y[ord] == sd$y))
  stop("El CSV no coincide con el orden del modelo. Revisar que sea el mismo CSV de la corrida.")

viajes <- data.frame(
  lat = d$INTPTLAT[ord], lon = d$INTPTLONG[ord], modo = sd$y,
  p_tp_modelo = p_full[, 2], p_tp_sin_espacial = p_sinw[, 2]
)
viajes$efecto_pp <- 100 * (viajes$p_tp_modelo - viajes$p_tp_sin_espacial)
viajes$prueba <- sd$mask == 0
if (SOLO_PRUEBA) viajes <- viajes[viajes$prueba, ]
cat("Viajes usados en el mapa:", nrow(viajes), if (SOLO_PRUEBA) "(solo prueba)" else "(todos)", "\n")

cat("\nEfecto barrio por viaje (puntos porcentuales):\n")
print(round(summary(viajes$efecto_pp), 1))

# -------- 5. Promedio por ZAT del hogar --------
if (is.null(RUTA_ZAT)) {
  cat("Seleccione el shapefile de ZAT (.shp)\n")
  RUTA_ZAT <- file.choose()
}
zat <- st_read(RUTA_ZAT, quiet = TRUE)
if ("anio_zat" %in% names(zat)) zat <- zat[zat$anio_zat == ANIO, ]
if (!COL_ZAT %in% names(zat)) stop("El shapefile no tiene la columna ", COL_ZAT,
                                   ". Columnas: ", paste(names(zat), collapse = ", "))
zat <- st_make_valid(zat)

pts <- st_as_sf(viajes, coords = c("lon", "lat"), crs = 4326) |> st_transform(st_crs(zat))
pts <- st_join(pts, zat[, COL_ZAT], join = st_within)

por_zat <- pts |>
  st_drop_geometry() |>
  filter(!is.na(.data[[COL_ZAT]])) |>
  group_by(zat = .data[[COL_ZAT]]) |>
  summarise(viajes = n(),
            efecto_pp = mean(efecto_pp),
            pct_tp_observado = 100 * mean(modo == 2),
            pct_tp_modelo = 100 * mean(p_tp_modelo),
            .groups = "drop")
cat("Viajes sin ZAT (fuera del shapefile):", sum(is.na(pts[[COL_ZAT]])), "\n")

mapa <- zat |>
  left_join(por_zat, by = setNames("zat", COL_ZAT)) |>
  mutate(efecto_mapa = ifelse(!is.na(viajes) & viajes >= MIN_VIAJES_ZAT, efecto_pp, NA))

lim <- max(abs(mapa$efecto_mapa), na.rm = TRUE)
g <- ggplot(mapa) +
  geom_sf(aes(fill = efecto_mapa), color = "grey70", linewidth = 0.05) +
  scale_fill_gradient2(low = "#B2182B", mid = "white", high = "#2166AC", midpoint = 0,
                       limits = c(-lim, lim), na.value = "grey90",
                       name = "Puntos\nporcentuales") +
  labs(title = paste0("Efecto barrio sobre la probabilidad de usar transporte publico (", ANIO, ")"),
       subtitle = "HNNGP multinomial. Azul: mas transporte publico del esperado por las variables; rojo: menos",
       caption = paste0("Promedio por ZAT del hogar. Gris: ZAT con menos de ", MIN_VIAJES_ZAT, " viajes")) +
  theme_void(base_size = 10)

# -------- 6. Guardar --------
salida <- "results/efecto_barrio/"
write.csv2(viajes,  paste0(salida, "efecto_barrio_viajes_multi4_", ANIO, ".csv"), row.names = FALSE)
write.csv2(por_zat, paste0(salida, "efecto_barrio_zat_multi4_", ANIO, ".csv"),    row.names = FALSE)
ggsave(paste0(salida, "mapa_efecto_barrio_multi4_", ANIO, ".png"), g, width = 7, height = 9, dpi = 300)

ok <- por_zat$viajes >= MIN_VIAJES_ZAT
cat("\nZAT con al menos", MIN_VIAJES_ZAT, "viajes:", sum(ok), "de", nrow(por_zat), "\n")
cat("Correlacion por ZAT entre el efecto barrio y el % de TP observado:",
    round(cor(por_zat$efecto_pp[ok], por_zat$pct_tp_observado[ok]), 2), "\n")
cat("Resultados guardados en", file.path(CARPETA, salida), "\n")
