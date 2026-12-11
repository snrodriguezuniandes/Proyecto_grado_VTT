# ================================================================
# EFECTO BARRIO DEL HNNGP BINARIO (TRANSPORTE PUBLICO VS. CARRO)
# Cuantos puntos porcentuales sube o baja la probabilidad de usar transporte publico
# por la ubicacion del hogar, una vez descontadas las variables del modelo.
#
#   efecto = P(TP | modelo completo) - P(TP | modelo sin efecto espacial)
#
# - P(TP | modelo completo): sale de log_lik. exp(log_lik) es la probabilidad que el modelo
#   le da a la eleccion observada en cada muestra de la posterior; si el viaje fue en TP,
#   P(TP) = exp(log_lik), y si fue en carro, P(TP) = 1 - exp(log_lik). Incluye w(s).
# - P(TP | sin efecto espacial): misma utilidad X*beta con los coeficientes de la posterior,
#   el error del modelo (tau2 = 1) y sin w(s).
# Se usa este calculo porque la corrida no guardo u (la utilidad con w(s)) ni y_est.
#
# Uso: revisar la seccion 0 y correr todo el archivo. No modifica el .rds ni el CSV.
# El .rds de la corrida completa pesa mas de 1 GB: cerrar otros programas antes de correrlo.
# ================================================================

rm(list = ls())
library(sf)
library(dplyr)
library(ggplot2)

# -------- 0. PARAMETROS --------
ANIO     <- 2023
CARPETA  <- "C:/Users/User/OneDrive/Documents/MIIA/TRABAJO DE GRADO I/TESIS/HNNGP/hnngp-bogota-2023"
RUTA_ZAT <- NULL      # shapefile de ZAT (el mismo del kriging). NULL = escoger con una ventana
COL_ZAT  <- "id_zat" # nombre de la columna con el codigo de la ZAT en el shapefile
N_SIM    <- 1000      # muestras de la posterior para la probabilidad sin efecto espacial
MIN_VIAJES_ZAT <- 3   # ZAT con menos viajes quedan en gris en el mapa
SOLO_PRUEBA <- TRUE   # TRUE = solo el 20% de prueba (recomendado, ver nota abajo)

# Nota: en los viajes de entrenamiento, la utilidad de cada viaje se estima usando su propia
# eleccion, asi que P(TP | modelo completo) mezcla el efecto barrio con el error individual
# del viaje. En los viajes de prueba la eleccion no entra al modelo y su utilidad se predice
# solo con los viajes vecinos, de modo que la diferencia refleja el efecto espacial.

setwd(CARPETA)
dir.create("results/efecto_barrio", showWarnings = FALSE, recursive = TRUE)

# -------- 1. Resultados del modelo --------
cat("Leyendo el .rds (puede tardar unos minutos)...\n")
r   <- readRDS(paste0("results/hnngp_", ANIO, "_hogar_M10_completa.rds"))
sd  <- r$stan_data
sim <- attr(r$fit, "sim")$samples                  # se lee sin necesidad de cargar rstan
rm(r); invisible(gc())
draws <- function(p) unlist(lapply(sim, function(ch) ch[[p]]), use.names = FALSE)
N <- sd$N
cat("Viajes en el modelo:", N, "\n")

# -------- 2. P(TP | modelo completo), desde log_lik --------
cat("Calculando la probabilidad con efecto espacial...\n")
p_full <- numeric(N)
for (i in seq_len(N)) {
  p_obs <- mean(exp(draws(paste0("log_lik[", i, "]"))))   # prob. de la eleccion observada
  p_full[i] <- if (sd$Y[i] == 1) p_obs else 1 - p_obs
}

# -------- 3. P(TP | sin efecto espacial) --------
cat("Calculando la probabilidad sin efecto espacial...\n")
B <- sapply(seq_len(ncol(sd$X)), function(k) draws(paste0("beta[", k, "]")))
set.seed(2026)
idx <- sample(nrow(B), min(N_SIM, nrow(B)))
p_sinw <- numeric(N)
for (k in idx) {
  eta <- as.vector(sd$X %*% B[k, ]) + rnorm(N)          # error del modelo, tau2 = 1
  p_sinw <- p_sinw + plogis(eta)
}
p_sinw <- p_sinw / length(idx)
rm(sim); invisible(gc())

# -------- 4. Coordenadas del hogar en el mismo orden del modelo --------
d <- read.csv(paste0("data/hnngp_binario_", ANIO, ".csv"), header = TRUE,
              sep = ",", dec = ".", check.names = FALSE)
d <- d[complete.cases(d), ]                        # el mismo filtro del script del modelo
y   <- as.integer(d$PMODE_R3 == 2)
ord <- order(d$INTPTLAT)                          # el mismo orden que uso el modelo
if (nrow(d) != N || !all(y[ord] == sd$Y))
  stop("El CSV no coincide con el orden del modelo. Revisar que sea el mismo CSV de la corrida.")

viajes <- data.frame(
  lat = d$INTPTLAT[ord], lon = d$INTPTLONG[ord], tp = sd$Y,
  p_tp_modelo = p_full, p_tp_sin_espacial = p_sinw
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
            pct_tp_observado = 100 * mean(tp),
            pct_tp_modelo = 100 * mean(p_tp_modelo),
            .groups = "drop")
cat("Viajes sin ZAT (fuera del shapefile):", sum(is.na(pts[[COL_ZAT]])), "\n")

mapa <- zat |>
  left_join(por_zat, by = setNames("zat", COL_ZAT)) |>
  mutate(efecto_mapa = ifelse(!is.na(viajes) & viajes >= MIN_VIAJES_ZAT, efecto_pp, NA))
mapa$efecto_mapa[as.numeric(st_area(mapa)) / 1e6 > 10] <- NA   # zonas de mas de 10 km2 en gris

# Encuadre: solo el area donde hay viajes, con un margen de 1 km
caja <- st_bbox(st_buffer(st_union(pts), 1000))

# Escala: se corta en el percentil 95 para que los colores se vean
lim <- quantile(abs(mapa$efecto_mapa), 0.95, na.rm = TRUE)

g <- ggplot(mapa) +
  geom_sf(aes(fill = efecto_mapa), color = "grey75", linewidth = 0.05) +
  scale_fill_gradient2(low = "#B2182B", mid = "white", high = "#2166AC", midpoint = 0,
                       limits = c(-lim, lim), oob = scales::squish, na.value = "grey90",
                       name = "Puntos\nporcentuales") +
  coord_sf(xlim = caja[c("xmin", "xmax")], ylim = caja[c("ymin", "ymax")], expand = FALSE) +
  labs(title = paste0("Efecto barrio sobre la probabilidad de usar transporte publico (", ANIO, ")"),
       subtitle = "HNNGP binario. Azul: mas transporte publico del esperado por las variables; rojo: menos",
       caption = paste0("Promedio por ZAT del hogar, viajes de prueba. Gris: ZAT con menos de ",
                        MIN_VIAJES_ZAT, " viajes. Escala cortada en el percentil 95")) +
  theme_void(base_size = 10)

# -------- 6. Guardar --------
salida <- "results/efecto_barrio/"
write.csv2(viajes,  paste0(salida, "efecto_barrio_viajes_binario_", ANIO, ".csv"), row.names = FALSE)
write.csv2(por_zat, paste0(salida, "efecto_barrio_zat_binario_", ANIO, ".csv"),    row.names = FALSE)
ggsave(paste0(salida, "mapa_efecto_barrio_binario_", ANIO, ".png"), g,
       width = 7, height = 9, dpi = 300, bg = "white")
ok <- por_zat$viajes >= MIN_VIAJES_ZAT
cat("\nZAT con al menos", MIN_VIAJES_ZAT, "viajes:", sum(ok), "de", nrow(por_zat), "\n")
cat("Correlacion por ZAT entre el efecto barrio y el % de TP observado:",
    round(cor(por_zat$efecto_pp[ok], por_zat$pct_tp_observado[ok]), 2), "\n")
cat("Resultados guardados en", file.path(CARPETA, salida), "\n")
