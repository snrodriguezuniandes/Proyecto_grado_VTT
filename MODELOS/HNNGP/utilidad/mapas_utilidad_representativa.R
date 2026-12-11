# ================================================================
# UTILIDAD REPRESENTATIVA DEL HNNGP BINARIO EN EL MAPA (2019 Y 2023)
# Utilidad del transporte publico frente al carro calculada con la media posterior
# de los coeficientes y las variables de cada viaje, sin el componente espacial:
#   V_tc  = bt*dt + bc*dc                                  (tiempo y costo)
#   V_obs = b0 + bt*dt + bc*dc + b3*SinVeh + b4*IngAlto + b5*Central + b6*Hombre
# Se promedia por ZAT del hogar con todos los viajes de la base binaria.
# Positivo (azul) = el TP le gana al carro; negativo (rojo) = el carro le gana al TP.
# ================================================================

rm(list = ls())
library(sf)
library(dplyr)
library(ggplot2)

# -------- 0. PARAMETROS --------
TESIS  <- "C:/Users/User/OneDrive/Documents/MIIA/TRABAJO DE GRADO I/TESIS"
HNNGP  <- file.path(TESIS, "HNNGP")
SHP    <- file.path(TESIS, "Zonas_ZAT/shapefiles/Zonas_ZAT.shp")
SALIDA <- file.path(HNNGP, "Resultados (comparaciones años)/utilidad")
MIN_VIAJES_ZAT <- 3     # ZAT con menos viajes quedan en gris
MAX_AREA_KM2   <- 10    # ZAT mas grandes quedan en gris (zonas rurales)
dir.create(SALIDA, showWarnings = FALSE, recursive = TRUE)

# Shapefile de ZAT (tiene las de 2019 y 2023, columna anio_zat).
# Se simplifica un poco para que no se llene la memoria al dibujar.
zat_all <- st_read(SHP, quiet = TRUE)
zat_all <- st_make_valid(st_simplify(zat_all, dTolerance = 5, preserveTopology = TRUE))

mapas <- list(); puntos <- list(); resumen <- list()

for (A in c(2019, 2023)) {
  # -------- 1. Datos y coeficientes del modelo --------
  d <- read.csv(file.path(HNNGP, sprintf("hnngp-bogota-%d/data/hnngp_binario_%d.csv", A, A)),
                check.names = FALSE)
  d <- d[complete.cases(d), ]                     # el mismo filtro del script del modelo
  cf <- read.csv(file.path(HNNGP, sprintf("hnngp-bogota-%d/results/resumen_coef_%d_hogar_M10_completa.csv", A, A)))
  b <- cf$mean[1:7]                                # beta[1] a beta[7]: media posterior
  
  # Mismas variables del script del modelo
  tp <- as.integer(d$PMODE_R3 == 2)
  dt <- (d$T_Transit - d$T_Driving) / 60          # minutos
  dc <- d$Cost_Transit - d$Cost_Driving           # miles de COP del año
  X  <- cbind(1, dt, dc,
              as.integer(d$HHVEH_R == 0),         # sin vehiculo
              as.integer(d$INCOM_R == 4),         # ingreso alto
              as.integer(d$GEO_GROUP1_D == 1),    # destino en la zona central
              as.integer(d$GENDER == "Male"))     # hombre
  
  v <- data.frame(lat = d$INTPTLAT, lon = d$INTPTLONG, tp = tp, dt = dt, dc = dc,
                  sin_veh = X[, 4],
                  v_tc  = b[2] * dt + b[3] * dc,
                  v_obs = as.vector(X %*% b))
  cat("\n", A, "- viajes:", nrow(v), "\n")
  print(round(sapply(v[, c("v_tc", "v_obs")], summary), 2))
  
  # -------- 2. Promedio por ZAT del hogar --------
  zat <- zat_all[zat_all$anio_zat == A, ]
  zat$area_km2 <- as.numeric(st_area(zat)) / 1e6
  pts <- st_as_sf(v, coords = c("lon", "lat"), crs = 4326) |> st_transform(st_crs(zat))
  pts <- st_join(pts, zat["id_zat"], join = st_within)
  
  # Resumen por zona grande (mismos cortes de la Tabla 10)
  resumen[[as.character(A)]] <- pts |> st_drop_geometry() |>
    mutate(zona = case_when(v$lat >= 4.65 & v$lon >= -74.07 ~ "Nororiente",
                            v$lat >= 4.65 ~ "Noroccidente",
                            v$lat >= 4.58 ~ "Centro",
                            TRUE ~ "Sur")) |>
    group_by(zona) |>
    summarise(viajes = n(), v_tc = mean(v_tc), v_obs = mean(v_obs),
              pct_tp = 100 * mean(tp), pct_sin_veh = 100 * mean(sin_veh),
              dt_mediana = median(dt), dc_mediana = median(dc), .groups = "drop") |>
    mutate(anio = A)
  
  por_zat <- pts |> st_drop_geometry() |> filter(!is.na(id_zat)) |>
    group_by(id_zat) |>
    summarise(viajes = n(), v_tc = mean(v_tc), v_obs = mean(v_obs),
              pct_tp_observado = 100 * mean(tp), .groups = "drop")
  ok <- por_zat$viajes >= MIN_VIAJES_ZAT
  cat("ZAT con al menos", MIN_VIAJES_ZAT, "viajes:", sum(ok), "\n")
  cat("Correlacion por ZAT con el % de TP observado: tiempo y costo =",
      round(cor(por_zat$v_tc[ok], por_zat$pct_tp_observado[ok]), 2),
      "| utilidad observada =", round(cor(por_zat$v_obs[ok], por_zat$pct_tp_observado[ok]), 2), "\n")
  write.csv2(por_zat, file.path(SALIDA, sprintf("utilidad_representativa_zat_binario_%d.csv", A)),
             row.names = FALSE)
  
  mapas[[as.character(A)]] <- zat |>
    left_join(por_zat, by = "id_zat") |>
    mutate(gris  = is.na(viajes) | viajes < MIN_VIAJES_ZAT | area_km2 > MAX_AREA_KM2,
           v_tc  = ifelse(gris, NA, v_tc),
           v_obs = ifelse(gris, NA, v_obs),
           anio  = factor(A)) |>
    select(anio, v_tc, v_obs)
  puntos[[as.character(A)]] <- pts
}

cat("\nResumen por zona:\n")
print(as.data.frame(bind_rows(resumen) |> mutate(across(where(is.numeric), ~ round(.x, 2)))))

# -------- 3. Mapas (2019 y 2023 lado a lado, misma escala) --------
crs0 <- st_crs(mapas[["2019"]])
m <- rbind(mapas[["2019"]], st_transform(mapas[["2023"]], crs0))
b1 <- st_bbox(puntos[["2019"]]); b2 <- st_bbox(st_transform(puntos[["2023"]], crs0))
caja <- c(xmin = min(b1["xmin"], b2["xmin"]) - 1000, ymin = min(b1["ymin"], b2["ymin"]) - 1000,
          xmax = max(b1["xmax"], b2["xmax"]) + 1000, ymax = max(b1["ymax"], b2["ymax"]) + 1000)

hacer_mapa <- function(var, archivo) {
  lim <- quantile(abs(m[[var]]), 0.95, na.rm = TRUE)   # escala cortada en el percentil 95
  g <- ggplot(m) +
    geom_sf(aes(fill = .data[[var]]), color = "grey75", linewidth = 0.05) +
    facet_wrap(~ anio) +
    scale_fill_gradient2(low = "#B2182B", mid = "white", high = "#2166AC", midpoint = 0,
                         limits = c(-lim, lim), oob = scales::squish, na.value = "grey90",
                         name = "Utilidad del TP\nfrente al carro") +
    coord_sf(xlim = caja[c("xmin", "xmax")], ylim = caja[c("ymin", "ymax")], expand = FALSE) +
    theme_void(base_size = 11) +
    theme(strip.text = element_text(face = "bold", size = 12, margin = margin(b = 4)))
  ggsave(file.path(SALIDA, archivo), g, width = 8, height = 6.2, dpi = 300, bg = "white")
}
hacer_mapa("v_tc",  "mapa_utilidad_tiempo_costo_2019_2023.png")
hacer_mapa("v_obs", "mapa_utilidad_observada_2019_2023.png")
cat("\nResultados guardados en", SALIDA, "\n")