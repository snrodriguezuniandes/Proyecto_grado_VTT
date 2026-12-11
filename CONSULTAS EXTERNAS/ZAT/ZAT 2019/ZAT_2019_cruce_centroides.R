
# ZAT 2019 cruce con centroides


library(sf)

ZAT_DIR <- "C:/Users/User/OneDrive/Documents/MIIA/TRABAJO DE GRADO I/TESIS/Zonas_ZAT"

# -----------------------------------------------------------------------------
# 1. ZAT 2019 (versión completa: todas las zonas de 2019)
# -----------------------------------------------------------------------------
zat <- st_read(file.path(ZAT_DIR, "shapefiles/Zonas_ZAT.shp"), quiet = TRUE)
zat_2019 <- zat[zat$anio_zat == 2019, ]
cat("ZAT 2019:", nrow(zat_2019), "| únicas:", length(unique(zat_2019$id_zat)), "\n")

# -----------------------------------------------------------------------------
# 2. Localidades (se descargan solo si no están)
# -----------------------------------------------------------------------------
dir_loc <- file.path(ZAT_DIR, "shapefiles/localidades")
if (length(list.files(dir_loc, pattern = "\\.shp$")) == 0) {
  dir.create(dir_loc, showWarnings = FALSE, recursive = TRUE)
  url_loc <- "https://datosabiertos.bogota.gov.co/dataset/856cb657-8ca3-4ee8-857f-37211173b1f8/resource/30916322-7509-4cb4-8241-6be2b5109248/download/loca.zip"
  download.file(url_loc, destfile = file.path(dir_loc, "loca.zip"), mode = "wb")
  unzip(file.path(dir_loc, "loca.zip"), exdir = dir_loc)
}
localidades <- st_read(list.files(dir_loc, pattern = "\\.shp$", full.names = TRUE)[1],
                       quiet = TRUE)
localidades <- st_transform(localidades, st_crs(zat_2019))

# -----------------------------------------------------------------------------
# 3. Cruce ZAT -> localidad (centroide dentro de la localidad)
# -----------------------------------------------------------------------------
zat_2019_centroides <- st_centroid(zat_2019)
cruce <- st_join(zat_2019_centroides, localidades, join = st_within)

# Las que no caen en ninguna localidad -> localidad más cercana
sin_localidad <- is.na(cruce$LocNombre)
cat("ZAT sin localidad antes del ajuste:", sum(sin_localidad), "\n")
cruce_fallback <- st_join(zat_2019_centroides[sin_localidad, ], localidades,
                          join = st_nearest_feature)
cruce$LocNombre[sin_localidad] <- cruce_fallback$LocNombre
cruce$LocCodigo[sin_localidad] <- cruce_fallback$LocCodigo
cat("ZAT sin localidad después del ajuste (debe ser 0):", sum(is.na(cruce$LocNombre)), "\n")

cruce_final <- st_drop_geometry(cruce)[, c("id_zat", "LocNombre")]
colnames(cruce_final) <- c("id_zat", "localidad")
write.csv(cruce_final, file.path(ZAT_DIR, "salidas/zat_localidad_2019_completo.csv"),
          row.names = FALSE)

# -----------------------------------------------------------------------------
# 4. Centroides en lat/lon
# -----------------------------------------------------------------------------
centroides_ll <- st_transform(zat_2019_centroides, crs = 4326)
coords <- st_coordinates(centroides_ll)
zat_centroides_export <- data.frame(
  id_zat        = centroides_ll$id_zat,
  centroide_lon = coords[, 1],
  centroide_lat = coords[, 2]
)
write.csv(zat_centroides_export, file.path(ZAT_DIR, "salidas/zat_centroides_2019_latlon.csv"),
          row.names = FALSE)

# -----------------------------------------------------------------------------
# 5. Validación rápida
# -----------------------------------------------------------------------------
cat("\nZAT en el cruce:", nrow(cruce_final), "| localidades distintas:",
    length(unique(cruce_final$localidad)), "\n")
print(table(cruce_final$localidad))
cat("Rango lat:", range(zat_centroides_export$centroide_lat),
    "| Rango lon:", range(zat_centroides_export$centroide_lon), "\n")