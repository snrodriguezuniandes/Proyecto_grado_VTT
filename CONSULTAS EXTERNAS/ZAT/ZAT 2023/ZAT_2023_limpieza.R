install.packages("sf")
library(sf)

list.files()

zat <- st_read("Zonas_ZAT.shp")

colnames(zat)
head(zat)

# ¿Todas las zonas son del mismo año, o hay una mezcla de años?
table(zat$anio_zat)

# ¿Cuántas ZAT únicas trae en total?
length(unique(zat$id_zat))

# ¿Qué rango de códigos tiene?
range(zat$id_zat)


# Nos quedamos solo con la versión 2023 (la que coincide con la encuesta)
zat_2023 <- zat[zat$anio_zat == 2023, ]

# Confirmamos que ahora sí sea 1 fila por zona (sin duplicados)
nrow(zat_2023)
length(unique(zat_2023$id_zat))

install.packages("readxl")
library(readxl)

base <- read_excel("6.BD_viajes_hogar_trabajo_only_Bogota_O-D 1.xlsx", sheet = "DB_depurate")
dim(base)

# Código único de ZAT en tu base de viajes
zat_en_base <- unique(base$zat_hg)
length(zat_en_base)

# ¿Cuántas de esas ZAT de tu base sí están en el shapefile 2023?
sum(zat_en_base %in% zat_2023$id_zat)

# ¿Cuáles NO están? (esto es justo lo que tenías que "documentar qué falta")
zat_en_base[!zat_en_base %in% zat_2023$id_zat]

# Verificamos el sistema de coordenadas actual
st_crs(zat_2023)

# Lo transformamos a lat/lon (WGS84) para que coincida con las coordenadas de tu base
zat_2023_latlon <- st_transform(zat_2023, crs = 4326)

# Confirmamos que el cambio funcionó revisando el nuevo rango de coordenadas
st_bbox(zat_2023_latlon)

# Nos quedamos solo con las ZAT que aparecen en tu propia base
zat_bogota <- zat_2023_latlon[zat_2023_latlon$id_zat %in% zat_en_base, ]

# Cuántas quedaron?
nrow(zat_bogota)

# Rango debería verse como el de Bogotá que ya conocemos
st_bbox(zat_bogota)

# versión final
saveRDS(zat_bogota, "zat_bogota_2023_limpio.rds")

# verificar visualmente que se ve como Bogotá
plot(zat_bogota["id_zat"], main = "ZAT de Bogotá (569 zonas de la base)")
