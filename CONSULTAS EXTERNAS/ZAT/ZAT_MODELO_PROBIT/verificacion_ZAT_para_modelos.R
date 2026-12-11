
# Verifica que la información de ZAT esté lista para Probit SAE y HNNGP

# install.packages(c("tidyverse", "sf", "spdep", "readxl", "patchwork"))
library(tidyverse)
library(sf)
library(spdep)      # vecindades (base de la matriz W del Probit SAE)
library(readxl)     # base 2023 en Excel
library(patchwork)  # mapas lado a lado

# -----------------------------------------------------------------------------
# 1. Rutas
# -----------------------------------------------------------------------------
TESIS <- "C:/Users/User/OneDrive/Documents/MIIA/TRABAJO DE GRADO I/TESIS"

SHP_ZAT   <- file.path(TESIS, "Zonas_ZAT/shapefiles/Zonas_ZAT.shp")
SHP_LOC   <- list.files(file.path(TESIS, "Zonas_ZAT/shapefiles/localidades"),
                        pattern = "\\.shp$", full.names = TRUE)[1]
BASE_2023 <- file.path(TESIS, "Bases_2023/database_modelacion_3.xlsx")
BASES_2019 <- c(
  A = file.path(TESIS, "Outputs notebook/base_2019_VERSION_A.csv"),
  B = file.path(TESIS, "Outputs notebook/base_2019_VERSION_B.csv"),
  C = file.path(TESIS, "Outputs notebook/base_2019_VERSION_C.csv")
)

COL_ZAT    <- "zat_hg"   # ZAT del hogar (misma columna en 2019 y 2023)
CRS_METROS <- 3116       # MAGNA-SIRGAS Bogotá (metros)
SNAP_M     <- 10         # tolerancia (m) para vecinos en el mapa 2019

SALIDA <- file.path(TESIS, "entrega_modelos")
dir.create(SALIDA, showWarnings = FALSE)

# -----------------------------------------------------------------------------
# 2. Funciones de apoyo
# -----------------------------------------------------------------------------
leer_csv_auto <- function(ruta) {
  primera <- readLines(ruta, n = 1, encoding = "UTF-8")
  sep <- if (grepl(";", primera)) ";" else ","
  read_delim(ruta, delim = sep, show_col_types = FALSE,
             locale = locale(encoding = "UTF-8"),
             col_types = cols(.default = col_character()))
}

# Códigos de ZAT como texto limpio ("123", no "123.0" ni " 123")
norm_id <- function(x) {
  as.character(as.integer(round(as.numeric(gsub(",", ".", trimws(x))))))
}

num <- function(x) as.numeric(gsub(",", ".", x))

# Chequeos 1 y 2: ¿cada viaje tiene ZAT y existe en el shapefile?
revisar_base <- function(base, zat_shp, nombre) {
  if (!COL_ZAT %in% names(base)) stop("La base ", nombre, " no tiene ", COL_ZAT)
  z <- norm_id(base[[COL_ZAT]])
  faltan <- setdiff(unique(na.omit(z)), zat_shp$id_zat)
  if (length(faltan) > 0) {
    cat("  ZAT de", nombre, "que NO están en el shapefile:",
        paste(faltan, collapse = ", "), "\n")
  }
  tibble(base = nombre, viajes = length(z), viajes_sin_zat = sum(is.na(z)),
         zat_distintas = n_distinct(na.omit(z)),
         zat_no_en_shape = length(faltan),
         viajes_afectados = sum(z %in% faltan))
}

# ¿La zat_hg coincide con la zona donde cae la coordenada del hogar?
revisar_hogares <- function(base, zat_shp, bogota, anio) {
  h <- base |>
    transmute(zat_hg = norm_id(.data[[COL_ZAT]]),
              lat = num(latitude_ori), lon = num(longitude_ori)) |>
    filter(!is.na(lat), !is.na(lon))
  pts  <- st_as_sf(h, coords = c("lon", "lat"), crs = 4326) |> st_transform(CRS_METROS)
  poly <- zat_shp |> st_make_valid() |> st_transform(CRS_METROS)
  idx  <- st_intersects(pts, poly)
  zat_mapa  <- map_chr(idx, ~ if (length(.x)) poly$id_zat[.x[1]] else NA_character_)
  en_bogota <- lengths(st_intersects(pts, bogota)) > 0
  
  cat("\n[", anio, "] Viajes con coordenada del hogar:", nrow(h), "\n")
  cat("  Hogar dentro de Bogotá:", sum(en_bogota),
      sprintf("(%.1f%%)", 100 * mean(en_bogota)), "\n")
  cat("  zat_hg = zona donde cae el hogar:", sum(h$zat_hg == zat_mapa, na.rm = TRUE),
      sprintf("(%.1f%%)", 100 * mean(h$zat_hg == zat_mapa, na.rm = TRUE)), "\n")
  if (any(!en_bogota)) {
    cat("  Zonas de los hogares fuera de Bogotá:",
        paste(unique(h$zat_hg[!en_bogota]), collapse = ", "), "\n")
  }
}

# Islas (con y sin tolerancia) + exportar capa para los modelos
preparar_capa <- function(zat_shp, ids, anio) {
  capa <- zat_shp |> filter(id_zat %in% ids) |> st_make_valid() |>
    st_transform(CRS_METROS)
  
  cat("\n[", anio, "] ZAT en la capa:", nrow(capa),
      "| geometrías inválidas:", sum(!st_is_valid(capa)), "\n")
  
  nb0 <- suppressWarnings(poly2nb(capa, queen = TRUE))
  nbs <- suppressWarnings(poly2nb(capa, queen = TRUE, snap = SNAP_M))
  islas0 <- capa$id_zat[card(nb0) == 0]
  islas  <- capa$id_zat[card(nbs) == 0]
  cat("  Islas sin tolerancia:", length(islas0), "\n")
  cat("  Islas tolerando", SNAP_M, "m:", length(islas),
      if (length(islas)) paste0("-> ", paste(islas, collapse = ", ")) else "", "\n")
  
  cen_m <- suppressWarnings(st_centroid(capa))
  xy_m  <- st_coordinates(cen_m)
  xy_ll <- st_coordinates(st_transform(cen_m, 4326))
  
  capa_out <- capa |>
    st_transform(4326) |>
    transmute(id_zat,
              lon = xy_ll[, 1], lat = xy_ll[, 2],
              x_m = xy_m[, 1],  y_m = xy_m[, 2])
  
  st_write(capa_out, file.path(SALIDA, paste0("zat_", anio, "_modelos.gpkg")),
           delete_dsn = TRUE, quiet = TRUE)
  write_csv(st_drop_geometry(capa_out),
            file.path(SALIDA, paste0("zat_", anio, "_centroides.csv")))
  invisible(list(islas0 = islas0, islas = islas))
}

mapa_cobertura <- function(zat_shp, ids, islas, anio) {
  m <- zat_shp |> st_make_valid() |>
    mutate(tipo = case_when(id_zat %in% islas ~ "Isla",
                            id_zat %in% ids   ~ "Con viajes",
                            TRUE              ~ "Sin viajes"))
  bb <- st_bbox(m |> filter(tipo != "Sin viajes"))
  ggplot(m) +
    geom_sf(aes(fill = tipo), color = "grey50", linewidth = 0.05) +
    scale_fill_manual(values = c("Isla" = "red", "Con viajes" = "steelblue",
                                 "Sin viajes" = "grey92"), name = NULL) +
    coord_sf(xlim = bb[c(1, 3)], ylim = bb[c(2, 4)]) +
    labs(title = paste("ZAT", anio)) +
    theme_void()
}

# -----------------------------------------------------------------------------
# 3. Cargar mapas y bases
# -----------------------------------------------------------------------------
zat <- st_read(SHP_ZAT, quiet = TRUE) |> mutate(id_zat = norm_id(id_zat))
zat_2019 <- zat |> filter(anio_zat == 2019)
zat_2023 <- zat |> filter(anio_zat == 2023)
cat("Shapefile 2019:", nrow(zat_2019), "zonas | 2023:", nrow(zat_2023), "zonas\n")

bogota <- st_read(SHP_LOC, quiet = TRUE) |> st_make_valid() |>
  st_transform(CRS_METROS) |> st_union()

base_2023  <- read_excel(BASE_2023)
bases_2019 <- map(BASES_2019, leer_csv_auto)
cat("Base 2023:", nrow(base_2023), "viajes | Bases 2019:",
    paste(names(bases_2019), map_int(bases_2019, nrow), collapse = ", "), "\n")

# -----------------------------------------------------------------------------
# 4. Chequeos 1 y 2: ZAT presente y existente en el mapa
# -----------------------------------------------------------------------------
resumen <- bind_rows(
  revisar_base(base_2023, zat_2023, "2023"),
  imap(bases_2019, ~ revisar_base(.x, zat_2019, paste0("2019_", .y))) |> list_rbind()
)
cat("\n===== RESUMEN POR BASE =====\n")
print(resumen, width = Inf)

# -----------------------------------------------------------------------------
# 5. Chequeo 3: A, B y C con las mismas ZAT
# -----------------------------------------------------------------------------
z_ver <- map(bases_2019, ~ norm_id(.x[[COL_ZAT]]))
cat("\n¿A y B idénticas?", identical(z_ver$A, z_ver$B),
    "| ¿A y C idénticas?", identical(z_ver$A, z_ver$C), "\n")

# -----------------------------------------------------------------------------
# 6. Chequeo 4: zat_hg vs ubicación real del hogar
# -----------------------------------------------------------------------------
cat("\n===== ZAT DEL HOGAR vs COORDENADA =====")
revisar_hogares(bases_2019$A, zat_2019, bogota, 2019)
revisar_hogares(base_2023,    zat_2023, bogota, 2023)

a <- bases_2019$A
cat("\n2019 | zat_hg == zat_ori_1 (mapa):",
    round(mean(norm_id(a$zat_hg) == norm_id(a$zat_ori_1), na.rm = TRUE) * 100, 2), "%",
    "| zat_hg == zat_ori (encuesta):",
    round(mean(norm_id(a$zat_hg) == norm_id(a$zat_ori), na.rm = TRUE) * 100, 2), "%\n")

# -----------------------------------------------------------------------------
# 7. Chequeo 5: islas + exportar capas para los modelos
# -----------------------------------------------------------------------------
ids_2023 <- unique(na.omit(norm_id(base_2023[[COL_ZAT]])))
ids_2019 <- unique(na.omit(unlist(z_ver)))

cat("\n===== ISLAS Y EXPORTACIÓN =====")
res_2023 <- preparar_capa(zat_2023, ids_2023, 2023)
res_2019 <- preparar_capa(zat_2019, ids_2019, 2019)

# -----------------------------------------------------------------------------
# 8. Mapa de diagnóstico
# -----------------------------------------------------------------------------
p <- mapa_cobertura(zat_2019, ids_2019, res_2019$islas0, 2019) +
  mapa_cobertura(zat_2023, ids_2023, res_2023$islas0, 2023) +
  plot_layout(guides = "collect")
ggsave(file.path(TESIS, "Zonas_ZAT/salidas/diagnostico_islas_2019_vs_2023.png"),
       p, width = 12, height = 8, dpi = 150, bg = "white")

cat("\nListo. Archivos en:", SALIDA, "\n")
print(list.files(SALIDA))


