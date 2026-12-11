# EDA ESPACIAL CON KRIGING - Encuesta de Movilidad Bogotá 2023


# 00. Instalación de paquetes (correr solo la primera vez)

# install.packages(c("tidyverse", "sf", "gstat", "stars", "viridis", "patchwork"))



# 01. Librerías

library(tidyverse)
library(sf)
library(gstat)
library(stars)
library(viridis)
library(patchwork)


# -----------------------------------------------------------------------------
# 02. Parámetros
# -----------------------------------------------------------------------------
TESIS        <- "C:/Users/User/OneDrive/Documents/MIIA/TRABAJO DE GRADO I/TESIS"
RUTA_SALIDA  <- file.path(TESIS, "Zonas_ZAT/salidas/resultados_kriging_2023")
# Base final 2023 (A, B o C da igual). Ajustar la subcarpeta si está en otra.
ARCHIVO_BASE <- file.path(TESIS, "base_2023_VERSION_B.csv")

# Ubicación de cada ZAT. Lo ideal es usar el archivo de centroides que genera
# Zonas_ZAT/04_verificacion_ZAT_para_modelos.R (zat_2023_centroides.csv: id_zat,
# lon, lat, x_m, y_m). Se usan lat/lon y se proyectan a CRS_PLANO, igual que 2019.
# Si lo dejas en NULL, el punto de cada ZAT es el promedio de sus hogares.
# Ajustar la subcarpeta si el archivo está en otra. NULL = promedio de los hogares.
ARCHIVO_ZAT <- file.path(TESIS, "Zonas_ZAT/salidas/zat_2023_centroides.csv")
COL_ZAT_ID  <- "id_zat"          # nombres de columnas en ese archivo
COL_ZAT_LAT <- "lat"
COL_ZAT_LON <- "lon"

CRS_GEO   <- 4326   # WGS84 (lat/lon), como vienen los datos
CRS_PLANO <- 9377   # MAGNA-SIRGAS Origen Nacional (metros). Si tu PROJ no lo
                    # reconoce, usa 3116 (MAGNA-SIRGAS / Colombia Bogotá)

MIN_N      <- 5     # mínimo de observaciones por ZAT para usar su promedio
RES_GRILLA <- 250   # m: tamaño de celda de la superficie interpolada
NMAX       <- 50    # vecinos usados en cada predicción (kriging local)
NFOLD_CV   <- NA    # NA = leave-one-out (como en 2019). Para pruebas rápidas: 10

# Ingreso: en 2023 viene en rangos de pesos (ingre_mes_hg). Se convierte al punto
# medio del rango y se expresa en salarios mínimos (SMMLV 2023 = 1.160.000), para
# poder compararlo con 2019. El rango abierto (>9.000.000) se asigna a TOPE_INGRESO.
SMMLV        <- 1160000
TOPE_INGRESO <- 11250000   # 1,25 × 9.000.000 (supuesto; revisar con el EDA)

dir.create(RUTA_SALIDA, showWarnings = FALSE, recursive = TRUE)
dir.create(file.path(RUTA_SALIDA, "mapas"), showWarnings = FALSE)
dir.create(file.path(RUTA_SALIDA, "rasters"), showWarnings = FALSE)


# -----------------------------------------------------------------------------
# 03. Carga y revisión de los datos
# -----------------------------------------------------------------------------
leer_csv_auto <- function(ruta) {
  primera <- readLines(ruta, n = 1, encoding = "UTF-8")
  sep <- if (grepl(";", primera)) ";" else ","
  read_delim(ruta, delim = sep, show_col_types = FALSE,
             locale = locale(encoding = "UTF-8"),
             col_types = cols(.default = col_character()))
}
a_num <- function(x) as.numeric(gsub(",", ".", x))

base <- leer_csv_auto(ARCHIVO_BASE) |>
  mutate(across(c(latitud_manz_hg, longitud_manz_hg, edad, estra_hg), a_num))

cat("Viajes en la base:", nrow(base), "\n")
cat("Hogares:", n_distinct(base$key_hg), "| Personas:", n_distinct(base$key_pers),
    "| ZAT del hogar:", n_distinct(base$zat_hg), "\n")
cat("Viajes sin coordenadas del hogar:",
    sum(is.na(base$latitud_manz_hg) | is.na(base$longitud_manz_hg)), "\n\n")

print(table(base$estra_hg, useNA = "ifany"))
print(table(base$ingre_mes_hg, useNA = "ifany"))
print(table(base$sexo, useNA = "ifany"))
print(table(base$modo_homologado_mod, useNA = "ifany"))
print(summary(base$edad))


# -----------------------------------------------------------------------------
# 04. Preparación: de viajes a ZAT
# -----------------------------------------------------------------------------
# Igual que en 2019: cada variable se calcula en su nivel (hogar, persona o
# viaje) para no contar dos veces a nadie, y luego se promedia por ZAT.
# Diferencia con 2019: en 2023 zat_hg ya coincide al 100% con la coordenada del
# hogar, así que no hace falta asignar la ZAT por centroide más cercano.

base <- base |>
  filter(!is.na(latitud_manz_hg), !is.na(longitud_manz_hg), !is.na(zat_hg)) |>
  mutate(id_hogar = key_hg, id_persona = key_pers,
         id_zat = as.character(as.integer(a_num(zat_hg))))

# 4.1 Punto de cada ZAT (centroide o promedio de los hogares)
if (!is.null(ARCHIVO_ZAT)) {
  zat_sf <- leer_csv_auto(ARCHIVO_ZAT) |>
    transmute(id_zat = as.character(as.integer(a_num(.data[[COL_ZAT_ID]]))),
              lat = a_num(.data[[COL_ZAT_LAT]]), lon = a_num(.data[[COL_ZAT_LON]])) |>
    filter(!is.na(lat), !is.na(lon)) |>
    st_as_sf(coords = c("lon", "lat"), crs = CRS_GEO) |>
    st_transform(CRS_PLANO)
  cat("\nZAT con centroide en el archivo:", nrow(zat_sf), "\n")
} else {
  zat_sf <- base |>
    distinct(id_hogar, .keep_all = TRUE) |>
    st_as_sf(coords = c("longitud_manz_hg", "latitud_manz_hg"), crs = CRS_GEO) |>
    st_transform(CRS_PLANO) |>
    mutate(x = st_coordinates(geometry)[, 1], y = st_coordinates(geometry)[, 2]) |>
    st_drop_geometry() |>
    group_by(id_zat) |> summarise(x = mean(x), y = mean(y)) |>
    st_as_sf(coords = c("x", "y"), crs = CRS_PLANO)
  cat("\nZAT ubicadas con el promedio de sus hogares:", nrow(zat_sf), "\n")
}
sin_punto <- setdiff(unique(base$id_zat), zat_sf$id_zat)
cat("ZAT de la base sin punto (se excluyen):", length(sin_punto), "\n")
base <- base |> filter(id_zat %in% zat_sf$id_zat)

# 4.2 Variables de HOGAR: estrato e ingreso en SMMLV (un registro por hogar)
punto_medio <- function(r) {
  if (is.na(r) || r == "NS/NR") return(NA_real_)
  if (grepl("^>", r)) return(TOPE_INGRESO)
  lim <- as.numeric(strsplit(r, "-")[[1]])
  mean(lim)
}
hogares <- base |>
  distinct(id_hogar, .keep_all = TRUE) |>
  mutate(estrato = ifelse(estra_hg %in% 1:6, estra_hg, NA),
         ingreso = map_dbl(ingre_mes_hg, punto_medio) / SMMLV)
cat("\nHogares con ingreso NS/NR o faltante (excluidos de 'ingreso'):",
    sum(is.na(hogares$ingreso)), "de", nrow(hogares), "\n")
print(hogares |> count(ingre_mes_hg, ingreso_sm = round(ingreso, 2)))

# 4.3 Variables de PERSONA: edad y sexo (un registro por persona)
personas <- base |>
  distinct(id_persona, .keep_all = TRUE) |>
  mutate(edad  = ifelse(edad >= 5 & edad <= 100, edad, NA),
         mujer = case_when(sexo == "Mujer" ~ 1, sexo == "Hombre" ~ 0,
                           TRUE ~ NA_real_))   # "Intersexual" queda fuera
cat("Personas:", nrow(personas), "| proporción mujeres:",
    round(mean(personas$mujer, na.rm = TRUE), 3), "\n")

# 4.4 Variables de VIAJE: indicador 0/1 por cada modo
limpiar_nombre <- function(x) {
  x |> iconv(to = "ASCII//TRANSLIT") |> tolower() |>
    gsub("[^a-z0-9]+", "_", x = _) |> gsub("^_|_$", "", x = _)
}
modos <- sort(unique(na.omit(base$modo_homologado_mod)))
names(modos) <- limpiar_nombre(modos)
viajes <- base |> filter(!is.na(modo_homologado_mod))
for (m in names(modos)) {
  viajes[[paste0("ind_", m)]] <- as.numeric(viajes$modo_homologado_mod == modos[[m]])
}

# 4.5 Agregar todo a ZAT
agr_hog <- hogares |> group_by(id_zat) |>
  summarise(n_hog = n(),
            estrato_medio = mean(estrato, na.rm = TRUE),
            n_ing = sum(!is.na(ingreso)),
            ingreso_medio = ifelse(n_ing > 0, mean(ingreso, na.rm = TRUE), NA))
agr_per <- personas |> group_by(id_zat) |>
  summarise(n_per = n(),
            edad_media = mean(edad, na.rm = TRUE),
            prop_mujer = mean(mujer, na.rm = TRUE))
agr_via <- viajes |> group_by(id_zat) |>
  summarise(n_viajes = n(), across(starts_with("ind_"), mean)) |>
  rename_with(~ sub("^ind_", "prop_", .x), starts_with("ind_"))

datos_zat <- zat_sf |>
  inner_join(agr_hog, by = "id_zat") |>
  left_join(agr_per, by = "id_zat") |>
  left_join(agr_via, by = "id_zat")

cat("\nZAT con al menos un hogar encuestado:", nrow(datos_zat), "\n")
print(summary(datos_zat$n_hog))

vars_socio <- tribble(
  ~var,            ~n_col,  ~etiqueta,
  "estrato_medio", "n_hog", "Estrato promedio",
  "ingreso_medio", "n_ing", "Ingreso promedio del hogar (SMMLV)",
  "edad_media",    "n_per", "Edad promedio (años)",
  "prop_mujer",    "n_per", "Proporción de mujeres"
)
vars_modo <- tibble(var = paste0("prop_", names(modos)),
                    n_col = "n_viajes",
                    etiqueta = paste("P(", modos, ")"))


# -----------------------------------------------------------------------------
# 05. EDA descriptivo por ZAT
# -----------------------------------------------------------------------------
mapa_puntos <- function(datos, var, etiqueta) {
  ggplot(datos) +
    geom_sf(aes(color = .data[[var]]), size = 1.2) +
    scale_color_viridis_c(name = NULL) +
    labs(title = etiqueta) +
    theme_minimal(base_size = 9) +
    theme(axis.text = element_blank())
}
p_eda <- map2(c(vars_socio$var, vars_modo$var),
              c(vars_socio$etiqueta, vars_modo$etiqueta),
              ~ mapa_puntos(datos_zat, .x, .y))
ggsave(file.path(RUTA_SALIDA, "mapas", "00_eda_valores_por_zat.png"),
       wrap_plots(p_eda, ncol = 4), width = 14, height = 4 * ceiling(length(p_eda) / 4),
       dpi = 150, bg = "white")


# -----------------------------------------------------------------------------
# 06. Máscara de Bogotá urbana y grilla de predicción
# -----------------------------------------------------------------------------
mascara <- datos_zat |>
  st_buffer(1500) |> st_union() |>
  st_buffer(-1000) |> st_make_valid() |>
  st_cast("POLYGON") |> st_sf()
mascara$area_km2 <- as.numeric(st_area(mascara)) / 1e6
mascara <- mascara |> filter(area_km2 >= 5) |> st_union() |> st_sf()

n_antes   <- nrow(datos_zat)
datos_zat <- datos_zat[mascara, ]
cat("ZAT excluidas por estar fuera de la mancha urbana:",
    n_antes - nrow(datos_zat), "\n")

grilla <- st_as_stars(st_bbox(mascara), dx = RES_GRILLA, dy = RES_GRILLA,
                      values = 1)
grilla <- grilla[mascara]
cat("\nCeldas de predicción dentro de Bogotá:", sum(!is.na(grilla[[1]])), "\n")

diag_bbox <- sqrt(diff(st_bbox(datos_zat)[c(1, 3)])^2 +
                  diff(st_bbox(datos_zat)[c(2, 4)])^2)
CUTOFF <- as.numeric(diag_bbox) / 3


# -----------------------------------------------------------------------------
# 07. Funciones auxiliares
# -----------------------------------------------------------------------------
ajustar_variograma <- function(formula, datos,
                               modelos = c("Sph", "Exp", "Gau", "Ste")) {
  v <- variogram(formula, datos, cutoff = CUTOFF, width = CUTOFF / 15)
  ajustes <- map(modelos, function(m) {
    ini <- vgm(psill = 0.7 * max(v$gamma), model = m,
               range = CUTOFF / 3, nugget = 0.3 * min(v$gamma), kappa = 0.5)
    kap <- if (m == "Ste") c(0.3, 0.5, 1, 2, 5) else FALSE
    f <- NULL
    invisible(capture.output(
      f <- tryCatch(suppressWarnings(fit.variogram(v, ini, fit.kappa = kap)),
                    error = function(e) NULL)))
    ok <- !is.null(f) && !isTRUE(attr(f, "singular")) &&
          all(f$psill >= 0) && all(f$range >= 0)
    if (ok) tibble(modelo = m, sse = attr(f, "SSErr"), fit = list(f)) else NULL
  }) |> list_rbind()

  if (nrow(ajustes) == 0) {
    warning("Ningún modelo convergió; se usa nugget puro (sin estructura espacial).")
    f <- vgm(psill = var(datos[[all.vars(formula)[1]]]), model = "Nug", range = 0)
    return(list(vario = v, fit = f, modelo = "Nug", tabla = NULL))
  }
  mejor <- ajustes |> slice_min(sse, n = 1)
  rango <- max(mejor$fit[[1]]$range)
  if (rango > CUTOFF) {
    message("  OJO: el rango (", round(rango / 1000), " km) supera la distancia ",
            "máxima del variograma (", round(CUTOFF / 1000), " km). El variograma ",
            "no se estabiliza: hay una TENDENCIA espacial (gradiente a escala ",
            "de ciudad), no solo autocorrelación local.")
  }
  list(vario = v, fit = mejor$fit[[1]], modelo = mejor$modelo,
       tabla = ajustes |> select(modelo, sse))
}

metricas_cv <- function(cv) {
  res <- cv$observed - cv$var1.pred
  z   <- res / sqrt(cv$var1.var)
  tibble(RMSE    = sqrt(mean(res^2)),
         MAE     = mean(abs(res)),
         R2      = cor(cv$observed, cv$var1.pred)^2,
         ME      = mean(res),
         Z_media = mean(z),
         Z_sd    = sd(z))
}

kriging_variable <- function(var, n_col, etiqueta, acotar_01 = FALSE) {
  cat("\n[Kriging ordinario]", etiqueta, "\n")
  d <- datos_zat |>
    filter(!is.na(.data[[var]]), .data[[n_col]] >= MIN_N) |>
    select(id_zat, all_of(c(var, n_col)))
  cat("  ZAT usadas:", nrow(d), "\n")

  f   <- as.formula(paste(var, "~ 1"))
  aju <- ajustar_variograma(f, d)
  cat("  Modelo de variograma elegido:", aju$modelo, "\n")
  print(aju$fit)

  cv  <- krige.cv(f, d, model = aju$fit, nmax = NMAX, verbose = FALSE,
                  nfold = if (is.na(NFOLD_CV)) nrow(d) else NFOLD_CV)
  met <- metricas_cv(cv) |> mutate(variable = var, etiqueta = etiqueta,
                                   modelo = aju$modelo, n_zat = nrow(d),
                                   .before = 1)
  cat(sprintf("  LOOCV  RMSE = %.4f | R² = %.3f | Z sd = %.2f\n",
              met$RMSE, met$R2, met$Z_sd))

  pred <- krige(f, d, grilla, model = aju$fit, nmax = NMAX, debug.level = 0)
  if (acotar_01) pred$var1.pred <- pmin(pmax(pred$var1.pred, 0), 1)

  write_stars(merge(pred[c("var1.pred", "var1.var")]),
              file.path(RUTA_SALIDA, "rasters", paste0("OK_", var, ".tif")))

  list(var = var, etiqueta = etiqueta, datos = d, ajuste = aju,
       cv = cv, metricas = met, pred = pred)
}

graficar_resultado <- function(r, prefijo) {
  vl <- variogramLine(r$ajuste$fit, maxdist = CUTOFF)
  p_v <- ggplot(r$ajuste$vario, aes(dist / 1000, gamma)) +
    geom_point(aes(size = np), color = "steelblue", alpha = 0.8) +
    geom_line(data = vl, aes(dist / 1000, gamma), color = "red") +
    scale_size_continuous(range = c(1, 3), guide = "none") +
    labs(title = paste("Variograma —", r$ajuste$modelo),
         x = "Distancia (km)", y = "Semivarianza") +
    theme_minimal(base_size = 9)

  p_p <- ggplot() +
    geom_stars(data = r$pred["var1.pred"]) +
    scale_fill_viridis_c(name = NULL, na.value = "transparent") +
    geom_sf(data = r$datos, size = 0.3, color = "white", alpha = 0.5) +
    labs(title = paste("Predicción —", r$etiqueta)) +
    coord_sf(datum = NA) + theme_void(base_size = 9)

  p_s <- ggplot() +
    geom_stars(data = r$pred["var1.var"]) +
    scale_fill_viridis_c(name = NULL, option = "magma", na.value = "transparent") +
    geom_sf(data = r$datos, size = 0.3, color = "white", alpha = 0.5) +
    labs(title = "Varianza de predicción") +
    coord_sf(datum = NA) + theme_void(base_size = 9)

  p <- (p_v | p_p | p_s) + plot_layout(widths = c(1, 1.2, 1.2))
  ggsave(file.path(RUTA_SALIDA, "mapas", paste0(prefijo, "_", r$var, ".png")),
         p, width = 13, height = 4.5, dpi = 150, bg = "white")
  p
}


# -----------------------------------------------------------------------------
# 08. Kriging Ordinario — variables sociodemográficas
# -----------------------------------------------------------------------------
res_socio <- pmap(vars_socio, function(var, n_col, etiqueta) {
  kriging_variable(var, n_col, etiqueta, acotar_01 = (var == "prop_mujer"))
})
names(res_socio) <- vars_socio$var
walk(res_socio, graficar_resultado, prefijo = "01_OK")


# -----------------------------------------------------------------------------
# 09. Kriging de Indicadores — modo de transporte
# -----------------------------------------------------------------------------
res_modo <- pmap(vars_modo, function(var, n_col, etiqueta) {
  kriging_variable(var, n_col, etiqueta, acotar_01 = TRUE)
})
names(res_modo) <- vars_modo$var

P <- do.call(c, map(res_modo, ~ .x$pred["var1.pred"]))
names(P) <- names(modos)
suma <- Reduce(`+`, map(names(P), ~ P[[.x]]))
cat("\nSuma de P(m) antes de normalizar — rango:",
    round(range(suma, na.rm = TRUE), 3), "\n")
P_norm <- P
for (m in names(P)) P_norm[[m]] <- P[[m]] / suma

for (m in names(modos)) {
  res_modo[[paste0("prop_", m)]]$pred$var1.pred <- P_norm[[m]]
}
walk(res_modo, graficar_resultado, prefijo = "02_IK")

P_largo <- merge(P_norm, name = "modo")
st_dimensions(P_largo)$modo$values <- unname(modos)
p_modos <- ggplot() +
  geom_stars(data = P_largo) +
  facet_wrap(~ modo, ncol = 3) +
  scale_fill_viridis_c(name = "Probabilidad", limits = c(0, NA),
                       na.value = "transparent") +
  coord_sf(datum = NA) + theme_void(base_size = 10) +
  labs(title = "Kriging de indicadores — probabilidad de cada modo (normalizada)")
ggsave(file.path(RUTA_SALIDA, "mapas", "03_IK_probabilidades_modos.png"),
       p_modos, width = 12, height = 8, dpi = 150, bg = "white")

mat <- sapply(names(P_norm), function(m) as.vector(P_norm[[m]]))
modo_max <- apply(mat, 1, function(x) if (all(is.na(x))) NA else which.max(x))
mapa_moda <- P_norm[1]; names(mapa_moda) <- "modo"
mapa_moda[["modo"]] <- structure(factor(unname(modos)[modo_max], levels = unname(modos)),
                                 dim = dim(P_norm[[1]]))
p_moda <- ggplot() + geom_stars(data = mapa_moda) +
  scale_fill_viridis_d(name = "Modo", na.value = "transparent", na.translate = FALSE) +
  coord_sf(datum = NA) + theme_void() +
  labs(title = "Modo más probable (kriging de indicadores)")
ggsave(file.path(RUTA_SALIDA, "mapas", "04_IK_modo_mas_probable.png"),
       p_moda, width = 6, height = 7, dpi = 150, bg = "white")
write_stars(merge(P_norm), file.path(RUTA_SALIDA, "rasters",
                                     "IK_probabilidades_normalizadas.tif"))


# -----------------------------------------------------------------------------
# 10. Resumen de métricas y gráficos de validación
# -----------------------------------------------------------------------------
metricas <- c(res_socio, res_modo) |> map("metricas") |> list_rbind() |>
  mutate(tipo = ifelse(variable %in% vars_socio$var, "OK sociodemográfica",
                       "Kriging de indicadores"))
print(metricas |> select(tipo, etiqueta, modelo, n_zat, RMSE, R2, Z_media, Z_sd),
      width = Inf)
write_csv(metricas, file.path(RUTA_SALIDA, "metricas_loocv.csv"))

cv_largo <- map(c(res_socio, res_modo), function(r) {
  as_tibble(st_drop_geometry(r$cv)) |>
    transmute(etiqueta = r$etiqueta, observado = observed,
              predicho = var1.pred, z = zscore)
}) |> list_rbind()

p_obs <- ggplot(cv_largo, aes(observado, predicho)) +
  geom_point(alpha = 0.3, size = 0.8, color = "steelblue") +
  geom_abline(color = "red", linetype = "dashed") +
  facet_wrap(~ etiqueta, scales = "free") +
  labs(title = "LOOCV — observado vs predicho por ZAT") +
  theme_minimal(base_size = 9)
ggsave(file.path(RUTA_SALIDA, "mapas", "05_loocv_obs_vs_pred.png"),
       p_obs, width = 12, height = 8, dpi = 150, bg = "white")

p_z <- ggplot(cv_largo, aes(z)) +
  geom_histogram(bins = 30, fill = "steelblue", alpha = 0.8) +
  geom_vline(xintercept = 0, color = "red", linetype = "dashed") +
  facet_wrap(~ etiqueta, scales = "free_y") +
  labs(title = "LOOCV — distribución de Z-scores (ideal: media 0, sd 1)") +
  theme_minimal(base_size = 9)
ggsave(file.path(RUTA_SALIDA, "mapas", "06_loocv_zscores.png"),
       p_z, width = 12, height = 8, dpi = 150, bg = "white")

saveRDS(list(datos_zat = datos_zat, socio = res_socio, modo = res_modo,
             metricas = metricas),
        file.path(RUTA_SALIDA, "resultados_kriging.rds"))
cat("\nListo. Resultados en:", normalizePath(RUTA_SALIDA), "\n")


# =============================================================================
# 11. Kriging Universal (con tendencia) vs Kriging Ordinario
# =============================================================================
xy_zat <- st_coordinates(datos_zat) / 1000
datos_zat$X <- xy_zat[, 1]; datos_zat$Y <- xy_zat[, 2]

cc <- st_coordinates(grilla)
grilla$X <- matrix(cc$x / 1000, nrow = dim(grilla)[1])
grilla$Y <- matrix(cc$y / 1000, nrow = dim(grilla)[1])
grilla$X[is.na(grilla[[1]])] <- NA
grilla$Y[is.na(grilla[[1]])] <- NA

kriging_universal <- function(var, n_col, etiqueta, acotar_01 = FALSE) {
  cat("\n[Kriging universal]", etiqueta, "\n")
  d <- datos_zat |>
    filter(!is.na(.data[[var]]), .data[[n_col]] >= MIN_N) |>
    select(id_zat, all_of(c(var, n_col)), X, Y)

  f   <- as.formula(paste(var, "~ X + Y"))
  aju <- ajustar_variograma(f, d)
  cat("  Modelo de variograma (residuos):", aju$modelo, "\n")

  cv  <- krige.cv(f, d, model = aju$fit, nmax = NMAX, verbose = FALSE,
                  nfold = if (is.na(NFOLD_CV)) nrow(d) else NFOLD_CV)
  met <- metricas_cv(cv) |> mutate(variable = var, etiqueta = etiqueta,
                                   modelo = aju$modelo, n_zat = nrow(d),
                                   .before = 1)
  cat(sprintf("  LOOCV  RMSE = %.4f | R² = %.3f | Z sd = %.2f\n",
              met$RMSE, met$R2, met$Z_sd))

  pred <- krige(f, d, grilla, model = aju$fit, nmax = NMAX, debug.level = 0)
  if (acotar_01) pred$var1.pred <- pmin(pmax(pred$var1.pred, 0), 1)
  write_stars(merge(pred[c("var1.pred", "var1.var")]),
              file.path(RUTA_SALIDA, "rasters", paste0("UK_", var, ".tif")))

  list(var = var, etiqueta = etiqueta, datos = d, ajuste = aju,
       cv = cv, metricas = met, pred = pred)
}

todas <- bind_rows(vars_socio, vars_modo)
res_uk <- pmap(todas, function(var, n_col, etiqueta) {
  kriging_universal(var, n_col, etiqueta, acotar_01 = grepl("^prop_", var))
})
names(res_uk) <- todas$var
walk(res_uk, graficar_resultado, prefijo = "07_UK")

comparacion <- bind_rows(
  metricas |> mutate(Metodo = "OK"),
  map(res_uk, "metricas") |> list_rbind() |> mutate(Metodo = "UK")
) |> select(etiqueta, Metodo, modelo, RMSE, R2, Z_sd)

print(comparacion |> arrange(etiqueta, Metodo), n = Inf)
write_csv(comparacion, file.path(RUTA_SALIDA, "comparacion_OK_vs_UK.csv"))

p_comp <- comparacion |>
  pivot_longer(c(RMSE, R2), names_to = "Metrica", values_to = "Valor") |>
  ggplot(aes(etiqueta, Valor, fill = Metodo)) +
  geom_col(position = "dodge") +
  facet_wrap(~ Metrica, scales = "free_x") +
  coord_flip() +
  labs(title = "Kriging Ordinario vs Kriging Universal (LOOCV)", x = NULL) +
  theme_minimal()
ggsave(file.path(RUTA_SALIDA, "mapas", "08_comparacion_OK_vs_UK.png"),
       p_comp, width = 11, height = 6, dpi = 150, bg = "white")
