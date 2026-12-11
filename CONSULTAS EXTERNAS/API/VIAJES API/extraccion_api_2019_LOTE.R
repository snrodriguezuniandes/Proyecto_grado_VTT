# EXTRACCIÓN API
# PASO 0 - Instalar paquetes
# ============================================================
paquetes_necesarios <- c("httr2", "jsonlite", "dplyr", "lubridate")
paquetes_faltantes <- paquetes_necesarios[!(paquetes_necesarios %in% installed.packages()[,"Package"])]
if (length(paquetes_faltantes) > 0) install.packages(paquetes_faltantes)

library(httr2)
library(jsonlite)
library(dplyr)
library(lubridate)


# ============================================================
# PASO 1 - Tu clave de API
# ============================================================
api_key <- "AIzaSyDYuzIyUA5gVAtRizhnCMzWhcsJLw-kRvw"


# ============================================================
# PASO 2 - Rutas y carpetas
# ============================================================
carpeta_datos_crudos <- "C:/Users/User/OneDrive/Documents/MIIA/TRABAJO DE GRADO I/TESIS/ENCUES_1/Encuesta de Movilidad 2019/BD EODH2019 FINAL v14022020/Archivos CSV"
carpeta_geografia     <- "C:/Users/User/OneDrive/Documents/MIIA/TRABAJO DE GRADO I/TESIS/Zonas_ZAT"
carpeta_trabajo       <- "C:/Users/User/OneDrive/Documents/MIIA/TRABAJO DE GRADO I/TESIS/API_2019"

ruta_viajes      <- file.path(carpeta_datos_crudos, "ViajesEODH2019.csv")
ruta_hogares     <- file.path(carpeta_datos_crudos, "HogaresEODH2019.csv")
ruta_centroides  <- file.path(carpeta_geografia, "zat_centroides_2019_latlon.csv")

stopifnot(
  "No se encontró ViajesEODH2019.csv"     = file.exists(ruta_viajes),
  "No se encontró HogaresEODH2019.csv"    = file.exists(ruta_hogares),
  "No se encontró zat_centroides_2019_latlon.csv" = file.exists(ruta_centroides)
)
if (!dir.exists(carpeta_trabajo)) dir.create(carpeta_trabajo, recursive = TRUE)
cat("Rutas verificadas correctamente.\n")


# ============================================================
# PASO 3 - Cargar y armar la base
# ============================================================
viajes  <- read.csv(ruta_viajes,  sep = ";", stringsAsFactors = FALSE, colClasses = c(id_hogar = "character"))
hogares <- read.csv(ruta_hogares, sep = ";", stringsAsFactors = FALSE, colClasses = c(Id_Hogar = "character"))
centroides <- read.csv(ruta_centroides)

viajes_trabajo  <- viajes[viajes$p17_Id_motivo_viaje == 1, ]
hogares_bogota  <- hogares[hogares$municipio == 11001, ]
base <- merge(viajes_trabajo, hogares_bogota, by.x = "id_hogar", by.y = "Id_Hogar")
cat("Total de viajes disponibles:", nrow(base), "\n")


# ============================================================
# PASO 4 - TAMAÑO DEL LOTE DE PRUEBA
# ============================================================
n_muestra <- 500   # <-- AJUSTA AQUÍ el tamaño del lote
muestra <- base[1:n_muestra, ]
cat("Lote inicial:", nrow(muestra), "viajes.\n")


# ============================================================
# PASO 5 - Fecha real + día de la semana
# ============================================================
muestra$fecha_real     <- as.Date(muestra$fecha, origin = "1899-12-30")
muestra$dia_semana_num <- as.integer(format(muestra$fecha_real, "%u"))

# ---- NUEVO: excluir viajes con fecha faltante/inválida ----
# (mismo criterio ya aplicado antes: descartar en vez de intentar corregir,
#  según lo que indicó Daniel para los casos atípicos)
n_antes <- nrow(muestra)
cat("Viajes con fecha faltante o inválida (se excluyen):", sum(is.na(muestra$dia_semana_num)), "\n")
muestra <- muestra[!is.na(muestra$dia_semana_num), ]
cat("Viajes después de excluir fechas inválidas:", nrow(muestra), "de", n_antes, "originales.\n")


# ============================================================
# PASO 6 - Hora del viaje (con el arreglo del bug de "60 minutos")
# ============================================================
muestra$hora_h <- floor(muestra$hora_inicio_viaje * 24)
muestra$hora_m <- round((muestra$hora_inicio_viaje * 24 - muestra$hora_h) * 60)
muestra$hora_h <- muestra$hora_h + (muestra$hora_m == 60)
muestra$hora_m <- ifelse(muestra$hora_m == 60, 0, muestra$hora_m)

# ---- Por si acaso: excluir también si hora_inicio_viaje viniera faltante ----
n_antes <- nrow(muestra)
muestra <- muestra[!is.na(muestra$hora_h) & !is.na(muestra$hora_m), ]
if (nrow(muestra) < n_antes) cat("Viajes excluidos adicionalmente por hora faltante:", n_antes - nrow(muestra), "\n")


# ============================================================
# PASO 7 - Proyectar a la próxima semana + combinar fecha-hora
# ============================================================
proyectar_fecha <- function(dia_semana_objetivo) {
  hoy <- Sys.Date()
  dia_hoy <- as.integer(format(hoy, "%u"))
  dias_a_sumar <- ((dia_semana_objetivo - dia_hoy) %% 7)
  if (dias_a_sumar == 0) dias_a_sumar <- 7
  hoy + dias_a_sumar
}

muestra$fecha_proyectada <- as.Date(sapply(muestra$dia_semana_num, proyectar_fecha), origin = "1970-01-01")
muestra$departure_datetime <- with_tz(
  as.POSIXct(paste(muestra$fecha_proyectada, sprintf("%02d:%02d:00", muestra$hora_h, muestra$hora_m)), tz = "America/Bogota"),
  "America/Bogota"
)

cat("\nLote final listo para consultar la API:", nrow(muestra), "viajes.\n\n")


# ============================================================
# PASO 8 - Función: consultar la Route Matrix API
# ============================================================
consultar_modo <- function(origen_lat, origen_lon, destino_lat, destino_lon, departure_datetime, modo) {

  BASE_URL <- "https://routes.googleapis.com/distanceMatrix/v2:computeRouteMatrix"

  body_request <- list(
    origins = list(list(waypoint = list(location = list(latLng = list(latitude = origen_lat, longitude = origen_lon))))),
    destinations = list(list(waypoint = list(location = list(latLng = list(latitude = destino_lat, longitude = destino_lon))))),
    travelMode = modo
  )

  if (modo %in% c("TRANSIT", "DRIVE", "TWO_WHEELER")) {
    departure_iso <- format(with_tz(departure_datetime, "America/Bogota"), "%Y-%m-%dT%H:%M:%S%z")
    departure_iso <- sub("(\\d{2})(\\d{2})$", "\\1:\\2", departure_iso)
    body_request$departureTime <- departure_iso
    if (modo %in% c("DRIVE", "TWO_WHEELER")) {
      body_request$routingPreference <- "TRAFFIC_AWARE_OPTIMAL"
    }
  }

  Sys.sleep(0.3)

  resp <- request(BASE_URL) |>
    req_headers(
      "Content-Type" = "application/json",
      "X-Goog-Api-Key" = api_key,
      "X-Goog-FieldMask" = "originIndex,destinationIndex,distanceMeters,duration,status,condition"
    ) |>
    req_body_json(body_request) |>
    req_error(is_error = function(resp) FALSE) |>
    req_perform()

  resultado <- tryCatch(fromJSON(resp_body_string(resp)), error = function(e) NULL)

  if (!is.null(resultado) && is.data.frame(resultado) && "duration" %in% names(resultado)) {
    duracion_seg <- as.numeric(gsub("s", "", resultado$duration[1]))
    distancia_m  <- resultado$distanceMeters[1]
    list(duracion_min = duracion_seg / 60, distancia_km = distancia_m / 1000, status = "OK")
  } else {
    mensaje <- if (!is.null(resultado$error)) resultado$error$message else "SIN_RUTA_O_ERROR"
    list(duracion_min = NA, distancia_km = NA, status = mensaje)
  }
}


# ============================================================
# PASO 9 - Modos a consultar (SIN bici - se calcula aparte con fórmula)
# ============================================================
modos_api    <- c("DRIVE", "TWO_WHEELER", "TRANSIT", "WALK")
nombres_modo <- c("Auto", "Moto", "Transporte público", "A pie")


# ============================================================
# PASO 10 - LOOP CON GUARDADO INCREMENTAL (cada 50 viajes)
# ============================================================
ruta_salida <- file.path(carpeta_trabajo, "lote_prueba_500_resultados.csv")
GUARDAR_CADA <- 50

filas_resultado <- list()
contador_elementos <- 0

for (i in 1:nrow(muestra)) {
  viaje <- muestra[i, ]

  origen_lat <- viaje$Latitud
  origen_lon <- viaje$Longitud

  destino <- centroides[centroides$id_zat == viaje$zat_destino, ]
  if (nrow(destino) == 0) {
    cat("Viaje", i, "sin centroide de destino, se salta.\n")
    next
  }
  destino_lat <- destino$centroide_lat[1]
  destino_lon <- destino$centroide_lon[1]

  distancia_auto_km <- NA

  for (j in seq_along(modos_api)) {
    res <- consultar_modo(origen_lat, origen_lon, destino_lat, destino_lon, viaje$departure_datetime, modos_api[j])
    contador_elementos <- contador_elementos + 1

    if (modos_api[j] == "DRIVE" && res$status == "OK") distancia_auto_km <- res$distancia_km

    filas_resultado[[length(filas_resultado) + 1]] <- data.frame(
      viaje_id = i, modo = nombres_modo[j],
      duracion_min = res$duracion_min, distancia_km = res$distancia_km, status = res$status,
      stringsAsFactors = FALSE
    )
    Sys.sleep(0.2)
  }

  if (!is.na(distancia_auto_km)) {
    tiempo_bici_min <- (distancia_auto_km / 13.7) * 60
    filas_resultado[[length(filas_resultado) + 1]] <- data.frame(
      viaje_id = i, modo = "Bici",
      duracion_min = tiempo_bici_min, distancia_km = distancia_auto_km, status = "OK_FORMULA",
      stringsAsFactors = FALSE
    )
  }

  if (i %% 10 == 0) cat("Progreso:", i, "de", nrow(muestra), "| Elementos consultados:", contador_elementos, "\n")

  if (i %% GUARDAR_CADA == 0) {
    resultados_parciales <- do.call(rbind, filas_resultado)
    write.csv(resultados_parciales, ruta_salida, row.names = FALSE)
    cat("  --> Guardado incremental hecho en el viaje", i, "\n")
  }
}


# ============================================================
# PASO 11 - Guardado final
# ============================================================
resultados_df <- do.call(rbind, filas_resultado)
write.csv(resultados_df, ruta_salida, row.names = FALSE)

cat("\n\n=== LOTE TERMINADO ===\n")
cat("Total de viajes procesados:", nrow(muestra), "\n")
cat("Total de elementos consultados a la API:", contador_elementos, "\n")
cat("Resultados guardados en:\n", ruta_salida, "\n")
cat("\n>>> SIGUIENTE PASO: revisa el gasto real en Google Cloud > Facturación.\n")
cat(">>> Divide ese gasto entre", contador_elementos, "para el costo real POR ELEMENTO.\n")
