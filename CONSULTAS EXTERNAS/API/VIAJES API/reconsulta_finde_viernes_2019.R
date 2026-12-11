# RECONSULTA API - VIAJES CON FECHA DE ENCUESTA EN FIN DE SEMANA (POR LOTES)


# PASO 0 - Paquetes
# ============================================================
paquetes_necesarios <- c("httr2", "jsonlite", "dplyr", "lubridate")
paquetes_faltantes <- paquetes_necesarios[!(paquetes_necesarios %in% installed.packages()[,"Package"])]
if (length(paquetes_faltantes) > 0) install.packages(paquetes_faltantes)

library(httr2)
library(jsonlite)
library(dplyr)
library(lubridate)


# ============================================================
# PASO 1 - Rutas y clave de la API
# ============================================================
carpeta_datos_crudos <- "C:/Users/User/OneDrive/Documents/MIIA/TRABAJO DE GRADO I/TESIS/ENCUES_1/Encuesta de Movilidad 2019/BD EODH2019 FINAL v14022020/Archivos CSV"
carpeta_geografia    <- "C:/Users/User/OneDrive/Documents/MIIA/TRABAJO DE GRADO I/TESIS/Zonas_ZAT"
carpeta_trabajo      <- "C:/Users/User/OneDrive/Documents/MIIA/TRABAJO DE GRADO I/TESIS/API_2019"

ruta_viajes     <- file.path(carpeta_datos_crudos, "ViajesEODH2019.csv")
ruta_hogares    <- file.path(carpeta_datos_crudos, "HogaresEODH2019.csv")
ruta_centroides <- file.path(carpeta_geografia, "salidas", "zat_centroides_2019_latlon.csv")
ruta_lista      <- file.path(carpeta_trabajo, "lista_lote_5.csv")   # o lista_lote_4.csv / lista_lote_5.csv
ruta_clave      <- file.path(carpeta_trabajo, "api_key.txt")

stopifnot(
  "No se encontró ViajesEODH2019.csv"             = file.exists(ruta_viajes),
  "No se encontró HogaresEODH2019.csv"            = file.exists(ruta_hogares),
  "No se encontró zat_centroides_2019_latlon.csv" = file.exists(ruta_centroides),
  "No se encontró viajes_reconsulta_viernes.csv"  = file.exists(ruta_lista),
  "No se encontró api_key.txt"                    = file.exists(ruta_clave)
)

# La clave se lee de un archivo aparte (no queda escrita en el código)
api_key <- trimws(readLines(ruta_clave, warn = FALSE)[1])
cat("Rutas verificadas correctamente.\n")


# ============================================================
# PASO 2 - Cargar y quedarse solo con los viajes de la lista
# ============================================================
viajes     <- read.csv(ruta_viajes,  sep = ";", stringsAsFactors = FALSE, colClasses = c(id_hogar = "character"))
hogares    <- read.csv(ruta_hogares, sep = ";", stringsAsFactors = FALSE, colClasses = c(Id_Hogar = "character"))
centroides <- read.csv(ruta_centroides)
lista      <- read.csv(ruta_lista, stringsAsFactors = FALSE, colClasses = c(id_hogar = "character"))

viajes_trabajo <- viajes[viajes$p17_Id_motivo_viaje == 1, ]
hogares_bogota <- hogares[hogares$municipio == 11001, ]
hogares_bogota$Latitud  <- as.numeric(gsub(",", ".", hogares_bogota$Latitud))
hogares_bogota$Longitud <- as.numeric(gsub(",", ".", hogares_bogota$Longitud))

base  <- merge(viajes_trabajo, hogares_bogota, by.x = "id_hogar", by.y = "Id_Hogar")
todos <- merge(base, lista, by = c("id_hogar", "id_persona", "id_viaje"))

# Orden fijo, para que los rangos de los lotes sean siempre los mismos viajes
todos <- todos[order(todos$id_hogar, todos$id_persona, todos$id_viaje), ]
rownames(todos) <- NULL

cat("Viajes en la lista:", nrow(lista), "| encontrados en la encuesta:", nrow(todos), "\n")
stopifnot("No todos los viajes de la lista se encontraron" = nrow(todos) == nrow(lista))


# ============================================================
# PASO 3 - RANGO DEL LOTE A PROCESAR (AJUSTA ESTOS 2 NÚMEROS CADA VEZ)
# ============================================================
# Lotes sugeridos (~1.000 viajes cada uno):
#   Lote 1:  1    - 1000
#   Lote 2:  1001 - 2000
#   Lote 3:  2001 - 3000
#   Lote 4:  3001 - 4000
#   Lote 5:  4001 - 4775
rango_inicio <- 1      # <-- AJUSTA aquí el inicio de este lote
rango_fin    <- 775   # <-- AJUSTA aquí el final de este lote

rango_fin <- min(rango_fin, nrow(todos))
restante  <- todos[rango_inicio:rango_fin, ]
cat("Procesando lote: viajes", rango_inicio, "a", rango_fin, "(", nrow(restante), "viajes )\n")

sufijo_lote <- "reconsulta_viernes_lote_5"

print(sufijo_lote)

# ============================================================
# PASO 4 - Verificar que sean de fin de semana y pasarlos a VIERNES
# ============================================================
dia_encuesta <- as.integer(format(as.Date(restante$fecha, origin = "1899-12-30"), "%u"))  # 6 = sáb, 7 = dom
cat("Días de la encuesta en este lote (deben ser solo 6 y 7):\n"); print(table(dia_encuesta))
stopifnot("Hay viajes que no son de fin de semana" = all(dia_encuesta %in% c(6, 7)))
restante$dia_semana_num <- 5   # viernes


# ============================================================
# PASO 5 - Hora del viaje (igual que el script original)
# ============================================================
restante$hora_h <- floor(restante$hora_inicio_viaje * 24)
restante$hora_m <- round((restante$hora_inicio_viaje * 24 - restante$hora_h) * 60)
restante$hora_h <- restante$hora_h + (restante$hora_m == 60)
restante$hora_m <- ifelse(restante$hora_m == 60, 0, restante$hora_m)

n_antes <- nrow(restante)
restante <- restante[!is.na(restante$hora_h) & !is.na(restante$hora_m), ]
if (nrow(restante) < n_antes) cat("Viajes excluidos por hora faltante:", n_antes - nrow(restante), "\n")


# ============================================================
# PASO 6 - Viernes futuro + combinar fecha-hora
# ============================================================
# Un viernes entre 7 y 13 días desde hoy, para que ninguna consulta quede en el
# pasado aunque el lote tarde varias horas.
hoy <- Sys.Date()
dia_hoy <- as.integer(format(hoy, "%u"))
viernes_futuro <- hoy + ((5 - dia_hoy) %% 7) + 7
cat("\nViernes que se usa para consultar:", format(viernes_futuro, "%A %d/%m/%Y"), "\n")
cat("REVISA que ese viernes NO sea festivo en Colombia (el tráfico sería distinto).\n")

restante$departure_datetime <- as.POSIXct(
  paste(viernes_futuro, sprintf("%02d:%02d:00", restante$hora_h, restante$hora_m)),
  tz = "America/Bogota"
)


# ============================================================
# PASO 7 - OPTIMIZACIÓN: combinaciones únicas (origen + ZAT destino + hora)
# ============================================================
restante$clave_unica <- paste(
  round(restante$Latitud, 6), round(restante$Longitud, 6),
  restante$zat_destino, restante$dia_semana_num,
  restante$hora_h, restante$hora_m,
  sep = "_"
)
combinaciones_unicas <- restante[!duplicated(restante$clave_unica), ]

modos_api    <- c("DRIVE", "TWO_WHEELER", "TRANSIT")
nombres_modo <- c("Auto", "Moto", "Transporte público")

cat("\n=== ANTES DE CONSULTAR ===\n")
cat("Viajes del lote:", nrow(restante), "\n")
cat("Combinaciones únicas a consultar:", nrow(combinaciones_unicas), "\n")
cat("Consultas a la API (combinaciones x 3 modos):", nrow(combinaciones_unicas) * 3, "\n")

# ============================================================
# PASO 8 - Función: consultar la Route Matrix API (igual que el original)
# ============================================================
consultar_modo <- function(origen_lat, origen_lon, destino_lat, destino_lon, departure_datetime, modo) {
  
  BASE_URL <- "https://routes.googleapis.com/distanceMatrix/v2:computeRouteMatrix"
  
  body_request <- list(
    origins = list(list(waypoint = list(location = list(latLng = list(latitude = origen_lat, longitude = origen_lon))))),
    destinations = list(list(waypoint = list(location = list(latLng = list(latitude = destino_lat, longitude = destino_lon))))),
    travelMode = modo
  )
  
  departure_iso <- format(with_tz(departure_datetime, "America/Bogota"), "%Y-%m-%dT%H:%M:%S%z")
  departure_iso <- sub("(\\d{2})(\\d{2})$", "\\1:\\2", departure_iso)
  body_request$departureTime <- departure_iso
  if (modo %in% c("DRIVE", "TWO_WHEELER")) {
    body_request$routingPreference <- "TRAFFIC_AWARE_OPTIMAL"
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
# PASO 9 - LOOP: consultar las combinaciones únicas, con guardado incremental
# ============================================================
ruta_salida_combinaciones <- file.path(carpeta_trabajo, paste0("combinaciones_unicas_", sufijo_lote, ".csv"))
GUARDAR_CADA <- 100

filas_resultado <- list()
contador_elementos <- 0

for (i in 1:nrow(combinaciones_unicas)) {
  viaje <- combinaciones_unicas[i, ]
  
  destino <- centroides[centroides$id_zat == viaje$zat_destino, ]
  if (nrow(destino) == 0) {
    cat("Combinación", i, "sin centroide de destino, se salta.\n")
    next
  }
  
  distancia_auto_km <- NA
  
  for (j in seq_along(modos_api)) {
    res <- consultar_modo(viaje$Latitud, viaje$Longitud, destino$centroide_lat[1], destino$centroide_lon[1],
                          viaje$departure_datetime, modos_api[j])
    contador_elementos <- contador_elementos + 1
    
    if (modos_api[j] == "DRIVE" && res$status == "OK") distancia_auto_km <- res$distancia_km
    
    filas_resultado[[length(filas_resultado) + 1]] <- data.frame(
      clave_unica = viaje$clave_unica, modo = nombres_modo[j],
      duracion_min = res$duracion_min, distancia_km = res$distancia_km, status = res$status,
      stringsAsFactors = FALSE
    )
    Sys.sleep(0.2)
  }
  
  if (!is.na(distancia_auto_km)) {
    filas_resultado[[length(filas_resultado) + 1]] <- data.frame(
      clave_unica = viaje$clave_unica, modo = "Bici",
      duracion_min = (distancia_auto_km / 13.7) * 60, distancia_km = distancia_auto_km, status = "OK_FORMULA",
      stringsAsFactors = FALSE
    )
  }
  
  if (i %% 20 == 0) cat("Progreso:", i, "de", nrow(combinaciones_unicas), "combinaciones | Elementos:", contador_elementos, "\n")
  
  if (i %% GUARDAR_CADA == 0) {
    write.csv(do.call(rbind, filas_resultado), ruta_salida_combinaciones, row.names = FALSE)
    cat("  --> Guardado incremental hecho en la combinación", i, "\n")
  }
}


# ============================================================
# PASO 10 - Guardado final del lote
# ============================================================
resultados_combinaciones <- do.call(rbind, filas_resultado)
write.csv(resultados_combinaciones, ruta_salida_combinaciones, row.names = FALSE)

resultado_final <- merge(
  restante[, c("id_hogar", "id_persona", "id_viaje", "clave_unica")],
  resultados_combinaciones,
  by = "clave_unica"
)
ruta_salida_final <- file.path(carpeta_trabajo, paste0("viajes_completos_", sufijo_lote, ".csv"))
write.csv(resultado_final, ruta_salida_final, row.names = FALSE)

cat("\n\n=== LOTE TERMINADO ===\n")
cat("Viajes cubiertos:", length(unique(paste(resultado_final$id_hogar, resultado_final$id_persona, resultado_final$id_viaje))),
    "de", nrow(restante), "\n")
cat("Elementos consultados a la API:", contador_elementos, "\n")
cat("Resultados por modo y estado:\n"); print(table(resultado_final$modo, resultado_final$status))
cat("Archivo final del lote:", ruta_salida_final, "\n")

