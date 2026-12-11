carpeta_trabajo <- "C:/Users/User/OneDrive/Documents/MIIA/TRABAJO DE GRADO I/TESIS/API_2019"
carpeta_datos_crudos <- "C:/Users/User/OneDrive/Documents/MIIA/TRABAJO DE GRADO I/TESIS/ENCUES_1/Encuesta de Movilidad 2019/BD EODH2019 FINAL v14022020/Archivos CSV"

base_maestra <- read.csv(file.path(carpeta_trabajo, "BASE_MAESTRA_tiempos_costos_2019.csv"), stringsAsFactors = FALSE, colClasses = c(id_hogar = "character"))
aux_duracion <- read.csv(file.path(carpeta_datos_crudos, "Aux_DuraciónEODH2019.csv"), sep = ";", stringsAsFactors = FALSE, colClasses = c(id_hogar = "character"))

# Revisemos primero cómo se ve esta tabla, antes de cruzar nada
head(aux_duracion)
colnames(aux_duracion)


mapa_modo <- c(
  'A pie' = 'A pie', 'Auto' = 'Auto', 'Transporte publico individual' = 'Auto',
  'TransMilenio' = 'Transporte público', 'SITP Zonal' = 'Transporte público',
  'SITP Provisional' = 'Transporte público', 'Alimentador' = 'Transporte público',
  'Cable' = 'Transporte público', 'Intermunicipal' = 'Transporte público',
  'Bicicleta' = 'Bici', 'Moto' = 'Moto', 'Transporte informal' = 'Otros',
  'Transporte Escolar' = 'Otros', 'Otro' = 'Otros', 'Bicitaxi' = 'Otros', 'Patineta' = 'Otros'
)

aux_duracion$modo_homologado <- mapa_modo[aux_duracion$modo_principal]

cat("¿Alguna categoría sin mapear? (debe ser 0):", sum(is.na(aux_duracion$modo_homologado)), "\n")
cat("\n¿Cuántos viajes tienen duracion = 0?:", sum(aux_duracion$duracion == 0, na.rm=TRUE), "\n")
cat("¿Cuántos tienen duracion faltante (NA)?:", sum(is.na(aux_duracion$duracion)), "\n")

# Distribución rápida de duracion, para ver si hay algo raro
summary(aux_duracion$duracion)


# Cruzar la duración reportada con los resultados de la API
comparacion <- merge(
  aux_duracion[, c("id_hogar","id_persona","id_viaje","modo_homologado","duracion")],
  base_maestra,
  by = c("id_hogar","id_persona","id_viaje")
)

# Nos quedamos SOLO con las filas donde el modo de la API coincide con el modo que la persona usó
comparacion_modo_elegido <- comparacion[comparacion$modo_homologado == comparacion$modo, ]

# ---- NUEVO: flag en vez de eliminar ----
comparacion_modo_elegido$flag_duracion_cero <- comparacion_modo_elegido$duracion == 0
comparacion_modo_elegido$flag_api_fallo <- !(comparacion_modo_elegido$status %in% c("OK", "OK_FORMULA"))

cat("Total de pares (reportado vs. API) para el modo elegido:", nrow(comparacion_modo_elegido), "\n")
cat("Marcados con duracion=0:", sum(comparacion_modo_elegido$flag_duracion_cero), "\n")
cat("Marcados con fallo de API:", sum(comparacion_modo_elegido$flag_api_fallo), "\n")

# Guardamos el archivo COMPLETO (con los flags, sin borrar nada) para consultarlo con Daniel
write.csv(comparacion_modo_elegido, file.path(carpeta_trabajo, "comparacion_reportado_vs_API_CON_FLAGS.csv"), row.names = FALSE)

# Para la regresión en SÍ, usamos un subconjunto temporal que excluye los flags (sin tocar el archivo completo)
datos_regresion <- comparacion_modo_elegido[!comparacion_modo_elegido$flag_duracion_cero & !comparacion_modo_elegido$flag_api_fallo, ]

cat("\nDisponibles para la regresión (excluyendo flags temporalmente):", nrow(datos_regresion), "\n")
print(table(datos_regresion$modo))


cat("¿Cuántos duracion_min = 0?:", sum(datos_regresion$duracion_min == 0, na.rm=TRUE), "\n")
cat("¿Cuántos duracion_min negativos?:", sum(datos_regresion$duracion_min < 0, na.rm=TRUE), "\n")
cat("¿Cuántos duracion_min NA?:", sum(is.na(datos_regresion$duracion_min)), "\n")

# ¿En qué modo(s) está pasando esto?
print(table(datos_regresion$modo[datos_regresion$duracion_min == 0 | is.na(datos_regresion$duracion_min)]))


# ---- NUEVO flag: duracion_min (de la API) = 0 ----
comparacion_modo_elegido$flag_api_cero <- comparacion_modo_elegido$duracion_min == 0

cat("Marcados con duracion_min (API) = 0:", sum(comparacion_modo_elegido$flag_api_cero, na.rm=TRUE), "\n")

# Buscar en TODA la base maestra (los 5 modos, todos los viajes), no solo el subconjunto de Auto elegido
casos_distancia_casi_cero <- base_maestra[
  !is.na(base_maestra$distancia_km) & base_maestra$distancia_km < 0.05 &  # menos de 50 metros
    base_maestra$status %in% c("OK", "OK_FORMULA"),
]

cat("Total de registros (viaje x modo) con distancia casi nula en TODA la base:", nrow(casos_distancia_casi_cero), "\n")

# ¿Cuántos VIAJES distintos son (no registros, porque un viaje puede repetirse en varios modos)?
viajes_unicos_afectados <- unique(casos_distancia_casi_cero[, c("id_hogar","id_persona","id_viaje")])
cat("Viajes ÚNICOS afectados:", nrow(viajes_unicos_afectados), "\n")

# Desglose por modo, para ver si el patrón se concentra en alguno
print(table(casos_distancia_casi_cero$modo))

# Ver la distribución completa de duracion_min para estos casos
print(summary(casos_distancia_casi_cero$duracion_min))

# Re-guardar el archivo completo con TODOS los flags (sin borrar nada)
write.csv(comparacion_modo_elegido, file.path(carpeta_trabajo, "comparacion_reportado_vs_API_CON_FLAGS.csv"), row.names = FALSE)

# Reconstruir el subconjunto para la regresión, excluyendo TODOS los flags
datos_regresion <- comparacion_modo_elegido[
  !comparacion_modo_elegido$flag_duracion_cero &
    !comparacion_modo_elegido$flag_api_fallo &
    !comparacion_modo_elegido$flag_api_cero,
]

cat("\nDisponibles para la regresión (excluyendo todos los flags):", nrow(datos_regresion), "\n")
print(table(datos_regresion$modo))

casos_auto_cero <- comparacion_modo_elegido[comparacion_modo_elegido$flag_api_cero, ]
print(casos_auto_cero[, c("id_hogar","id_persona","id_viaje","duracion","duracion_min","distancia_km","status")])


resultados_regresion <- lapply(modos_a_ajustar, function(m) ajustar_regresion_modo(datos_regresion, m))
names(resultados_regresion) <- modos_a_ajustar