# ACTUALIZAR LA BASE_MAESTRA CON LA RECONSULTA DE VIERNES


carpeta_trabajo <- "C:/Users/User/OneDrive/Documents/MIIA/TRABAJO DE GRADO I/TESIS/API_2019"
ruta_bm      <- file.path(carpeta_trabajo, "salidas", "BASE_MAESTRA_tiempos_costos_2019.csv")
ruta_backup  <- file.path(carpeta_trabajo, "salidas", "BASE_MAESTRA_tiempos_costos_2019_ANTES_reconsulta_viernes.csv")

archivos <- c("viajes_completos_reconsulta_viernes_lote_1_1000.csv",
              "viajes_completos_reconsulta_viernes_lote_1001_2000.csv",
              "viajes_completos_reconsulta_viernes_lote_3.csv",
              "viajes_completos_reconsulta_viernes_lote_4.csv",
              "viajes_completos_reconsulta_viernes_lote_5.csv")
modos_reconsultados <- c("Auto", "Moto", "Transporte público", "Bici")
columnas <- c("id_hogar", "id_persona", "id_viaje", "modo", "duracion_min", "distancia_km", "status")


# ---- 1. Cargar la base y guardar el respaldo (solo la primera vez) ----
bm <- read.csv(ruta_bm, stringsAsFactors = FALSE, colClasses = c(id_hogar = "character"))
if (!file.exists(ruta_backup)) {
  write.csv(bm, ruta_backup, row.names = FALSE)
  cat("Respaldo guardado:", ruta_backup, "\n")
} else {
  cat("Ya existe un respaldo; se usa la base ORIGINAL desde el respaldo.\n")
  bm <- read.csv(ruta_backup, stringsAsFactors = FALSE, colClasses = c(id_hogar = "character"))
}
cat("Base original:", nrow(bm), "filas\n")


# ---- 2. Juntar los 5 lotes ----
nuevos <- do.call(rbind, lapply(archivos, function(f)
  read.csv(file.path(carpeta_trabajo, f), stringsAsFactors = FALSE,
           colClasses = c(id_hogar = "character"))[, columnas]))
clave_viaje <- function(df) paste(df$id_hogar, df$id_persona, df$id_viaje, sep = "_")
viajes_reconsulta <- unique(clave_viaje(nuevos))
cat("Viajes reconsultados:", length(viajes_reconsulta), "| filas nuevas:", nrow(nuevos), "\n")
# 6 viajes de la reconsulta nunca entraron a la BASE_MAESTRA (no se consultaron en
# septiembre). No tienen fila de A pie, así que se dejan por fuera.
fuera <- !(clave_viaje(nuevos) %in% clave_viaje(bm))
cat("Viajes reconsultados que no están en la BASE_MAESTRA (se dejan por fuera):",
    length(unique(clave_viaje(nuevos)[fuera])), "\n")
nuevos <- nuevos[!fuera, ]
viajes_reconsulta <- unique(clave_viaje(nuevos))
cat("Viajes que se actualizan:", length(viajes_reconsulta), "| filas nuevas:", nrow(nuevos), "\n")

# ---- 3. Quitar las filas viejas (solo esos viajes y esos 4 modos) y pegar las nuevas ----
quitar <- clave_viaje(bm) %in% viajes_reconsulta & bm$modo %in% modos_reconsultados
cat("Filas viejas que se reemplazan:", sum(quitar), "\n")
bm_nueva <- rbind(bm[!quitar, columnas], nuevos)
bm_nueva <- bm_nueva[order(bm_nueva$id_hogar, bm_nueva$id_persona, bm_nueva$id_viaje,
                           match(bm_nueva$modo, c("Auto", "Moto", "Transporte público", "A pie", "Bici"))), ]


# ---- 4. Verificaciones ANTES de guardar ----
cat("\n=== VERIFICACIÓN ===\n")
cat("Filas: antes", nrow(bm), "| quitadas", sum(quitar), "| nuevas", nrow(nuevos),
    "| después", nrow(bm_nueva), "\n")
stopifnot("El número de filas no cuadra" = nrow(bm_nueva) == nrow(bm) - sum(quitar) + nrow(nuevos))
stopifnot("Se perdió algún viaje" = length(unique(clave_viaje(bm_nueva))) == length(unique(clave_viaje(bm))))
stopifnot("Hay filas repetidas (mismo viaje y modo)" =
            !any(duplicated(paste(clave_viaje(bm_nueva), bm_nueva$modo))))

# A pie no debe haber cambiado
pie_antes   <- bm[bm$modo == "A pie", ]
pie_despues <- bm_nueva[bm_nueva$modo == "A pie", ]
stopifnot("A pie cambió y no debía" =
            nrow(pie_antes) == nrow(pie_despues) &&
            isTRUE(all.equal(sum(pie_antes$duracion_min, na.rm = TRUE), sum(pie_despues$duracion_min, na.rm = TRUE))))

# Cómo cambiaron los tiempos de esos viajes (fin de semana -> viernes)
antes   <- bm[quitar, ];  antes$momento <- "Fin de semana"
despues <- nuevos;        despues$momento <- "Viernes"
comp <- rbind(antes[, c("modo", "duracion_min", "momento")], despues[, c("modo", "duracion_min", "momento")])
cat("\nMediana de duración (min), mismos 4.775 viajes:\n")
print(round(tapply(comp$duracion_min, list(comp$modo, comp$momento), median, na.rm = TRUE), 1))
cat("\nEstados en la base actualizada:\n"); print(table(bm_nueva$modo, bm_nueva$status))


# ---- 5. Guardar (sobrescribe la BASE_MAESTRA; el original queda en el respaldo) ----
write.csv(bm_nueva, ruta_bm, row.names = FALSE)
cat("\n BASE MAESTRA actualizada:", ruta_bm, "\n")
