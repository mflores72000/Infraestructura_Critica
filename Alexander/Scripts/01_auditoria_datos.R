# ============================================================================
# BATADAL | PASO 01 - AUDITORIA REPRODUCIBLE DE LOS ARCHIVOS
# Unidad de analisis: DIA con 24 observaciones horarias por senal.
# No entrena modelos, NO utiliza ATT_FLAG como predictor, NO construye alertas.
# Requiere ejecutar previamente 00A y 00_configuracion.R en el proyecto.
# ============================================================================

options(stringsAsFactors = FALSE)
raiz <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
ruta_cfg <- file.path(raiz, "Configuracion", "00_configuracion.rds")
if (!file.exists(ruta_cfg)) {
  stop("Falta Configuracion/00_configuracion.rds. Ejecuta primero el Paso 00.")
}
cfg <- readRDS(ruta_cfg)
if (!identical(normalizePath(cfg$raiz, winslash = "/", mustWork = TRUE), raiz)) {
  stop("La configuracion fue guardada desde otra carpeta.\n",
       "Abre la raiz correcta del proyecto y reejecuta el Paso 00.")
}

ruta_originales <- file.path(raiz, "Datos", "Originales")
archivos <- c(dataset03 = cfg$datos$archivo_dataset03,
              dataset04 = cfg$datos$archivo_dataset04,
              test = cfg$datos$archivo_test)
ubicaciones <- setNames(file.path(ruta_originales, unname(archivos)),
                       names(archivos))
faltantes <- names(archivos)[!file.exists(ubicaciones)]
if (length(faltantes)) {
  stop("Faltan archivos originales para: ", paste(faltantes, collapse = ", "),
       ". Ejecuta primero Scripts/00A_preparar_archivos.R.")
}

dir_tablas <- file.path(raiz, "Resultados", "Tablas")
dir_reporte <- file.path(raiz, "Resultados", "Reportes")
dir_proc <- file.path(raiz, "Datos", "Procesados")
for (d in c(dir_tablas, dir_reporte, dir_proc)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# Usamos UTC SOLO para que el parseo de etiquetas horarias no este sujeto a
# cambios de hora del sistema. No se infiere aqui el huso horario real de BATADAL.
# Se conserva la fecha/hora textual original sin ninguna conversion geografica.
leer_y_auditar <- function(conjunto, ruta_csv) {
  x <- utils::read.csv(ruta_csv, header = TRUE, sep = ",", quote = '"',
                       check.names = FALSE, stringsAsFactors = FALSE,
                       na.strings = c("", "NA", "NaN", "NULL"),
                       fileEncoding = "UTF-8-BOM")
  nombres_originales <- names(x)
  names(x) <- trimws(names(x))
  if (anyDuplicated(names(x))) {
    stop(conjunto, ": columnas repetidas tras eliminar espacios del encabezado.")
  }
  if (!("DATETIME" %in% names(x))) stop(conjunto, ": no tiene DATETIME.")
  senales <- setdiff(names(x), c("DATETIME", "ATT_FLAG"))
  fechas_texto <- trimws(as.character(x$DATETIME))
  fechas <- as.POSIXct(fechas_texto, format = cfg$datos$formato_fecha, tz = "UTC")
  parseo_fallido <- is.na(fechas)
  fecha_dia <- as.Date(fechas, tz = "UTC")
  horas <- suppressWarnings(as.integer(format(fechas, "%H", tz = "UTC")))

  # Distinguir ausencias y celdas no convertibles, sin imputar nada.
  n_invalidos <- integer(length(senales))
  n_faltantes <- integer(length(senales))
  n_unicos <- integer(length(senales))
  binarias <- logical(length(senales))
  constantes <- logical(length(senales))
  for (k in seq_along(senales)) {
    nm <- senales[k]
    original <- trimws(as.character(x[[nm]]))
    numero <- suppressWarnings(as.numeric(original))
    invalido <- !is.na(original) & nzchar(original) & is.na(numero)
    n_invalidos[k] <- sum(invalido)
    n_faltantes[k] <- sum(is.na(numero))
    valores <- unique(numero[!is.na(numero)])
    n_unicos[k] <- length(valores)
    binarias[k] <- length(valores) > 0 && all(valores %in% c(0, 1))
    constantes[k] <- length(valores) == 1
    x[[nm]] <- numero
  }

  if (any(parseo_fallido)) {
    warning(conjunto, ": existen ", sum(parseo_fallido),
            " fechas ilegibles. Quedan registradas y sus filas no forman dias completos.")
  }
  validos <- which(!is.na(fecha_dia))
  indices <- split(validos, as.character(fecha_dia[validos]))
  dias <- lapply(names(indices), function(d) {
    ix <- indices[[d]]
    hs <- horas[ix]
    n_miss_senales <- sum(vapply(x[senales], function(v) sum(is.na(v[ix])), integer(1)))
    horario_completo <- length(ix) == 24L &&
      !anyNA(hs) && identical(sort(hs), 0:23)
    data.frame(conjunto = conjunto, fecha = d,
               registros = length(ix),
               horas_distintas = length(unique(hs[!is.na(hs)])),
               horas_duplicadas = sum(duplicated(hs[!is.na(hs)])),
               celdas_senales_faltantes = n_miss_senales,
               completo_24_horas = horario_completo,
               util_sin_faltantes = horario_completo && n_miss_senales == 0L,
               stringsAsFactors = FALSE)
  })
  por_dia <- if (length(dias)) do.call(rbind, dias) else {
    data.frame(conjunto=character(), fecha=character(), registros=integer(),
               horas_distintas=integer(), horas_duplicadas=integer(),
               celdas_senales_faltantes=integer(), completo_24_horas=logical(),
               util_sin_faltantes=logical())
  }
  if (nrow(por_dia)) por_dia <- por_dia[order(por_dia$fecha), , drop = FALSE]

  por_variable <- data.frame(
    conjunto = conjunto, variable = senales,
    n_faltantes_o_no_numericos = n_faltantes,
    n_no_convertibles = n_invalidos,
    n_valores_distintos = n_unicos,
    binaria_0_1 = binarias,
    constante_en_este_archivo = constantes,
    stringsAsFactors = FALSE
  )

  etiqueta_existe <- "ATT_FLAG" %in% names(x)
  if (etiqueta_existe) {
    etiqueta <- suppressWarnings(as.numeric(trimws(as.character(x$ATT_FLAG))))
    tabla_et <- table(ifelse(is.na(etiqueta), "NA", as.character(etiqueta)))
    cat("  ATT_FLAG observado: ",
        paste(names(tabla_et), as.integer(tabla_et), sep = "=", collapse = "; "),
        "\n", sep = "")
  } else {
    cat("  ATT_FLAG ausente: etiquetas test se reconstruiran despues ",
        "desde ventanas documentadas.\n", sep = "")
  }

  n_completos <- sum(por_dia$completo_24_horas)
  n_utiles <- sum(por_dia$util_sin_faltantes)
  resumen <- data.frame(
    conjunto = conjunto,
    filas_csv = nrow(x),
    columnas_csv = ncol(x),
    senales = length(senales),
    fechas_ilegibles = sum(parseo_fallido),
    fechas_duplicadas = sum(duplicated(fechas_texto[!parseo_fallido])),
    dias_observados = nrow(por_dia),
    dias_con_24_horas = n_completos,
    dias_completos_sin_na = n_utiles,
    dias_incompletos_o_con_na = nrow(por_dia) - n_utiles,
    celdas_no_convertibles = sum(n_invalidos),
    variables_constantes_archivo = sum(constantes),
    variables_binarias_archivo = sum(binarias),
    incluye_ATT_FLAG = etiqueta_existe,
    md5 = unname(tools::md5sum(ruta_csv)),
    stringsAsFactors = FALSE
  )
  list(resumen = resumen, por_dia = por_dia, por_variable = por_variable,
       datos = x, fechas_dia = fecha_dia, horas = horas,
       encabezados_originales = nombres_originales)
}

cat("\n=== BATADAL | PASO 01: AUDITORIA DE DATOS ===\n")
cat("Raiz: ", raiz, "\n", sep = "")
auditados <- list()
for (nm in names(archivos)) {
  cat("\nLeyendo ", nm, ": ", basename(ubicaciones[[nm]]), "\n", sep = "")
  auditados[[nm]] <- leer_y_auditar(nm, ubicaciones[[nm]])
}

resumen <- do.call(rbind, lapply(auditados, `[[`, "resumen"))
detalle_dias <- do.call(rbind, lapply(auditados, `[[`, "por_dia"))
detalle_vars <- do.call(rbind, lapply(auditados, `[[`, "por_variable"))
rownames(resumen) <- rownames(detalle_dias) <- rownames(detalle_vars) <- NULL

utils::write.csv(resumen, file.path(dir_tablas, "01_resumen_archivos.csv"), row.names = FALSE)
utils::write.csv(detalle_dias, file.path(dir_tablas, "01_auditoria_por_dia.csv"), row.names = FALSE)
utils::write.csv(detalle_vars, file.path(dir_tablas, "01_auditoria_por_variable.csv"), row.names = FALSE)

# Particion cronologica: solo los dias de dataset03 con 24 horas y sin NA.
d03 <- auditados$dataset03$por_dia
dias_d03 <- d03$fecha[d03$util_sin_faltantes]
if (length(dias_d03) == 365L) {
  particion <- data.frame(
    fecha = dias_d03,
    indice_dia = seq_along(dias_d03),
    grupo = c(rep("entrenamiento", cfg$separacion$n_ajuste),
              rep("calibracion", cfg$separacion$n_calibracion)),
    stringsAsFactors = FALSE
  )
  utils::write.csv(particion,
                   file.path(dir_tablas, "01_particion_dataset03_255_110.csv"),
                   row.names = FALSE)
  saveRDS(particion, file.path(dir_proc, "01_particion_dataset03_255_110.rds"))
  cat("\nParticion 255/110 guardada: fechas de dataset03 sin barajar.\n")
} else {
  warning("Se obtuvieron ", length(dias_d03),
          " dias completos sin NA en dataset03; esperados: 365. ",
          "No se ha creado una particion 255/110 hasta resolver la auditoria.")
}

# NO imputar ni eliminar silenciosamente los dias que incumplan condiciones.
alertas <- character()
for (nm in names(auditados)) {
  info <- auditados[[nm]]$resumen
  esperado <- cfg$datos$dias_completos_esperados[[nm]]
  if (info$dias_completos_sin_na != esperado) {
    alertas <- c(alertas, paste0(nm, ": se esperaban ", esperado,
                                " dias utiles y se encontraron ",
                                info$dias_completos_sin_na))
  }
  if (info$senales != cfg$datos$senales_esperadas) {
    alertas <- c(alertas, paste0(nm, ": senales = ", info$senales,
                                " (esperadas 43)"))
  }
  if (info$fechas_duplicadas > 0) {
    alertas <- c(alertas, paste0(nm, ": DATETIME duplicados = ",
                                info$fechas_duplicadas))
  }
}
if (!length(alertas)) alertas <- "Sin discrepancias con los conteos esperados."
writeLines(c(
  "BATADAL | PASO 01 | AUDITORIA DE ENTRADAS",
  paste0("Fecha: ", Sys.time()),
  "Unidad: un dia completo con horas 00:00 a 23:00 por senal.",
  "Se conserva el texto horario original. UTC es solo una convencion de parseo.",
  "No hay entrenamiento, calibracion ni analisis supervisado en este paso.",
  "ATT_FLAG se inspecciona para auditoria, no se usa como predictor.",
  "Las ventanas oficiales de ataque de test aun requieren reconstruccion auditable.",
  "",
  "ALERTAS:", alertas
), file.path(dir_reporte, "01_informe_auditoria.txt"), useBytes = TRUE)

cat("\n=== RESUMEN DE AUDITORIA ===\n")
print(resumen[, c("conjunto", "filas_csv", "senales", "dias_observados",
                  "dias_con_24_horas", "dias_completos_sin_na",
                  "fechas_duplicadas")], row.names = FALSE)
cat("\n=== ALERTAS ===\n")
cat(paste(alertas, collapse = "\n"), "\n")
cat("\nPASO 01 FINALIZADO: Resultados/Tablas/01_*.csv y ",
    "Resultados/Reportes/01_informe_auditoria.txt\n", sep = "")
