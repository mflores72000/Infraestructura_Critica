# =============================================================================
# BATADAL | PASO 02 - MATRICES DIARIAS Y OBJETOS fdata SIN SUAVIZAR
#
# Articulo: Deteccion diaria global de anomalias (255 ajuste / 110 calibracion)
# Requisitos: Pasos 00 y 01 completados; CSV en Datos/Originales/.
#
# PROPOSITO
#   * Cada FILA es un dia individual; cada COLUMNA una hora h00,...,h23.
#   * Reconstruye matrices y objetos fdata CRUDOS, sin suavizado ni PCA.
#   * La clasificacion de senales se aprende SOLO en los 255 dias de ajuste.
#   * No usa ATT_FLAG ni ventanas de ataque para ajuste o para calibracion.
#   * No genera alarmas, scores ni metricas con el conjunto test.
# =============================================================================

options(stringsAsFactors = FALSE)

raiz <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
ruta_cfg <- file.path(raiz, "Configuracion", "00_configuracion.rds")
ruta_part <- file.path(raiz, "Datos", "Procesados",
                         "01_particion_dataset03_255_110.rds")
ruta_auditoria <- file.path(raiz, "Resultados", "Tablas",
                            "01_auditoria_por_dia.csv")
ruta_resumen01 <- file.path(raiz, "Resultados", "Tablas",
                            "01_resumen_archivos.csv")

for (p in c(ruta_cfg, ruta_part, ruta_auditoria, ruta_resumen01)) {
  if (!file.exists(p)) {
    stop("Falta el archivo requerido: ", p,
         "\nEjecuta 00_configuracion.R y 01_auditoria_datos.R antes de continuar.")
  }
}
if (!requireNamespace("fda.usc", quietly = TRUE)) {
  stop("Falta el paquete fda.usc. Instala con install.packages('fda.usc').")
}

cfg <- readRDS(ruta_cfg)
if (!identical(normalizePath(cfg$raiz, winslash = "/", mustWork = TRUE), raiz)) {
  stop("La raiz del proyecto no coincide con la configuracion guardada.")
}
stopifnot(identical(cfg$datos$horas, 0:23),
          cfg$separacion$n_ajuste == 255L,
          cfg$separacion$n_calibracion == 110L)

particion <- readRDS(ruta_part)
if (!all(c("fecha", "indice_dia", "grupo") %in% names(particion))) {
  stop("La particion del Paso 01 no tiene sus columnas esperadas.")
}
particion$fecha <- as.character(particion$fecha)
particion <- particion[order(particion$indice_dia), , drop = FALSE]
if (nrow(particion) != 365L || anyDuplicated(particion$fecha) ||
    !identical(as.integer(particion$indice_dia), 1:365) ||
    !identical(as.character(particion$grupo),
               c(rep("entrenamiento", 255), rep("calibracion", 110)))) {
  stop("La particion 255/110 es inconsistente. Revisa el Paso 01.")
}
fechas_ajuste <- particion$fecha[particion$grupo == "entrenamiento"]
fechas_cal <- particion$fecha[particion$grupo == "calibracion"]

auditoria_dias <- utils::read.csv(ruta_auditoria,
                                  stringsAsFactors = FALSE)
resumen01 <- utils::read.csv(ruta_resumen01, stringsAsFactors = FALSE)

rutas <- c(
  dataset03 = file.path(raiz, "Datos", "Originales",
                        cfg$datos$archivo_dataset03),
  dataset04 = file.path(raiz, "Datos", "Originales",
                        cfg$datos$archivo_dataset04),
  test = file.path(raiz, "Datos", "Originales",
                   cfg$datos$archivo_test)
)
if (!all(file.exists(rutas))) {
  stop("Falta al menos un CSV original en Datos/Originales.")
}

# Evitar que el Paso 02 trabaje con CSV que cambiaron luego de la auditoria.
for (conj in names(rutas)) {
  ref <- resumen01[resumen01$conjunto == conj, , drop = FALSE]
  if (nrow(ref) != 1L) stop("No hay exactamente un registro del Paso 01 para ", conj)
  hash_actual <- unname(tools::md5sum(rutas[[conj]]))
  if (!identical(hash_actual, as.character(ref$md5))) {
    stop("Cambio de CSV detectado desde Paso 01 en ", conj,
         ". Repite la auditoria antes de construir las matrices.")
  }
}

salida_proc <- file.path(raiz, "Datos", "Procesados")
salida_tab <- file.path(raiz, "Resultados", "Tablas")
salida_rep <- file.path(raiz, "Resultados", "Reportes")
for (d in c(salida_proc, salida_tab, salida_rep)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

horas_c <- sprintf("h%02d", 0:23)

# Construye las matrices por senal, con comprobaciones de orden y completitud.
leer_curvas <- function(conjunto, ruta) {
  x <- utils::read.csv(ruta, header = TRUE, sep = ",", quote = '"',
                       check.names = FALSE, stringsAsFactors = FALSE,
                       na.strings = c("", "NA", "NaN", "NULL"),
                       fileEncoding = "UTF-8-BOM")
  names(x) <- trimws(names(x))
  if (anyDuplicated(names(x)) || !("DATETIME" %in% names(x))) {
    stop(conjunto, ": encabezados duplicados o DATETIME ausente.")
  }
  senales <- setdiff(names(x), c("DATETIME", "ATT_FLAG"))
  if (length(senales) != cfg$datos$senales_esperadas) {
    stop(conjunto, ": numero de senales diferente del esperado.")
  }

  texto <- trimws(as.character(x$DATETIME))
  # Formato estrictamente horario: no redondear/minimizar ni desplazar husos.
  if (any(!grepl("^[0-9]{2}/[0-9]{2}/[0-9]{2} [0-9]{2}$", texto))) {
    stop(conjunto, ": hay DATETIME fuera del formato dd/mm/aa HH.")
  }
  fecha_hora <- as.POSIXct(texto, format = cfg$datos$formato_fecha, tz = "UTC")
  if (anyNA(fecha_hora) || anyDuplicated(texto)) {
    stop(conjunto, ": hora ilegible o fecha-hora duplicada.")
  }
  dia <- format(fecha_hora, "%Y-%m-%d", tz = "UTC")
  hora <- as.integer(format(fecha_hora, "%H", tz = "UTC"))

  aud <- auditoria_dias[auditoria_dias$conjunto == conjunto, , drop = FALSE]
  if (!nrow(aud)) stop("Sin auditoria por dia para ", conjunto)
  fechas_validas <- as.character(aud$fecha[aud$util_sin_faltantes])
  fechas_validas <- sort(fechas_validas)
  n_esperado <- unname(cfg$datos$dias_completos_esperados[[conjunto]])
  if (length(fechas_validas) != n_esperado) {
    stop(conjunto, ": dias validos = ", length(fechas_validas),
         "; esperado = ", n_esperado)
  }

  seleccion <- which(dia %in% fechas_validas)
  seleccion <- seleccion[order(dia[seleccion], hora[seleccion])]
  if (length(seleccion) != length(fechas_validas) * 24L) {
    stop(conjunto, ": numero de filas no equivale a dias * 24.")
  }
  dia_ord <- dia[seleccion]
  hora_ord <- hora[seleccion]
  for (i in seq_along(fechas_validas)) {
    indice <- ((i - 1L) * 24L + 1L):(i * 24L)
    if (!all(dia_ord[indice] == fechas_validas[i]) ||
        !identical(hora_ord[indice], 0:23)) {
      stop(conjunto, ": desorden o repeticion de horas en ", fechas_validas[i])
    }
  }

  matrices <- setNames(vector("list", length(senales)), senales)
  for (nm in senales) {
    v <- suppressWarnings(as.numeric(trimws(as.character(x[[nm]]))))
    if (anyNA(v[seleccion]) || any(!is.finite(v[seleccion]))) {
      stop(conjunto, ": observaciones no numericas/no finitas en ", nm)
    }
    matrices[[nm]] <- matrix(v[seleccion],
                            nrow = length(fechas_validas), ncol = 24L,
                            byrow = TRUE,
                            dimnames = list(fechas_validas, horas_c))
  }

  descartados <- data.frame(
    conjunto = conjunto,
    fecha = as.character(aud$fecha[!aud$util_sin_faltantes]),
    registros = as.integer(aud$registros[!aud$util_sin_faltantes]),
    motivo = "Dia incompleto o con valores faltantes (segun Paso 01)",
    stringsAsFactors = FALSE
  )
  list(matrices = matrices, fechas = fechas_validas,
       variables = senales, descartados = descartados)
}

cat("\n=== BATADAL | PASO 02: MATRICES DIA x 24 ===\n")
cat("Raiz del proyecto: ", raiz, "\n", sep = "")

d03 <- leer_curvas("dataset03", rutas[["dataset03"]])
d04 <- leer_curvas("dataset04", rutas[["dataset04"]])
tst <- leer_curvas("test", rutas[["test"]])

# La lista de senales debe coincidir exactamente, incluido su orden.
if (!identical(d03$variables, d04$variables) ||
    !identical(d03$variables, tst$variables)) {
  stop("Los nombres u orden de las 43 senales cambian entre archivos.")
}
if (!identical(d03$fechas, particion$fecha)) {
  stop("Las fechas de dataset03 no coinciden con la particion del Paso 01.")
}

# Construir CUATRO listas de matrices: dos particiones de dataset03 y dos
# conjuntos posteriores. Los objetos son CRUDOS: todavia NO hay suavizado.
crear_subconjunto <- function(matrices, filas) {
  lapply(matrices, function(M) M[filas, , drop = FALSE])
}
matrices <- list(
  entrenamiento = crear_subconjunto(d03$matrices, fechas_ajuste),
  calibracion = crear_subconjunto(d03$matrices, fechas_cal),
  dataset04 = d04$matrices,
  test = tst$matrices
)
fechas <- list(entrenamiento = fechas_ajuste, calibracion = fechas_cal,
               dataset04 = d04$fechas, test = tst$fechas)

# Las clases de variables se determinan SOLO con entrenamiento (255 dias).
clasificar_variable <- function(nm) {
  valores <- as.vector(matrices$entrenamiento[[nm]])
  distintos <- unique(valores)
  clase <- if (length(distintos) == 1L) {
    "constante_entrenamiento"
  } else if (all(distintos %in% c(0, 1))) {
    "binaria_variable_entrenamiento"
  } else {
    "continua_variable_entrenamiento"
  }
  data.frame(variable = nm, clase_entrenamiento = clase,
             valores_distintos_entrenamiento = length(distintos),
             minimo_entrenamiento = min(valores),
             maximo_entrenamiento = max(valores),
             desviacion_entrenamiento = stats::sd(valores),
             stringsAsFactors = FALSE)
}
resumen_senales <- do.call(rbind,
                           lapply(d03$variables, clasificar_variable))
rownames(resumen_senales) <- NULL

# 43 objetos fdata por grupo. No se hace PCA, GCV, ni transformacion de bases.
# mdata conserva FILAS = dias y COLUMNAS = horas; no se transpone.
objetos_fdata <- lapply(matrices, function(lista_grupo) {
  lapply(lista_grupo, function(M) {
    fd <- fda.usc::fdata(mdata = M, argvals = 0:23,
                         rangeval = c(0, 23))
    if (!identical(dim(fd$data), dim(M))) {
      stop("fdata invirtio las dimensiones de una matriz; revisar.")
    }
    fd
  })
})

# Verificacion directa de dimensiones en TODAS las 43 senales y 4 grupos.
control_dimensiones <- do.call(rbind, lapply(names(matrices), function(grupo) {
  do.call(rbind, lapply(names(matrices[[grupo]]), function(nm) {
    M <- matrices[[grupo]][[nm]]
    fd <- objetos_fdata[[grupo]][[nm]]
    stopifnot(ncol(M) == 24L,
              identical(rownames(M), fechas[[grupo]]),
              identical(colnames(M), horas_c),
              identical(dim(fd$data), dim(M)))
    data.frame(grupo = grupo, variable = nm,
               dias = nrow(M), horas = ncol(M),
               filas_fdata = nrow(fd$data),
               columnas_fdata = ncol(fd$data),
               stringsAsFactors = FALSE)
  }))
}))
rownames(control_dimensiones) <- NULL

# Guardar por separado, para no cargar test al desarrollar bases/MFPCA.
# El futuro codigo de entrenamiento SOLO debe abrir entrenamiento y,
# cuando corresponda, calibracion; test se reserva para evaluacion.
for (grupo in names(matrices)) {
  saveRDS(matrices[[grupo]],
          file.path(salida_proc, paste0("02_matrices_", grupo, ".rds")),
          compress = "xz")
  saveRDS(objetos_fdata[[grupo]],
          file.path(salida_proc, paste0("02_fdata_crudos_", grupo, ".rds")),
          compress = "xz")
}
saveRDS(list(fechas = fechas, variables = d03$variables,
             clase_senal = resumen_senales,
             horas = 0:23,
             protocolo = "filas=dias; columnas=horas; sin etiquetas predictors"),
        file.path(salida_proc, "02_metadatos_matrices.rds"))
utils::write.csv(resumen_senales,
                 file.path(salida_tab, "02_tipos_senales_entrenamiento.csv"),
                 row.names = FALSE)
utils::write.csv(control_dimensiones,
                 file.path(salida_tab, "02_control_dimensiones.csv"),
                 row.names = FALSE)
utils::write.csv(do.call(rbind, lapply(names(fechas), function(nm) {
  data.frame(grupo = nm, fecha = fechas[[nm]])
})), file.path(salida_tab, "02_fechas_por_grupo.csv"), row.names = FALSE)
utils::write.csv(do.call(rbind,
                          list(d03$descartados, d04$descartados,
                               tst$descartados)),
                 file.path(salida_tab, "02_dias_descartados.csv"),
                 row.names = FALSE)

conteos_tipos <- table(resumen_senales$clase_entrenamiento)
lineas_reporte <- c(
  "BATADAL | PASO 02: MATRICES Y OBJETOS fdata CRUDOS",
  paste0("Fecha: ", Sys.time()),
  "Filas = individuos/dias; columnas = h00,...,h23 por senal.",
  "Los tipos se clasifican exclusivamente con los 255 dias de entrenamiento.",
  "No hay suavizado, MFPCA, scores, umbrales ni evaluacion de test.",
  "ATT_FLAG no se almacena dentro de las matrices funcionales.",
  "",
  "DIMENSIONES:",
  paste(vapply(names(matrices), function(grupo) {
    paste0(grupo, ": ", nrow(matrices[[grupo]][[1]]), " x 24 x ",
           length(matrices[[grupo]]), " senales")
  }, character(1)), collapse = "\n"),
  "",
  "TIPOS SEGUN ENTRENAMIENTO:",
  paste(names(conteos_tipos), as.integer(conteos_tipos), sep = " = ",
        collapse = "\n")
)
writeLines(lineas_reporte,
           file.path(salida_rep, "02_informe_matrices_fdata.txt"),
           useBytes = TRUE)

cat("\n=== CONTROL DE DIMENSIONES ===\n")
print(data.frame(
  grupo = names(matrices),
  dias = vapply(matrices, function(g) nrow(g[[1]]), integer(1)),
  horas = 24L,
  senales = vapply(matrices, length, integer(1))
), row.names = FALSE)
cat("\n=== TIPOS DE SENALES (SOLO 255 DIAS DE ENTRENAMIENTO) ===\n")
print(conteos_tipos)
cat("\n=== EJEMPLO: L_T1, PRIMER DIA DE ENTRENAMIENTO ===\n")
print(matrices$entrenamiento$L_T1[1, 1:6, drop = FALSE])
cat("\nArchivos guardados en Datos/Procesados/02_*.rds,",
    " Resultados/Tablas/02_*.csv.\n")
cat("PASO 02 FINALIZADO. Siguiente: representacion funcional y seleccion de bases.\n")
