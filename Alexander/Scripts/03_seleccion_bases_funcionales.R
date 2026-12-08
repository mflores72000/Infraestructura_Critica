# =============================================================================
# BATADAL | PASO 03 - SELECCION DE BASES Y RECONSTRUCCION FUNCIONAL
# Versión: 2026-11-09 | Unidad: 1 dia x 24 horas por senal
#
# PREVIOS: 00_configuracion.R -> 00A_preparar_archivos.R ->
#          01_auditoria_datos.R -> 02_matrices_diarias_fdata.R
#
# Exclusivamente: 255 dias de ENTRENAMIENTO de dataset03.
# PROHIBIDO aqui: leer calibracion, dataset04, test o sus etiquetas.
#
# PRODUCTOS: eleccion de B-splines/Fourier por GCV y RMSE; reglas de
# periodicidad, reconstrucciones de entrenamiento, modelos congelados,
# tablas por senal, comprobaciones y graficos.
#
# Este paso no ajusta MFPCA, no fija umbrales y no calcula alarmas.
# =============================================================================
options(stringsAsFactors = FALSE)

raiz <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
ruta_cfg <- file.path(raiz, "Configuracion", "00_configuracion.rds")
ruta_meta <- file.path(raiz, "Datos", "Procesados", "02_metadatos_matrices.rds")
ruta_M <- file.path(raiz, "Datos", "Procesados", "02_matrices_entrenamiento.rds")
ruta_fdata <- file.path(raiz, "Datos", "Procesados", "02_fdata_crudos_entrenamiento.rds")
ruta_tipos <- file.path(raiz, "Resultados", "Tablas", "02_tipos_senales_entrenamiento.csv")
requeridos <- c(ruta_cfg, ruta_meta, ruta_M, ruta_fdata, ruta_tipos)
if (!all(file.exists(requeridos))) {
  stop("Faltan archivos de los pasos 00/02: \n",
       paste(requeridos[!file.exists(requeridos)], collapse = "\n"),
       "\nCompleta el Paso 02 antes de ejecutar el Paso 03.")
}
if (!requireNamespace("fda", quietly = TRUE) ||
    !requireNamespace("fda.usc", quietly = TRUE)) {
  stop("Se requieren los paquetes 'fda' y 'fda.usc'. Instala desde CRAN.")
}

cfg <- readRDS(ruta_cfg)
meta <- readRDS(ruta_meta)
M_ajuste <- readRDS(ruta_M)
fd_crudos <- readRDS(ruta_fdata)
tipos <- utils::read.csv(ruta_tipos, stringsAsFactors = FALSE)
if (!identical(normalizePath(cfg$raiz, winslash = "/", mustWork = TRUE), raiz)) {
  stop("La raiz no coincide con la configuracion del Paso 00.")
}
if (!identical(cfg$datos$horas, 0:23) ||
    cfg$separacion$n_ajuste != 255L ||
    cfg$separacion$n_calibracion != 110L) {
  stop("Inconsistencia en el protocolo 255/110 o las horas 0:23.")
}
if (!identical(names(M_ajuste), as.character(meta$variables)) ||
    !identical(names(fd_crudos), names(M_ajuste)) ||
    length(M_ajuste) != 43L || nrow(tipos) != 43L ||
    !identical(as.character(tipos$variable), names(M_ajuste))) {
  stop("Orden/nombre de las 43 senales inconsistente con el Paso 02.")
}
fechas_ajuste <- as.character(meta$fechas$entrenamiento)
if (length(fechas_ajuste) != 255L || anyDuplicated(fechas_ajuste)) {
  stop("Fechas de entrenamiento invalidas en metadatos del Paso 02.")
}
for (nm in names(M_ajuste)) {
  M <- M_ajuste[[nm]]
  if (!is.matrix(M) || !identical(dim(M), c(255L, 24L)) ||
      !identical(rownames(M), fechas_ajuste) ||
      !identical(colnames(M), sprintf("h%02d", 0:23)) ||
      any(!is.finite(M)) || !identical(dim(fd_crudos[[nm]]$data), dim(M))) {
    stop("Matriz/fdata de entrenamiento no valida para: ", nm)
  }
}
cuenta <- table(tipos$clase_entrenamiento)
esperado <- c(binaria_variable_entrenamiento = 8L,
              constante_entrenamiento = 7L,
              continua_variable_entrenamiento = 28L)
if (!identical(as.integer(cuenta[names(esperado)]), unname(esperado))) {
  stop("Cambió la clasificacion del Paso 02: revisa antes de continuar.")
}

salida_proc <- file.path(raiz, "Datos", "Procesados")
salida_tab <- file.path(raiz, "Resultados", "Tablas")
salida_graf <- file.path(raiz, "Resultados", "Graficos")
salida_rep <- file.path(raiz, "Resultados", "Reportes")
for (d in c(salida_proc, salida_tab, salida_graf, salida_rep)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# -----------------------------------------------------------------------------
# 03.1. Diagnostico de continuidad 23:00 -> 00:00 entre dias consecutivos.
# No se usa la etiqueta de ataque ni se asume que toda senal es periodica.
# -----------------------------------------------------------------------------
medir_periodicidad <- function(M, razon_max) {
  f <- as.Date(rownames(M))
  consecutivos <- which(as.integer(diff(f)) == 1L)
  if (!length(consecutivos)) {
    return(list(razon = NA_real_, admisible = FALSE,
                salto_23_00 = NA_real_, cambio_intra = NA_real_,
                pares_consecutivos = 0L))
  }
  saltos <- abs(M[consecutivos + 1L, 1L] - M[consecutivos, 24L])
  cambios <- abs(M[, 2:24, drop = FALSE] - M[, 1:23, drop = FALSE])
  med_saltos <- stats::median(saltos)
  med_intra <- stats::median(as.vector(cambios))
  # Un pequeno piso ligado a la variabilidad evita division por cero.
  piso <- max(1e-9, 0.1 * stats::IQR(as.vector(M)),
              0.1 * mean(as.vector(cambios)))
  razon <- med_saltos / max(med_intra, piso)
  list(razon = razon, admisible = is.finite(razon) && razon <= razon_max,
       salto_23_00 = med_saltos, cambio_intra = med_intra,
       pares_consecutivos = length(consecutivos))
}

# -----------------------------------------------------------------------------
# 03.2. Ajuste lineal de curvas: base B-spline con penalizacion D^2
# y Fourier sin penalizacion adicional, con numero de armonicos limitado.
# GCV = MSE / (1 - df_efectivos / 24)^2, calculado solo sobre entrenamiento.
# -----------------------------------------------------------------------------
ajustar_candidato <- function(M, familia, nbase, lambda) {
  if (identical(familia, "Bspline")) {
    base <- fda::create.bspline.basis(rangeval = c(0, 24),
                                      nbasis = nbase, norder = 4)
    R <- fda::eval.penalty(base, Lfdobj = 2)
  } else if (identical(familia, "Fourier")) {
    base <- fda::create.fourier.basis(rangeval = c(0, 24),
                                      nbasis = nbase, period = 24)
    R <- matrix(0, nbase, nbase)
  } else stop("Familia de base no reconocida.")

  B <- as.matrix(fda::eval.basis(0:23, base))
  if (!identical(dim(B), c(24L, as.integer(nbase)))) {
    stop("Base de dimension inesperada para ", familia, " nbase=", nbase)
  }
  A <- crossprod(B) + lambda * R
  # H transforma una curva de longitud 24 en coeficientes de la base.
  H <- solve(A, t(B))       # nbase x 24
  S <- B %*% H             # 24 x 24, operador suavizador
  df <- sum(diag(S))
  if (!is.finite(df) || df <= 0 || df >= 23.9) {
    stop("Grados de libertad invalidos: ", df)
  }
  reconstruidas <- M %*% t(S)  # 255 dias x 24 horas
  residuos <- M - reconstruidas
  mse <- mean(residuos^2)
  rmse <- sqrt(mse)
  escala <- stats::sd(as.vector(M))
  nrmse <- if (is.finite(escala) && escala > 0) rmse / escala else NA_real_
  gcv <- mse / (1 - df / 24)^2
  list(familia = familia, nbase = as.integer(nbase), lambda = lambda,
       base = base, B = B, H = H, S = S,
       df = df, gcv = gcv, rmse = rmse, nrmse = nrmse,
       reconstruidas = reconstruidas,
       coefs = M %*% t(H))
}

# Evitar que un candidato degenerado interrumpa los demas.
probar_candidato <- function(M, familia, nbase, lambda) {
  tryCatch(ajustar_candidato(M, familia, nbase, lambda),
           error = function(e) {
             warning("Se omite ", familia, " K=", nbase,
                     " lambda=", lambda, ": ", conditionMessage(e),
                     call. = FALSE)
             NULL
           })
}

# Regla predefinida: minimo GCV; entre alternativas a <=1% del minimo,
# elegir menos grados de libertad y, si persiste empate, menor numero de bases.
elegir_mejor <- function(tabla, tolerancia) {
  if (!nrow(tabla) || !any(is.finite(tabla$gcv))) {
    stop("No hay candidatos validos para una de las senales.")
  }
  mg <- min(tabla$gcv, na.rm = TRUE)
  cercanos <- tabla[is.finite(tabla$gcv) &
                      tabla$gcv <= mg * (1 + tolerancia) + 1e-15, ,
                    drop = FALSE]
  cercanos <- cercanos[order(cercanos$df_efectivos,
                              cercanos$nbase, cercanos$gcv,
                              cercanos$familia), , drop = FALSE]
  cercanos$id[1L]
}

candidatos_B <- as.integer(cfg$representacion$bspline_nbase)
lambdas_B <- as.numeric(cfg$representacion$bspline_lambda)
candidatos_F <- as.integer(cfg$representacion$fourier_nbase)
razon_max <- as.numeric(cfg$representacion$razon_maxima_periodicidad)
tol <- as.numeric(cfg$representacion$tolerancia_empate_gcv)
if (any(candidatos_B < 4L | candidatos_B > 23L) ||
    any(candidatos_F < 3L | candidatos_F > 23L |
        candidatos_F %% 2L != 1L) ||
    any(!is.finite(lambdas_B) | lambdas_B < 0) ||
    !is.finite(razon_max) || razon_max <= 0 ||
    !is.finite(tol) || tol < 0) {
  stop("Grilla de candidatos no valida en cfg$representacion.")
}

modelos <- list()
representadas <- vector("list", length(M_ajuste))
names(representadas) <- names(M_ajuste)
res_candidatos <- list()
res_eleccion <- list()
res_periodicidad <- list()
res_errores <- list()

cat("\n=== BATADAL | PASO 03: SELECCION DE BASES ===\n")
cat("Origen EXCLUSIVO: 02_matrices_entrenamiento.rds (255 dias)\n")
cat("Cuadricula: 24 horas; 28 continuas, 8 binarias, 7 constantes.\n")

for (nm in names(M_ajuste)) {
  M <- M_ajuste[[nm]]
  clase <- tipos$clase_entrenamiento[match(nm, tipos$variable)]
  if (clase == "constante_entrenamiento") {
    representadas[[nm]] <- M
    res_eleccion[[nm]] <- data.frame(
      variable = nm, clase = clase, familia = "Constante_excluida_MFPCA",
      nbase = NA_integer_, lambda = NA_real_, df_efectivos = NA_real_,
      GCV = NA_real_, RMSE = NA_real_, NRMSE = NA_real_,
      razon_periodicidad = NA_real_, fourier_admisible = FALSE)
    cat(sprintf("[CONSTANTE] %s: fuera de MFPCA y sin cuarta alarma\n", nm))
    next
  }
  if (clase == "binaria_variable_entrenamiento") {
    representadas[[nm]] <- M  # sin interpolacion, preservando estados 0/1
    res_eleccion[[nm]] <- data.frame(
      variable = nm, clase = clase, familia = "Escalonada_0_1",
      nbase = NA_integer_, lambda = NA_real_, df_efectivos = NA_real_,
      GCV = NA_real_, RMSE = 0, NRMSE = 0,
      razon_periodicidad = NA_real_, fourier_admisible = FALSE)
    cat(sprintf("[BINARIA] %s: valores 0/1 sin suavizar\n", nm))
    next
  }
  if (clase != "continua_variable_entrenamiento") {
    stop("Tipo desconocido para: ", nm)
  }

  diag_per <- medir_periodicidad(M, razon_max)
  res_periodicidad[[nm]] <- data.frame(
    variable = nm, razon_salto_23_00 = diag_per$razon,
    mediana_salto_23_00 = diag_per$salto_23_00,
    mediana_cambio_intra = diag_per$cambio_intra,
    pares_consecutivos = diag_per$pares_consecutivos,
    Fourier_admisible = diag_per$admisible)
  ajustes <- list()
  tabla <- list()
  id <- 0L
  agregar <- function(obj, familia, nbase, lambda) {
    if (is.null(obj)) return(invisible(NULL))
    id <<- id + 1L
    ajustes[[as.character(id)]] <<- obj
    tabla[[as.character(id)]] <<- data.frame(
      variable = nm, id = id, familia = familia,
      nbase = as.integer(nbase), lambda = lambda,
      df_efectivos = obj$df, gcv = obj$gcv,
      rmse = obj$rmse, nrmse = obj$nrmse,
      fourier_admisible = diag_per$admisible,
      stringsAsFactors = FALSE)
    invisible(NULL)
  }
  for (nb in candidatos_B) {
    for (lam in lambdas_B) {
      agregar(probar_candidato(M, "Bspline", nb, lam), "Bspline", nb, lam)
    }
  }
  # Fourier se considera SOLO si las transiciones entre dias normales
  # son compatibles con continuidad de un ciclo de 24 horas.
  if (diag_per$admisible) {
    for (nb in candidatos_F) {
      agregar(probar_candidato(M, "Fourier", nb, 0), "Fourier", nb, 0)
    }
  }
  if (!length(tabla)) stop("Ningun candidato valido para ", nm)
  df_tabla <- do.call(rbind, tabla)
  mejor_id <- elegir_mejor(df_tabla, tol)
  ganador <- ajustes[[as.character(mejor_id)]]
  registro_ganador <- df_tabla[df_tabla$id == mejor_id, , drop = FALSE]
  res_candidatos[[nm]] <- df_tabla
  res_eleccion[[nm]] <- data.frame(
    variable = nm, clase = clase, familia = ganador$familia,
    nbase = ganador$nbase, lambda = ganador$lambda,
    df_efectivos = ganador$df, GCV = ganador$gcv,
    RMSE = ganador$rmse, NRMSE = ganador$nrmse,
    razon_periodicidad = diag_per$razon,
    fourier_admisible = diag_per$admisible)
  res_errores[[nm]] <- data.frame(variable = nm,
    familia = ganador$familia, RMSE = ganador$rmse,
    NRMSE = ganador$nrmse, GCV = ganador$gcv)
  representadas[[nm]] <- ganador$reconstruidas
  dimnames(representadas[[nm]]) <- dimnames(M)
  modelos[[nm]] <- list(
    variable = nm, clase = clase,
    familia = ganador$familia,
    nbase = ganador$nbase, lambda = ganador$lambda,
    base = ganador$base, H = ganador$H, S = ganador$S,
    df_efectivos = ganador$df,
    GCV_entrenamiento = ganador$gcv,
    RMSE_entrenamiento = ganador$rmse,
    NRMSE_entrenamiento = ganador$nrmse,
    razon_periodicidad = diag_per$razon,
    coefs_entrenamiento = ganador$coefs
  )
  cat(sprintf("[CONTINUA] %-8s -> %-7s K=%2d lambda=%-8.5g df=%5.2f GCV=%9.5g RMSE=%8.5g\n",
              nm, ganador$familia, ganador$nbase, ganador$lambda,
              ganador$df, ganador$gcv, ganador$rmse))
}

candidatos <- do.call(rbind, res_candidatos)
seleccion <- do.call(rbind, res_eleccion)
rownames(candidatos) <- rownames(seleccion) <- NULL
periodicidad <- do.call(rbind, res_periodicidad)
rownames(periodicidad) <- NULL
errores <- do.call(rbind, res_errores)
rownames(errores) <- NULL

# Evitar incoherencias de orden o de tipo.
seleccion <- seleccion[match(names(M_ajuste), seleccion$variable), , drop = FALSE]
if (nrow(seleccion) != 43L || anyNA(seleccion$variable) ||
    !identical(as.character(seleccion$variable), names(M_ajuste))) {
  stop("La tabla de seleccion no conserva el orden de 43 senales.")
}
stopifnot(length(modelos) == 28L,
          sum(seleccion$familia == "Escalonada_0_1") == 8L,
          sum(seleccion$familia == "Constante_excluida_MFPCA") == 7L)

for (nm in names(M_ajuste)) {
  if (!identical(dim(representadas[[nm]]), c(255L, 24L)) ||
      any(!is.finite(representadas[[nm]]))) {
    stop("Matriz representada incorrecta para ", nm)
  }
}
objetos_rep <- lapply(representadas, function(M) {
  fda.usc::fdata(mdata = M, argvals = 0:23, rangeval = c(0, 23))
})

# Guardar modelos y productos SOLO DE ENTRENAMIENTO. Los modelos seran
# reutilizados sin reajuste sobre calibracion y, mucho despues, test.
registro <- list(
  fuente = "Paso02: matrices_entrenamiento (255 dias)",
  filas = 255L, columnas = 24L,
  variables = names(M_ajuste),
  fechas_entrenamiento = fechas_ajuste,
  md5_paso02_matrices = unname(tools::md5sum(ruta_M)),
  md5_paso02_metadatos = unname(tools::md5sum(ruta_meta)),
  md5_configuracion = unname(tools::md5sum(ruta_cfg)),
  grilla = list(bspline_nbase = candidatos_B,
                bspline_lambda = lambdas_B,
                fourier_nbase = candidatos_F,
                razon_maxima_periodicidad = razon_max,
                tolerancia_empate_gcv = tol),
  formulas = list(
    bspline = "penalizacion de integral segunda derivada",
    fourier = "minimos cuadrados sin penalizacion, periodo 24",
    gcv = "mean((M - Mhat)^2)/(1-tr(S)/24)^2",
    nrmse = "RMSE/sd(observaciones de entrenamiento)")
)
saveRDS(list(modelos = modelos, seleccion = seleccion, registro = registro),
        file.path(salida_proc, "03_modelos_bases_entrenamiento.rds"),
        compress = "xz")
saveRDS(representadas,
        file.path(salida_proc, "03_matrices_representadas_entrenamiento.rds"),
        compress = "xz")
saveRDS(objetos_rep,
        file.path(salida_proc, "03_fdata_representadas_entrenamiento.rds"),
        compress = "xz")
utils::write.csv(candidatos,
  file.path(salida_tab, "03_candidatos_GCV_RMSE.csv"), row.names = FALSE)
utils::write.csv(seleccion,
  file.path(salida_tab, "03_bases_seleccionadas.csv"), row.names = FALSE)
utils::write.csv(periodicidad,
  file.path(salida_tab, "03_periodicidad_entrenamiento.csv"), row.names = FALSE)
utils::write.csv(errores,
  file.path(salida_tab, "03_errores_reconstruccion.csv"), row.names = FALSE)

# Graficos reproducibles de control (training-only).
if ("L_T1" %in% names(M_ajuste)) {
  M <- M_ajuste$L_T1
  R <- representadas$L_T1
  ruta_png <- file.path(salida_graf,
                       "03_L_T1_curva_y_reconstruccion_entrenamiento.png")
  grDevices::png(ruta_png, width = 1200, height = 660, res = 135)
  graphics::par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
  graphics::plot(0:23, M[1L, ], type = "b", pch = 16,
                 xlab = "Hora", ylab = "Nivel L_T1",
                 main = "Primer dia de entrenamiento")
  graphics::lines(0:23, R[1L, ], lwd = 2, col = "blue")
  graphics::legend("topleft", legend = c("Observado", "Reconstruido"),
                   col = c("black", "blue"), lty = 1, bty = "n")
  graphics::plot(0:23, colMeans(M), type = "l", lwd = 2,
                 xlab = "Hora", ylab = "Nivel L_T1",
                 main = "Media de 255 dias normales")
  graphics::lines(0:23, colMeans(R), col = "blue", lwd = 2)
  graphics::legend("topleft", legend = c("Observada", "Reconstruida"),
                   col = c("black", "blue"), lty = 1, bty = "n")
  grDevices::dev.off()
}

grafico_fam <- table(seleccion$familia)
grDevices::png(file.path(salida_graf, "03_familias_seleccionadas.png"),
               width = 1050, height = 600, res = 120)
graphics::barplot(grafico_fam, las = 2,
                  ylab = "Numero de senales",
                  main = "Representaciones: entrenamiento solamente")
grDevices::dev.off()

reporte <- c(
  "BATADAL | PASO 03: SELECCION DE BASES CON SOLO ENTRENAMIENTO",
  paste0("Fecha: ", Sys.time()),
  "Unidad: filas=dias, columnas=24 horas, 255 dias normales.",
  "CONTINUIDAD: contraste 23:00->00:00 de dias consecutivos del entrenamiento.",
  "CRITERIO: GCV ajustado por df efectivo, empate 1% -> modelo parsimonioso.",
  "CONTINUAS: B-splines cubicas penalizadas D2 y Fourier no penalizada si admisible.",
  "BINARIAS: sin suavizado. CONSTANTES: documentadas, excluidas de MFPCA.",
  "NO se usaron calibracion, dataset04, test ni etiquetas de ataques.",
  "RMSE: error de REPRESENTACION de curvas; NO es SPE de MFPCA.",
  "Los 110 dias de calibracion SOLO se usaran en el paso de umbrales.",
  "",
  "CONTEO FINAL POR FAMILIA:",
  paste(names(grafico_fam), as.integer(grafico_fam), sep = " = ",
        collapse = "\n"),
  "",
  "ARCHIVOS: Resultados/Tablas/03_*.csv",
  "MODELOS: Datos/Procesados/03_modelos_bases_entrenamiento.rds",
  "SIGUIENTE: Paso 04, aplicar bases congeladas y preparar datos para MFPCA."
)
writeLines(reporte, file.path(salida_rep, "03_informe_seleccion_bases.txt"),
           useBytes = TRUE)

cat("\n=== RESUMEN: FAMILIAS SELECCIONADAS ===\n")
print(grafico_fam)
cat("\n=== RESULTADOS DE L_T1 (SI ESTA PRESENTE) ===\n")
if ("L_T1" %in% seleccion$variable) {
  print(seleccion[seleccion$variable == "L_T1", , drop = FALSE],
        row.names = FALSE)
}
cat("\n=== CONTROL DE CONTINUIDAD ===\n")
cat("28 modelos de bases seleccionados; 8 binarias sin suavizar; ",
    "7 constantes fuera de MFPCA.\n", sep = "")
cat("Entrada: 02_matrices_entrenamiento.rds; salida: 03_*.rds y 03_*.csv\n")
cat("PASO 03 FINALIZADO. Siguiente: Paso 04, aplicar las bases congeladas.\n")
