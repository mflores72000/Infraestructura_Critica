# =============================================================================
# BATADAL | PASO 11A - DIAGNOSTICO DE RESOLUCION DE PCA CONVENCIONAL
# Version 2026-11-10
# Continuidad: ejecuta DESPUES del Paso 11. NO modifica modelos ni umbrales.
# Proposito: identificar por que PCA-SPE alerta en todos los dias de test.
# NOTA: investigacion posterior a la consulta de test; ANALISIS EXPLORATORIO.
# =============================================================================
options(stringsAsFactors = FALSE)
raiz <- normalizePath(getwd(), winslash = '/', mustWork = TRUE)
proc <- file.path(raiz, 'Datos', 'Procesados')
mod <- file.path(raiz, 'Modelos')
tab <- file.path(raiz, 'Resultados', 'Tablas')
rep_dir <- file.path(raiz, 'Resultados', 'Reportes')
for (d in c(tab, rep_dir)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
rutas <- c(
  modelo11 = file.path(mod, '11_modelo_PCA_convencional.rds'),
  reglas11 = file.path(mod, '11_reglas_PCA_convencional.rds'),
  cal_matrices = file.path(proc, '02_matrices_calibracion.rds'),
  test_matrices = file.path(proc, '02_matrices_test.rds'),
  cal_scores = file.path(proc, '11_scores_PCA_calibracion.rds'),
  test_scores = file.path(proc, '11_scores_PCA_test.rds'),
  etiquetas = file.path(proc, '09_etiquetas_diarias_test.rds'),
  train_csv = file.path(raiz, 'Datos', 'Originales', 'BATADAL_training_dataset03.csv'),
  test_csv = file.path(raiz, 'Datos', 'Originales', 'BATADAL_test_dataset.csv')
)
if (any(!file.exists(rutas))) {
  stop('Faltan archivos anteriores:\n', paste(rutas[!file.exists(rutas)], collapse = '\n'))
}
md5 <- function(p) unname(as.character(tools::md5sum(p)))
huellas_antes <- vapply(rutas, md5, character(1))
m <- readRDS(rutas[['modelo11']])
r <- readRDS(rutas[['reglas11']])
cal_guardado <- readRDS(rutas[['cal_scores']])
test_guardado <- readRDS(rutas[['test_scores']])
y <- readRDS(rutas[['etiquetas']])
if (m$K != 25L || length(m$caracteristicas_activas) != 121L ||
    !identical(rownames(m$cargas), as.character(m$caracteristicas_activas)) ||
    !identical(md5(rutas[['modelo11']]), as.character(r$md5_modelo11)) ||
    nrow(cal_guardado) != 110L || nrow(test_guardado) != 87L ||
    !identical(as.character(test_guardado$fecha), as.character(y$fecha)) ||
    sum(as.integer(y$ATT_FLAG_dia)) != 24L) {
  stop('Continuidad de la PCA convencional incorrecta. No se recalcula.')
}

# Replicar EXACTAMENTE las caracteristicas del Paso 11, sin modificar el ajuste.
extraer_caracteristicas <- function(lista, grupo) {
  datos <- list()
  for (v in m$orden_senales) {
    X <- lista[[v]]
    if (!is.matrix(X) || !is.numeric(X) || ncol(X) != 24L || anyNA(X)) {
      stop('Matriz cruda invalida: ', grupo, ' / ', v)
    }
    if (v %in% m$variables_continuas) {
      media <- rowMeans(X)
      datos[[paste0(v, '__media')]] <- media
      datos[[paste0(v, '__desviacion')]] <- sqrt(rowSums((X - media)^2) / 23)
      datos[[paste0(v, '__minimo')]] <- apply(X, 1L, min)
      datos[[paste0(v, '__maximo')]] <- apply(X, 1L, max)
    } else if (v %in% m$variables_binarias) {
      datos[[paste0(v, '__proporcion_1')]] <- rowMeans(X)
      datos[[paste0(v, '__transiciones')]] <- rowSums(
        X[, 2:24, drop = FALSE] != X[, 1:23, drop = FALSE])
    } else {
      stop('Variable sin clasificacion en el modelo: ', v)
    }
  }
  F <- do.call(cbind, datos)
  if (!identical(colnames(F), as.character(m$nombres_caracteristicas_128))) {
    stop('Orden de caracteristicas distinto al Paso 11.')
  }
  F
}

descomponer <- function(F, scores, grupo) {
  Z <- sweep(sweep(F[, m$caracteristicas_activas, drop = FALSE],
                   2L, m$medias_caracteristicas, '-'),
             2L, m$desv_caracteristicas, '/')
  E <- Z - (Z %*% m$cargas) %*% t(m$cargas)
  contrib <- E^2
  spe <- rowSums(contrib)
  if (length(spe) != nrow(scores) ||
      max(abs(spe - scores$SPE)) > 1e-8) {
    stop('SPE NO coincide con el Paso 11 en ', grupo)
  }
  list(contribuciones = contrib, SPE = spe, F = F, Z = Z)
}
cal <- descomponer(
  extraer_caracteristicas(readRDS(rutas[['cal_matrices']]), 'calibracion'),
  cal_guardado, 'calibracion')
test <- descomponer(
  extraer_caracteristicas(readRDS(rutas[['test_matrices']]), 'test'),
  test_guardado, 'test')
negativos <- as.integer(y$ATT_FLAG_dia) == 0L
positivos <- !negativos
limite <- as.numeric(r$umbrales[['SPE']])
if (length(limite) != 1L || !is.finite(limite)) stop('Umbral SPE invalido.')

# Contribucion residual media por caracteristica en cada grupo.
caracteristicas <- colnames(test$contribuciones)
contribuciones <- data.frame(
  caracteristica = caracteristicas,
  promedio_calibracion = colMeans(cal$contribuciones),
  promedio_test_negativo = colMeans(test$contribuciones[negativos, , drop = FALSE]),
  promedio_test_positivo = colMeans(test$contribuciones[positivos, , drop = FALSE]),
  diferencia_negativo_vs_calibracion =
    colMeans(test$contribuciones[negativos, , drop = FALSE]) -
    colMeans(cal$contribuciones),
  row.names = NULL
)
contribuciones <- contribuciones[
  order(-contribuciones$promedio_test_negativo), , drop = FALSE]

# Confirmar resolucion textual del CSV. Se lee como TEXTO para preservar decimales.
leer_decimal <- function(ruta, columna) {
  x <- utils::read.csv(ruta, header = TRUE, check.names = FALSE,
                       colClasses = 'character', stringsAsFactors = FALSE,
                       fileEncoding = 'UTF-8-BOM')
  if (!columna %in% names(x)) stop('La columna ', columna, ' no existe.')
  z <- trimws(x[[columna]])
  digitos <- vapply(strsplit(z, '.', fixed = TRUE),
                    function(a) if (length(a) > 1L) nchar(a[[2L]]) else 0L,
                    integer(1))
  data.frame(decimales = as.integer(names(table(digitos))),
             cantidad = as.integer(table(digitos)), row.names = NULL)
}
dec_train <- leer_decimal(rutas[['train_csv']], 'P_J280')
dec_test <- leer_decimal(rutas[['test_csv']], 'P_J280')
dec_train$conjunto <- 'dataset03'
dec_test$conjunto <- 'test'
precision_csv <- rbind(dec_train, dec_test)
precision_csv <- precision_csv[, c('conjunto', 'decimales', 'cantidad')]

col_critica <- 'P_J280__minimo'
if (!col_critica %in% caracteristicas) stop('Falta P_J280__minimo.')
min_cal <- cal$F[, col_critica]
min_test <- test$F[, col_critica]
resumen <- data.frame(
  grupo = c('calibracion', 'test_sin_ataque', 'test_con_ataque'),
  dias = c(nrow(cal$F), sum(negativos), sum(positivos)),
  SPE_minimo = c(min(cal$SPE), min(test$SPE[negativos]), min(test$SPE[positivos])),
  SPE_mediana = c(median(cal$SPE), median(test$SPE[negativos]),
                  median(test$SPE[positivos])),
  SPE_maximo = c(max(cal$SPE), max(test$SPE[negativos]), max(test$SPE[positivos])),
  alarma_SPE = c(sum(cal$SPE > limite), sum(test$SPE[negativos] > limite),
                 sum(test$SPE[positivos] > limite)),
  umbral_SPE = limite
)
critica <- data.frame(
  caracteristica = col_critica,
  media_entrenamiento = unname(m$medias_caracteristicas[[col_critica]]),
  desviacion_entrenamiento = unname(m$desv_caracteristicas[[col_critica]]),
  mediana_calibracion = median(min_cal),
  mediana_test_sin_ataque = median(min_test[negativos]),
  contribucion_SPE_media_calibracion =
    mean(cal$contribuciones[, col_critica]),
  contribucion_SPE_media_test_sin_ataque =
    mean(test$contribuciones[negativos, col_critica])
)

utils::write.csv(resumen, file.path(tab, '11A_resumen_SPE_por_grupo.csv'),
                 row.names = FALSE)
utils::write.csv(contribuciones,
                 file.path(tab, '11A_contribuciones_residuales.csv'),
                 row.names = FALSE)
utils::write.csv(precision_csv,
                 file.path(tab, '11A_precision_decimal_P_J280.csv'),
                 row.names = FALSE)
utils::write.csv(critica,
                 file.path(tab, '11A_diagnostico_P_J280_minimo.csv'),
                 row.names = FALSE)

reporte <- c(
  'BATADAL - PASO 11A - DIAGNOSTICO POST-TEST, EXPLORATORIO',
  paste('Fecha:', Sys.time()),
  'No se reentrena la PCA ni se alteran reglas o archivos anteriores.',
  'Los calculos de SPE reproducen exactamente el Paso 11.',
  'La etiqueta test solo define grupos descriptivos tras el ajuste.',
  'La diferencia de resolucion decimal es una explicacion plausible, no una prueba causal unica.',
  paste('Umbral SPE fijo:', signif(limite, 8)),
  '', 'SPE POR GRUPO:', capture.output(print(resumen, row.names = FALSE)),
  '', 'PRECISION DEL CSV P_J280:',
  capture.output(print(precision_csv, row.names = FALSE)),
  '', 'P_J280 MINIMO:', capture.output(print(critica, row.names = FALSE)),
  '', 'PRINCIPALES CONTRIBUCIONES DE DIAS NEGATIVOS:',
  capture.output(print(utils::head(contribuciones, 10L), row.names = FALSE)),
  '', 'SIGUIENTE ETAPA: variantes de sensibilidad preespecificadas y documentadas.',
  'No reemplazar los resultados originales del Paso 11 con variantes post-test.'
)
writeLines(reporte, file.path(rep_dir, '11A_informe_diagnostico.txt'),
           useBytes = TRUE)

huellas_despues <- vapply(rutas, md5, character(1))
if (!identical(huellas_antes, huellas_despues)) {
  stop('Se modifico un archivo de entrada durante el diagnostico.')
}
cat('\n=== CONTINUIDAD PASO 11 -> 11A ===\n')
cat('SPE de calibracion y test reproducidos con error maximo <= 1e-8.\n')
cat('Huellas de entradas originales sin cambios: TRUE\n')
cat('\n=== RESUMEN SPE POR GRUPO ===\n')
print(resumen, row.names = FALSE, digits = 6)
cat('\n=== PRECISION DECIMAL ORIGINAL DE P_J280 ===\n')
print(precision_csv, row.names = FALSE)
cat('\n=== CONTRIBUCION DE P_J280__minimo ===\n')
print(critica, row.names = FALSE, digits = 7)
cat('\n=== MAYORES CONTRIBUCIONES TEST SIN ATAQUE ===\n')
print(utils::head(contribuciones, 8L), row.names = FALSE, digits = 6)
cat('\nPASO 11A FINALIZADO: diagnostico EXPLORATORIO, sin reajuste.\n')
