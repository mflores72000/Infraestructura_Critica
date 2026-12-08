# =============================================================================
# BATADAL | PASO 08 - CALIBRACION CONGELADA DE UMBRALES DIARIOS
# Continuidad: 00 -> 01 -> 02 -> 03 -> 04 -> 05 -> 06 -> 07 -> 08
# Version: 2026-11-09
# =============================================================================
# OBJETIVO
#   Calibrar T2, SPE, 1-FM media y un score conjunto M con EXCLUSIVAMENTE
#   los 110 dias normales de calibracion. Las escalas robustas de M se estiman
#   SOLO con los 255 dias de entrenamiento, como establece el articulo.
#
# REGLAS
#   - Tres limites individuales al alpha = 0.05 (NO control global de OR).
#   - OR exploratoria de los tres limites individuales.
#   - Bonferroni: OR de tres limites a alpha/3.
#   - Score conjunto M = max_r((score_r-mediana_train_r)/IQR_train_r),
#     con salvaguarda predefinida para IQR nulo, y limite directo alpha=0.05.
#   - Cuantil de orden: k = ceil((n_cal+1)*(1-alpha)); alarma si score > h.
#   - Sin reentrenamiento, sin ATT_FLAG, sin etiquetas, sin metricas de test.
#   - Una alarma por DIA, no por hora.
#   - Las garantias nominales requieren supuestos adicionales; con
#     dependencia temporal NO se garantiza una FPR del 5 %.
# =============================================================================

options(stringsAsFactors = FALSE)

raiz <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
proc <- file.path(raiz, "Datos", "Procesados")
mod <- file.path(raiz, "Modelos")
tab <- file.path(raiz, "Resultados", "Tablas")
graf <- file.path(raiz, "Resultados", "Graficos")
rep <- file.path(raiz, "Resultados", "Reportes")
for (d in c(proc, mod, tab, graf, rep))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)

gr <- c("entrenamiento", "calibracion", "dataset04", "test")
ndias <- c(entrenamiento = 255L, calibracion = 110L,
           dataset04 = 174L, test = 87L)

rutas <- c(
  configuracion = file.path(raiz, "Configuracion", "00_configuracion.rds"),
  metadatos02 = file.path(proc, "02_metadatos_matrices.rds"),
  manifiesto04 = file.path(proc, "04_manifiesto_representaciones.rds"),
  modelo05 = file.path(mod, "05_modelo_MFPCA_global.rds"),
  manifiesto06 = file.path(proc, "06_manifiesto_proyeccion.rds"),
  manifiesto07 = file.path(proc, "07_manifiesto_profundidad_FM.rds"),
  referencia07 = file.path(proc, "07_referencia_FM_7_tanques.rds")
)
rutas04 <- setNames(file.path(proc, paste0("04_matrices_representadas_", gr, ".rds")), gr)
rutas06 <- setNames(file.path(proc, paste0("06_proyeccion_", gr, ".rds")), gr)
rutas07 <- setNames(file.path(proc, paste0("07_profundidad_FM_", gr, ".rds")), gr)

obligatorios <- c(rutas, unname(rutas04), unname(rutas06), unname(rutas07))
if (!all(file.exists(obligatorios))) {
  stop("Faltan salidas de los Pasos 00-07:\n",
       paste(obligatorios[!file.exists(obligatorios)], collapse = "\n"))
}

cfg <- readRDS(rutas[["configuracion"]])
meta <- readRDS(rutas[["metadatos02"]])
man04 <- readRDS(rutas[["manifiesto04"]])
modelo <- readRDS(rutas[["modelo05"]])
man06 <- readRDS(rutas[["manifiesto06"]])
man07 <- readRDS(rutas[["manifiesto07"]])

# 08.1. Comprobacion estricta de la continuidad y de la separacion temporal.
if (!identical(normalizePath(cfg$raiz, winslash = "/", mustWork = TRUE), raiz) ||
    cfg$separacion$n_ajuste != 255L ||
    cfg$separacion$n_calibracion != 110L ||
    !identical(cfg$datos$horas, 0:23) ||
    isTRUE(cfg$separacion$seleccionar_con_test) ||
    isTRUE(cfg$evaluacion$generar_alarmas_horarias) ||
    !identical(cfg$calibracion$bonferroni_num_estadisticos, 3L) ||
    !identical(cfg$anomalia$fm_tanques_agregacion_principal, "media")) {
  stop("La configuracion del Paso 00 no coincide con el protocolo actual.")
}
if (!isTRUE(modelo$transformacion_fija) ||
    isTRUE(modelo$uso_calibracion) || isTRUE(modelo$uso_test) ||
    isTRUE(modelo$uso_etiquetas_ataque) ||
    length(modelo$variables) != 36L ||
    !identical(as.integer(modelo$K), as.integer(man06$K)) ||
    !identical(as.character(modelo$variables), as.character(man06$variables)) ||
    !isTRUE(man06$sin_reajuste) || !isTRUE(man06$sin_etiquetas) ||
    isTRUE(man06$umbrales_calculados) || isTRUE(man06$alarmas_calculadas) ||
    !identical(as.integer(man04$grupos[gr]), as.integer(ndias)) ||
    !identical(as.integer(man07$grupos[gr]), as.integer(ndias)) ||
    !identical(man07$indicador_principal, "score_FM_media") ||
    !isTRUE(man07$sin_reajuste) || !isTRUE(man07$sin_etiquetas) ||
    !isTRUE(man07$sin_umbrales) || !isTRUE(man07$sin_alarmas)) {
  stop("Inconsistencia de modelo/manifiestos: revisar Pasos 04-07.")
}

# Verificar huellas tal como quedaron registradas en el Paso 07.
# 'entradas07' conserva EXACTAMENTE el orden de los campos 'rutas' del Paso 07.
entradas07 <- c(rutas[c("configuracion", "metadatos02", "manifiesto04",
                         "modelo05", "manifiesto06")],
                unname(rutas04), unname(rutas06))
hashes07 <- unname(as.character(tools::md5sum(entradas07)))
if (!identical(hashes07, unname(as.character(man07$entradas_md5))) ||
    !identical(unname(as.character(tools::md5sum(unname(rutas07)))),
               unname(as.character(man07$md5_salidas))) ||
    !identical(unname(as.character(tools::md5sum(rutas[["referencia07"]]))),
               as.character(man07$md5_referencia)) ||
    !identical(unname(as.character(tools::md5sum(rutas[["modelo05"]]))),
               as.character(man06$md5_modelo05))) {
  stop("Una entrada del Paso 07 fue modificada: no calibrar sin auditar cambios.")
}

alpha <- as.numeric(cfg$calibracion$alpha_individual)
if (length(alpha) != 1L || !is.finite(alpha) || alpha <= 0 || alpha >= 1 ||
    !isTRUE(all.equal(alpha, 0.05)))
  stop("El protocolo define alpha individual = 0.05.")
alpha_bonf <- alpha / 3L

# Prueba unitaria independiente de los CSV: 110 observaciones -> k=106 y 110.
indice_orden <- function(n, nivel) {
  if (length(n) != 1L || n < 2L || length(nivel) != 1L ||
      !is.finite(nivel) || nivel <= 0 || nivel >= 1)
    stop("Argumentos incorrectos para estadistico de orden.")
  as.integer(ceiling((n + 1) * (1 - nivel)))
}
if (indice_orden(110L, 0.05) != 106L ||
    indice_orden(110L, 0.05 / 3) != 110L)
  stop("Error en prueba unitaria de estadisticos de orden.")

limite_orden <- function(x, nivel) {
  if (!is.numeric(x) || length(x) < 2L || any(!is.finite(x)))
    stop("Calibracion con puntuaciones invalidas.")
  k <- indice_orden(length(x), nivel)
  # Regla general correcta: si k>n, no hay umbral finito de este orden.
  h <- if (k <= length(x)) sort(unname(x))[k] else Inf
  list(umbral = unname(h), k = k, n = length(x), alpha = nivel)
}

validar_fechas <- function(fechas, g) {
  fechas <- as.character(fechas)
  f <- as.Date(fechas, format = "%Y-%m-%d")
  if (length(fechas) != ndias[[g]] || anyNA(f) ||
      anyDuplicated(fechas) || any(diff(f) <= 0)) {
    stop("Fechas invalidas, repetidas o desordenadas: ", g)
  }
  fechas
}

# Estos archivos SOLO contienen scores calculados en Pasos 06 y 07.
# No se importa ningun CSV original, ATT_FLAG ni ventana oficial de ataques.
leer_scores <- function(g) {
  a <- readRDS(rutas06[[g]])
  b <- readRDS(rutas07[[g]])
  fecha_esperada <- validar_fechas(meta$fechas[[g]], g)
  if (!identical(as.character(a$fechas), fecha_esperada) ||
      !identical(as.character(b$fechas), fecha_esperada) ||
      length(a$T2) != ndias[[g]] || length(a$SPE) != ndias[[g]] ||
      length(b$score_FM_media) != ndias[[g]] ||
      !is.matrix(a$scores) ||
      !identical(dim(a$scores), c(as.integer(ndias[[g]]), as.integer(modelo$K))) ||
      !is.matrix(b$FM_por_tanque) ||
      !identical(dim(b$FM_por_tanque), c(as.integer(ndias[[g]]), 7L)) ||
      !identical(colnames(b$FM_por_tanque), sprintf("L_T%d", 1:7)) ||
      !identical(rownames(b$FM_por_tanque), fecha_esperada) ||
      isTRUE(b$etiquetas_utilizadas) || isTRUE(b$umbrales_calculados) ||
      isTRUE(b$ajuste_referencia)) {
    stop("Estructura o fechas de los Pasos 06-07 incompatibles en ", g)
  }
  x <- data.frame(
    fecha = fecha_esperada,
    T2 = as.numeric(a$T2),
    SPE = as.numeric(a$SPE),
    FM = as.numeric(b$score_FM_media),
    stringsAsFactors = FALSE
  )
  if (any(!is.finite(as.matrix(x[c("T2", "SPE", "FM")]))) ||
      any(x$T2 < 0) || any(x$SPE < 0) ||
      any(x$FM < -1e-8) || any(x$FM > 1 + 1e-8) ||
      max(abs(x$FM - (1 - rowMeans(b$FM_por_tanque)))) > 1e-10) {
    stop("Scores invalidos o discrepancia en la agregacion FM: ", g)
  }
  x
}

cat("\n=== BATADAL | PASO 08: CALIBRACION DE UMBRALES DIARIOS ===\n")
cat("K congelado: ", modelo$K, " | MFPCA: ", length(modelo$variables),
    " senales | FM: 7 tanques\n", sep = "")
cat("Solo entrenamiento (255) para escalas; SOLO calibracion (110) para umbrales.\n")

# 08.2. Leer exclusivamente entrenamiento y calibracion ANTES de congelar reglas.
train <- leer_scores("entrenamiento")
cal <- leer_scores("calibracion")
if (length(intersect(train$fecha, cal$fecha)) ||
    as.Date(tail(train$fecha, 1L)) >= as.Date(cal$fecha[1L]))
  stop("Las particiones 255/110 no son cronologicas o se superponen.")

# Escala robusta de M calculada solo sobre entrenamiento.
# Respaldo fijo: IQR -> MAD normalizada -> desviacion tipica -> 1.
# Este respaldo se documenta, NUNCA se selecciona con test.
ajustar_escala <- function(x) {
  centro <- stats::median(x)
  iqr <- stats::IQR(x, type = 7)
  tol <- sqrt(.Machine$double.eps)
  si <- if (is.finite(iqr) && iqr > tol) "IQR_entrenamiento" else ""
  escala <- iqr
  if (!nzchar(si)) {
    escala <- stats::mad(x, constant = 1.4826)
    if (is.finite(escala) && escala > tol) {
      si <- "MAD_entrenamiento"
    } else {
      escala <- stats::sd(x)
      if (is.finite(escala) && escala > tol) {
        si <- "SD_entrenamiento"
      } else {
        escala <- 1
        si <- "constante_escala_1"
      }
    }
  }
  c(mediana = centro, escala = escala, metodo = si)
}

indices <- c("T2", "SPE", "FM")
escala_ent <- do.call(rbind, lapply(indices, function(v) {
  z <- ajustar_escala(train[[v]])
  data.frame(indicador = v, mediana_entrenamiento = as.numeric(z[["mediana"]]),
             escala_entrenamiento = as.numeric(z[["escala"]]),
             metodo_escala = as.character(z[["metodo"]]),
             stringsAsFactors = FALSE)
}))
rownames(escala_ent) <- NULL
if (any(!is.finite(escala_ent$mediana_entrenamiento)) ||
    any(!is.finite(escala_ent$escala_entrenamiento)) ||
    any(escala_ent$escala_entrenamiento <= 0))
  stop("Escalas de entrenamiento invalidas.")

crear_M <- function(z) {
  est <- sapply(seq_along(indices), function(j) {
    v <- indices[[j]]
    (z[[v]] - escala_ent$mediana_entrenamiento[[j]]) /
      escala_ent$escala_entrenamiento[[j]]
  })
  if (!is.matrix(est) || ncol(est) != 3L || any(!is.finite(est)))
    stop("Score conjunto M invalido.")
  as.numeric(apply(est, 1L, max))
}
train$M <- crear_M(train)
cal$M <- crear_M(cal)

# 08.3. Fijar limites utilizando SOLO los 110 dias de calibracion.
armar_limite <- function(indicador, regla, nivel) {
  u <- limite_orden(cal[[indicador]], nivel)
  data.frame(indicador = indicador, regla = regla,
             alpha_nominal = nivel, n_calibracion = u$n,
             rango_k = u$k, umbral = as.numeric(u$umbral),
             comparador = ">", stringsAsFactors = FALSE)
}
filas <- c(
  lapply(indices, function(v) armar_limite(v, "individual_05", alpha)),
  lapply(indices, function(v) armar_limite(v, "bonferroni_05", alpha_bonf)),
  list(armar_limite("M", "conjunto_05", alpha))
)
umbrales <- do.call(rbind, filas)
rownames(umbrales) <- NULL

buscar_umbral <- function(indicador, regla) {
  x <- umbrales$umbral[umbrales$indicador == indicador &
                         umbrales$regla == regla]
  if (length(x) != 1L) stop("Umbral duplicado o ausente: ", indicador, "/", regla)
  x
}

aplicar <- function(z, nombre) {
  z$grupo <- nombre
  z$alarma_T2_05 <- as.integer(z$T2 > buscar_umbral("T2", "individual_05"))
  z$alarma_SPE_05 <- as.integer(z$SPE > buscar_umbral("SPE", "individual_05"))
  z$alarma_FM_05 <- as.integer(z$FM > buscar_umbral("FM", "individual_05"))
  z$alarma_OR_exploratoria <- as.integer(
    z$alarma_T2_05 + z$alarma_SPE_05 + z$alarma_FM_05 > 0L)
  z$alarma_T2_Bonf <- as.integer(z$T2 > buscar_umbral("T2", "bonferroni_05"))
  z$alarma_SPE_Bonf <- as.integer(z$SPE > buscar_umbral("SPE", "bonferroni_05"))
  z$alarma_FM_Bonf <- as.integer(z$FM > buscar_umbral("FM", "bonferroni_05"))
  z$alarma_Bonferroni <- as.integer(
    z$alarma_T2_Bonf + z$alarma_SPE_Bonf + z$alarma_FM_Bonf > 0L)
  z$alarma_M_conjunto <- as.integer(z$M > buscar_umbral("M", "conjunto_05"))
  columnas <- grep("^alarma_", names(z), value = TRUE)
  if (anyNA(z[columnas]) || !all(unlist(z[columnas]) %in% 0:1) ||
      any(z$alarma_OR_exploratoria < z$alarma_Bonferroni))
    stop("Alarmas inconsistentes: ", nombre)
  z[c("grupo", "fecha", "T2", "SPE", "FM", "M", columnas)]
}

cal_alarmas <- aplicar(cal, "calibracion")
if (any(vapply(c("alarma_T2_05", "alarma_SPE_05", "alarma_FM_05",
                 "alarma_M_conjunto"),
               function(v) sum(cal_alarmas[[v]]) > 4L, logical(1))) ||
    sum(cal_alarmas$alarma_Bonferroni) != 0L) {
  stop("La calibracion no supera los controles de orden y Bonferroni.")
}

# Guardado explícito de la regla ANTES de leer dataset04 o test.
reglas08 <- list(
  version = "2026-11-09", tipo = "umbrales_diarios_MFPCA_FM",
  alpha_individual = alpha, alpha_bonferroni = alpha_bonf,
  n_entrenamiento = 255L, n_calibracion = 110L,
  K = as.integer(modelo$K), senales_MFPCA = as.character(modelo$variables),
  tanques_FM = sprintf("L_T%d", 1:7),
  indicadores = indices, umbrales = umbrales,
  escalas_M_entrenamiento = escala_ent,
  score_conjunto = "max((T2,SPE,1-FM media)-mediana_train)/IQR_train",
  metodos = c("individual_05", "OR_exploratoria", "Bonferroni_05", "M_conjunto_05"),
  comparacion_alarma = "score > umbral; empate NO alarma",
  fecha_inicio_calibracion = cal$fecha[[1]],
  fecha_fin_calibracion = tail(cal$fecha, 1L),
  sin_etiquetas = TRUE, sin_reajuste = TRUE,
  sin_uso_test_para_umbrales = TRUE, una_alarma_por_dia = TRUE,
  naturaleza_test = "retrospectivo_no_ciego",
  precaucion = paste(
    "Dependencia temporal y cambio de regimen limitan garantia nominal de FPR.",
    "OR al 5% marginal NO tiene control global al 5%."),
  # Politica principal fijada ANTES del test: SIN piso P10.
  # La sensibilidad P10 se calcula despues en el Paso 12, sin reemplazar
  # los resultados ni los umbrales originales de este Paso 08.
  politica_ponderacion = paste(
    "Modelo principal MFPCA: pesos originales SIN truncamiento P10.",
    "Sensibilidad al piso de varianza P10: Paso 12, variante MFPCA_V10",
    "EXPLORATORIA posterior a la inspeccion del test.",
    "El Paso 12 no reajusta la calibracion original del Paso 08."),
  md5_fuentes = tools::md5sum(c(rutas, unname(rutas06), unname(rutas07)))
)
ruta_reglas <- file.path(mod, "08_reglas_umbrales_diarios.rds")
saveRDS(reglas08, ruta_reglas, compress = "xz")

# 08.4. Aplicar reglas YA CONGELADAS sin volver a estimarlas.
# Se abren las puntuaciones de dataset04 y test SOLO DESPUES de guardar reglas.
train_alarmas <- aplicar(train, "entrenamiento")
cuatro <- list(entrenamiento = train_alarmas, calibracion = cal_alarmas)
for (g in c("dataset04", "test")) {
  z <- leer_scores(g)
  z$M <- crear_M(z)   # usa mediana/escala fijadas en entrenamiento
  cuatro[[g]] <- aplicar(z, g)
}

for (g in gr) {
  z <- cuatro[[g]]
  if (nrow(z) != ndias[[g]] || anyNA(z))
    stop("Salida del Paso 08 incompleta: ", g)
  saveRDS(z, file.path(proc, paste0("08_alarmas_", g, ".rds")), compress = "xz")
  utils::write.csv(z, file.path(tab, paste0("08_scores_alarmas_", g, ".csv")),
                   row.names = FALSE)
}
utils::write.csv(umbrales, file.path(tab, "08_umbrales_calibrados.csv"),
                 row.names = FALSE)
utils::write.csv(escala_ent, file.path(tab, "08_escalas_M_entrenamiento.csv"),
                 row.names = FALSE)

# 08.5. Diagnosticos de dependencia temporal SOLO en 255/110 dias normales.
acf_lag <- function(x, k) {
  if (length(x) <= k || stats::sd(x) <= 0) return(NA_real_)
  as.numeric(stats::acf(x, lag.max = k, plot = FALSE)$acf[k + 1L])
}
resumen_temporal <- function(x, g, ind) {
  if (stats::sd(x) <= 0) {
    p7 <- p14 <- NA_real_
  } else {
    p7 <- unname(stats::Box.test(x, lag = 7L, type = "Ljung-Box")$p.value)
    p14 <- unname(stats::Box.test(x, lag = 14L, type = "Ljung-Box")$p.value)
  }
  data.frame(grupo = g, indicador = ind, n = length(x),
             media = mean(x), mediana = stats::median(x),
             p95 = unname(stats::quantile(x, 0.95)),
             acf_1 = acf_lag(x, 1L), acf_7 = acf_lag(x, 7L),
             acf_14 = acf_lag(x, 14L),
             p_ljung_box_7 = p7, p_ljung_box_14 = p14,
             primera_mitad_media = mean(head(x, floor(length(x) / 2L))),
             segunda_mitad_media = mean(tail(x, floor(length(x) / 2L))),
             tendencia_spearman = suppressWarnings(stats::cor(
               seq_along(x), x, method = "spearman")),
             stringsAsFactors = FALSE)
}
diagnostico <- do.call(rbind, lapply(c("entrenamiento", "calibracion"), function(g) {
  z <- cuatro[[g]]
  do.call(rbind, lapply(c("T2", "SPE", "FM", "M"), function(ind) {
    resumen_temporal(z[[ind]], g, ind)
  }))
}))
rownames(diagnostico) <- NULL
utils::write.csv(diagnostico, file.path(tab, "08_diagnostico_temporal_referencia.csv"),
                 row.names = FALSE)

columnas_alarmas <- c("alarma_T2_05", "alarma_SPE_05", "alarma_FM_05",
                      "alarma_OR_exploratoria", "alarma_Bonferroni",
                      "alarma_M_conjunto")
frecuencias <- do.call(rbind, lapply(c("entrenamiento", "calibracion"), function(g) {
  z <- cuatro[[g]]
  data.frame(grupo = g, regla = columnas_alarmas,
             dias_alarma = vapply(z[columnas_alarmas], function(v) as.numeric(sum(v)), numeric(1)),
             n_dias = nrow(z),
             frecuencia_empirica = vapply(z[columnas_alarmas], mean, numeric(1)),
             stringsAsFactors = FALSE)
}))
rownames(frecuencias) <- NULL
utils::write.csv(frecuencias, file.path(tab, "08_frecuencias_referencia_255_110.csv"),
                 row.names = FALSE)

# Graficos de CALIBRACION exclusivamente. No hay graficos test antes de evaluar.
for (ind in c("T2", "SPE", "FM", "M")) {
  z <- cal[[ind]]
  regla <- if (ind == "M") "conjunto_05" else "individual_05"
  um <- buscar_umbral(ind, regla)
  archivo <- file.path(graf, paste0("08_calibracion_", ind, "_umbral.png"))
  grDevices::png(archivo, width = 1200, height = 600, res = 130)
  graphics::plot(seq_along(z), z, type = "b", pch = 16, cex = .45,
                 main = paste0("Calibracion normal (110 dias): ", ind),
                 xlab = "Indice diario de calibracion (sin etiquetas)",
                 ylab = paste0("Score ", ind))
  graphics::abline(h = um, col = "red", lwd = 2, lty = 2)
  graphics::legend("topright", c("Score diario", "Umbral de orden 106"),
                   lty = c(1, 2), col = c("black", "red"), bty = "n")
  grDevices::dev.off()
}

# Manifiesto y reporte reproducibles (sin rendimiento supervisado).
manifest08 <- list(
  version = "2026-11-09", grupos = ndias,
  referencia_modelo = "255 dias", referencia_calibracion = "110 dias",
  K = as.integer(modelo$K),
  md5_reglas = unname(tools::md5sum(ruta_reglas)),
  md5_salidas = tools::md5sum(file.path(proc, paste0("08_alarmas_", gr, ".rds"))),
  sin_etiquetas = TRUE, sin_ajuste_nuevo = TRUE,
  no_evalua_test = TRUE, calibracion_cronologica = TRUE
)
saveRDS(manifest08, file.path(proc, "08_manifiesto_calibracion.rds"),
        compress = "xz")

reporte <- c(
  "BATADAL | PASO 08: CALIBRACION DIARIA REPRODUCIBLE",
  paste0("Fecha ejecucion: ", Sys.time()),
  "Unidad: una alarma por dia, 24 lecturas por curva.",
  "MFPCA congelada del Paso 05, FM congelada del Paso 07.",
  "Escalas robustas de M obtenidas SOLO de entrenamiento (255 dias).",
  "Umbrales calculados SOLO con los 110 dias normales de calibracion.",
  paste0("alpha = ", alpha, "; alpha Bonferroni = ", alpha_bonf),
  "k individuales = 106; k Bonferroni = 110; k conjunto = 106.",
  "Excedencia estricta: score > umbral. Empates no disparan alarma.",
  "OR exploratoria no controla un nivel global del 5%.",
  "Bonferroni tiene limite extremo: maximo de 110 dias por estadistico.",
  "El uso de cuantiles de orden NO garantiza 5% real si hay dependencia",
  "temporal, desviaciones de distribucion o cambios de regimen.",
  "Los p valores de Ljung-Box son diagnosticos exploratorios, no prueba",
  "concluyente de independencia o estacionariedad.",
  "No se leyeron ATT_FLAG ni ventanas de ataque; no hay etiquetas ni metricas.",
  "Las reglas se guardaron ANTES de abrir dataset04 y test.",
  "Test historicamente explorado: futura evaluacion retrospectiva no ciega.",
  "El modelo principal del Paso 05 usa pesos SIN piso P10.",
  "El Paso 12 evalua P10 como sensibilidad EXPLORATORIA post-test.",
  "No modificar estos umbrales ni seleccionar variantes segun test.",
  "Siguiente: auditar etiquetas diarias oficiales y comparar indicadores",
  "en test y contra PCA convencional en evaluacion retrospectiva."
)
writeLines(reporte, file.path(rep, "08_informe_calibracion.txt"), useBytes = TRUE)

cat("\n=== CONTROL DE CONTINUIDAD PASO 07 -> 08 ===\n")
print(data.frame(grupo = gr, dias = as.integer(ndias),
                 MFPCA_K = rep(as.integer(modelo$K), 4),
                 scores = rep("T2 / SPE / 1-FM / M", 4)), row.names = FALSE)
cat("\n=== ESCALAS CONJUNTAS SOLO ENTRENAMIENTO ===\n")
print(escala_ent, row.names = FALSE)
cat("\n=== UMBRALES SOLO 110 DIAS CALIBRACION ===\n")
print(umbrales, row.names = FALSE, digits = 7)
cat("\n=== EXCEDENCIAS OBSERVADAS EN CALIBRACION ===\n")
print(frecuencias[frecuencias$grupo == "calibracion", ], row.names = FALSE)
cat("\n=== DIAGNOSTICO TEMPORAL EN CALIBRACION ===\n")
print(diagnostico[diagnostico$grupo == "calibracion",
                  c("indicador", "acf_1", "acf_7", "acf_14",
                    "p_ljung_box_7", "p_ljung_box_14")], row.names = FALSE)
cat("\nReglas guardadas ANTES de leer dataset04 y test.\n")
cat("No se evaluaron etiquetas ni metricas supervisadas.\n")
cat("PASO 08 FINALIZADO. Siguiente: etiquetas y evaluacion retrospectiva.\n")
