# =============================================================================
# BATADAL | PASO 07 - PROFUNDIDAD FUNCIONAL FRAIMAN-MUNIZ (7 TANQUES)
# Version: 2026-11-09 | Continuidad: 00 -> 01 -> 02 -> 03 -> 04 -> 05 -> 06 -> 07
# =============================================================================
# PROTOCOLO
# - Unidad de salida: UN score por DIA, NO una alarma por hora.
# - La referencia FM son EXCLUSIVAMENTE los 255 dias normales de entrenamiento.
# - Se utiliza la reconstruccion del Paso 04, con bases ya congeladas.
# - Se aplica fda.usc::depth.FM a cada uno de L_T1,...,L_T7 POR SEPARADO,
#   fijando fdataori = curvas de ese mismo tanque en entrenamiento.
# - Score principal: 1 - media de las 7 profundidades por dia.
# - Sensibilidad, NO seleccion por test: 1-minimo y 1-mediana de profundidad.
# - NO se calcula profundidad multivariante conjunta de los siete tanques.
# - NO se entrenan nuevos suavizadores, MFPCA, umbrales ni se calculan alarmas.
# - NO se leen DATETIME originales, ATT_FLAG, etiquetas ni ventanas de ataque.
# - El Paso 08 calibrara umbrales exclusivamente con los 110 dias normales.
# =============================================================================

options(stringsAsFactors = FALSE)

raiz <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
proc <- file.path(raiz, "Datos", "Procesados")
tab <- file.path(raiz, "Resultados", "Tablas")
graf <- file.path(raiz, "Resultados", "Graficos")
rep <- file.path(raiz, "Resultados", "Reportes")
for (d in c(proc, tab, graf, rep))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)

if (!requireNamespace("fda.usc", quietly = TRUE)) {
  stop("Falta 'fda.usc'. Instala con install.packages('fda.usc').")
}

gr <- c("entrenamiento", "calibracion", "dataset04", "test")
ndias <- c(entrenamiento = 255L, calibracion = 110L,
           dataset04 = 174L, test = 87L)
horas <- sprintf("h%02d", 0:23)
tanques <- sprintf("L_T%d", 1:7)

rutas <- c(
  configuracion = file.path(raiz, "Configuracion", "00_configuracion.rds"),
  metadatos02 = file.path(proc, "02_metadatos_matrices.rds"),
  manifiesto04 = file.path(proc, "04_manifiesto_representaciones.rds"),
  modelo05 = file.path(raiz, "Modelos", "05_modelo_MFPCA_global.rds"),
  manifiesto06 = file.path(proc, "06_manifiesto_proyeccion.rds")
)
rutas04 <- setNames(file.path(proc, paste0(
  "04_matrices_representadas_", gr, ".rds")), gr)
rutas06 <- setNames(file.path(proc, paste0(
  "06_proyeccion_", gr, ".rds")), gr)
requeridos <- c(rutas, unname(rutas04), unname(rutas06))
if (!all(file.exists(requeridos))) {
  stop("Faltan archivos previos; no ejecutar Paso 07 con datos incompletos:\n",
       paste(requeridos[!file.exists(requeridos)], collapse = "\n"))
}

cfg <- readRDS(rutas[["configuracion"]])
meta <- readRDS(rutas[["metadatos02"]])
man04 <- readRDS(rutas[["manifiesto04"]])
modelo <- readRDS(rutas[["modelo05"]])
man06 <- readRDS(rutas[["manifiesto06"]])

# 07.1. Verificacion estricta del protocolo y los productos congelados.
if (!identical(normalizePath(cfg$raiz, winslash = "/", mustWork = TRUE), raiz) ||
    !identical(cfg$datos$horas, 0:23) ||
    cfg$separacion$n_ajuste != 255L ||
    cfg$separacion$n_calibracion != 110L ||
    isTRUE(cfg$separacion$seleccionar_con_test) ||
    isTRUE(cfg$evaluacion$generar_alarmas_horarias) ||
    !identical(as.character(cfg$anomalia$fm_tanques_agregacion_principal),
               "media")) {
  stop("Configuracion del Paso 00 incompatible con el protocolo diario y FM media.")
}
if (!identical(as.integer(man04$grupos[gr]), as.integer(ndias)) ||
    isTRUE(man04$etiquetas_utilizadas) ||
    isTRUE(man04$modelos_reajustados) ||
    !identical(as.character(man04$variables), as.character(meta$variables)) ||
    !all(tanques %in% as.character(man04$continuas)) ||
    !identical(as.character(man04$senales_MFPCA),
               as.character(modelo$variables))) {
  stop("Inconsistencia con las clases de senales y el manifiesto del Paso 04.")
}
if (isTRUE(modelo$uso_calibracion) || isTRUE(modelo$uso_test) ||
    isTRUE(modelo$uso_etiquetas_ataque) ||
    !isTRUE(modelo$transformacion_fija) ||
    !isTRUE(man06$sin_reajuste) || !isTRUE(man06$sin_etiquetas) ||
    isTRUE(man06$umbrales_calculados) || isTRUE(man06$alarmas_calculadas) ||
    man06$K != modelo$K ||
    !identical(as.character(man06$variables), as.character(modelo$variables)) ||
    !identical(as.integer(man06$n_por_grupo[gr]), as.integer(ndias))) {
  stop("El Paso 06 o el modelo del Paso 05 no conservan sus invariantes.")
}

if (!identical(unname(tools::md5sum(rutas[["modelo05"]])),
               as.character(man06$md5_modelo05)) ||
    !identical(unname(tools::md5sum(unname(rutas04))),
               unname(as.character(man06$md5_matrices04)))) {
  stop("Se modifico el modelo 05 o alguna matriz 04 despues del Paso 06.")
}

# Los ficheros 06 se comprueban SOLO para garantizar el orden cronologico;
# sus valores T2/SPE no intervienen en la estimacion de profundidad FM.
for (g in gr) {
  p06 <- readRDS(rutas06[[g]])
  fechas <- as.character(meta$fechas[[g]])
  if (length(fechas) != ndias[[g]] || anyDuplicated(fechas) ||
      !identical(as.character(p06$fechas), fechas) ||
      length(p06$T2) != ndias[[g]] ||
      length(p06$SPE) != ndias[[g]] ||
      !is.matrix(p06$scores) ||
      !identical(dim(p06$scores), c(as.integer(ndias[[g]]),
                                   as.integer(modelo$K))) ||
      any(!is.finite(p06$T2)) || any(!is.finite(p06$SPE))) {
    stop("Fechas, dimensiones o scores incompatibles en Paso 06: ", g)
  }
}

# 07.2. Construir referencias inmutables SOLO con el grupo entrenamiento.
# fda.usc::depth.FM integra la profundidad univariada de cada hora sobre
# el dominio funcional. scale=FALSE evita reescalados segun cada grupo;
# par.dfunc= list(scale=TRUE) fija la escala de la profundidad FM1.
crear_fdata <- function(M, esperado, fecha_esperada, variable) {
  if (!is.matrix(M) || !is.numeric(M) ||
      !identical(dim(M), c(as.integer(esperado), 24L)) ||
      !identical(rownames(M), fecha_esperada) ||
      !identical(colnames(M), horas) || any(!is.finite(M))) {
    stop("Matriz diaria invalida de ", variable,
         ": revisar orientacion dias x 24 y fechas.")
  }
  fda.usc::fdata(mdata = M, argvals = 0:23,
                  rangeval = c(0, 23))
}

m04_ent <- readRDS(rutas04[["entrenamiento"]])
if (!identical(names(m04_ent), as.character(meta$variables)))
  stop("Orden de senales alterado desde el Paso 04 (entrenamiento).")

referencia <- setNames(lapply(tanques, function(v) {
  crear_fdata(m04_ent[[v]], 255L,
              as.character(meta$fechas$entrenamiento), v)
}), tanques)

# Objeto de profundidades: los siete tanques se evalúan siempre contra
# exactamente esta referencia, incluso para calibracion, dataset04 y test.
fm_tanque <- function(curvas, referencia_ent, grupo, v) {
  r <- tryCatch(
    fda.usc::depth.FM(
      fdataobj = curvas,
      fdataori = referencia_ent,
      trim = 0.25,
      scale = FALSE,
      dfunc = "FM1",
      par.dfunc = list(scale = TRUE),
      draw = FALSE
    ),
    error = function(e) {
      stop("Fallo al calcular FM en ", grupo, "/", v, ": ",
           conditionMessage(e))
    }
  )
  d <- as.numeric(r$dep)
  if (length(d) != nrow(curvas$data) ||
      any(!is.finite(d)) || any(d < -1e-8) || any(d > 1 + 1e-8)) {
    stop("Profundidad FM invalida para ", grupo, "/", v,
         ". Revisar el comportamiento y la escala de depth.FM().")
  }
  pmin(1, pmax(0, d))
}

# 07.3. Proyeccion de FM sobre cada grupo sin tocar la referencia.
calcular_grupo <- function(g) {
  X <- if (identical(g, "entrenamiento")) m04_ent else readRDS(rutas04[[g]])
  fechas <- as.character(meta$fechas[[g]])
  n <- as.integer(ndias[[g]])
  if (!identical(names(X), as.character(meta$variables)))
    stop("Cambio de orden de senales en las matrices 04 de ", g)

  D <- vapply(tanques, function(v) {
    fd <- crear_fdata(X[[v]], n, fechas, paste0(g, "/", v))
    fm_tanque(fd, referencia[[v]], g, v)
  }, numeric(n))
  if (!is.matrix(D) || !identical(dim(D), c(n, 7L)))
    stop("La matriz de profundidades FM debe ser dias x 7.")
  dimnames(D) <- list(fechas, tanques)

  fm_media <- rowMeans(D)
  fm_mediana <- apply(D, 1L, stats::median)
  fm_minima <- apply(D, 1L, min)
  score_media <- 1 - fm_media
  score_mediana <- 1 - fm_mediana
  score_minimo <- 1 - fm_minima
  if (any(!is.finite(score_media)) ||
      any(score_media < -1e-8) || any(score_media > 1 + 1e-8) ||
      max(abs(score_media - rowMeans(1 - D))) > 1e-12 ||
      any(score_minimo + 1e-12 < score_media)) {
    stop("Error de agregacion FM (media, mediana o minimo) en ", g)
  }

  por_tanque <- data.frame(fecha = fechas, D,
                            check.names = FALSE, stringsAsFactors = FALSE)
  names(por_tanque)[-1] <- paste0("FM_", tanques)
  puntajes <- data.frame(
    fecha = fechas,
    FM_media_7_tanques = as.numeric(fm_media),
    score_FM_media = as.numeric(score_media),
    score_FM_minimo = as.numeric(score_minimo),
    score_FM_mediana = as.numeric(score_mediana),
    stringsAsFactors = FALSE
  )

  utils::write.csv(por_tanque, file.path(tab,
                   paste0("07_FM_por_tanque_", g, ".csv")), row.names = FALSE)
  utils::write.csv(puntajes, file.path(tab,
                   paste0("07_scores_FM_", g, ".csv")), row.names = FALSE)

  salida <- list(
    grupo = g, fechas = fechas, n = n,
    tanques = tanques,
    FM_por_tanque = D,
    FM_media = fm_media,
    score_FM_media = score_media,
    score_FM_minimo = score_minimo,
    score_FM_mediana = score_mediana,
    referencia = "255 dias de entrenamiento, curvas representadas Paso 04",
    ajuste_referencia = FALSE, etiquetas_utilizadas = FALSE,
    umbrales_calculados = FALSE
  )
  saveRDS(salida, file.path(proc, paste0("07_profundidad_FM_", g, ".rds")),
          compress = "xz")
  salida
}

cat("\n=== BATADAL | PASO 07: PROFUNDIDAD FM DE LOS 7 TANQUES ===\n")
cat("Referencia FM: 255 dias normales del Paso 04, fija para los 4 grupos.\n")
res <- setNames(lapply(gr, calcular_grupo), gr)

# 07.4. Diagnosticos y graficos exclusivamente de referencia normal.
acf_lag <- function(x, l) {
  if (length(x) <= l || stats::sd(x) == 0) return(NA_real_)
  as.numeric(stats::acf(x, lag.max = l, plot = FALSE)$acf[l + 1L])
}
diag_fm <- do.call(rbind, lapply(c("entrenamiento", "calibracion"), function(g) {
  s <- res[[g]]$score_FM_media
  data.frame(
    grupo = g, n_dias = length(s),
    media = mean(s), mediana = stats::median(s),
    percentil_95 = unname(stats::quantile(s, 0.95)),
    acf_1 = acf_lag(s, 1L), acf_7 = acf_lag(s, 7L),
    acf_14 = acf_lag(s, 14L),
    tendencia_spearman = suppressWarnings(stats::cor(
      seq_along(s), s, method = "spearman")),
    stringsAsFactors = FALSE
  )
}))
rownames(diag_fm) <- NULL
utils::write.csv(diag_fm,
  file.path(tab, "07_diagnostico_temporal_FM_referencia.csv"), row.names = FALSE)

resumen_ref <- do.call(rbind, lapply(c("entrenamiento", "calibracion"), function(g) {
  D <- res[[g]]$FM_por_tanque
  data.frame(grupo = g, tanque = colnames(D),
             profundidad_media = colMeans(D),
             profundidad_mediana = apply(D, 2L, stats::median),
             profundidad_minima = apply(D, 2L, min),
             profundidad_maxima = apply(D, 2L, max),
             stringsAsFactors = FALSE)
}))
rownames(resumen_ref) <- NULL
utils::write.csv(resumen_ref,
  file.path(tab, "07_resumen_FM_por_tanque_referencia.csv"), row.names = FALSE)

# Se grafica la serie de referencia normal; la linea NO es un umbral.
fm_ref <- c(res$entrenamiento$score_FM_media,
            res$calibracion$score_FM_media)
grDevices::png(file.path(graf, "07_FM_referencia_255_110_sin_umbral.png"),
               width = 1200, height = 640, res = 130)
graphics::plot(fm_ref, type = "l", lwd = 1,
               main = "BATADAL: score diario 1 - FM media (7 tanques)",
               xlab = "Dia cronologico de referencia normal (dataset03)",
               ylab = "Score 1 - FM media")
graphics::abline(v = 255.5, lty = 2, col = "red")
graphics::legend("topright", legend = c("Score diario", "Inicio calibracion"),
                 col = c("black", "red"), lty = c(1, 2), bty = "n")
grDevices::dev.off()

# Curvas reales representadas de L_T1 en entrenamiento: central y periferica
# segun FM; las fechas se seleccionan SOLO dentro de los 255 dias normales.
f1 <- res$entrenamiento$FM_por_tanque[, "L_T1"]
ix_central <- which.max(f1)
ix_periferico <- which.min(f1)
M1 <- m04_ent[["L_T1"]]
grDevices::png(file.path(graf, "07_curvas_L_T1_central_periferica_entrenamiento.png"),
               width = 1200, height = 640, res = 130)
graphics::matplot(0:23, t(M1), type = "l", lty = 1,
                  col = grDevices::adjustcolor("grey60", alpha.f = 0.20),
                  xlab = "Hora del dia", ylab = "Nivel representado L_T1",
                  main = "Curvas normales L_T1: referencia de entrenamiento")
graphics::lines(0:23, M1[ix_central, ], col = "blue", lwd = 2.3)
graphics::lines(0:23, M1[ix_periferico, ], col = "red", lwd = 2.3)
graphics::legend("topright",
   legend = c(paste0("Mas central: ", rownames(M1)[ix_central]),
              paste0("Menos central: ", rownames(M1)[ix_periferico])),
   col = c("blue", "red"), lwd = 2.3, bty = "n")
grDevices::dev.off()

# Referencia congelada y hashes de las ENTRADAS, para uso en Paso 08.
archivo_ref <- file.path(proc, "07_referencia_FM_7_tanques.rds")
saveRDS(list(tanques = tanques, grupo = "entrenamiento", n = 255L,
             fechas = as.character(meta$fechas$entrenamiento),
             curvas_referencia = referencia,
             metodo = "fda.usc::depth.FM/FM1, scale=FALSE, par.dfunc(scale=TRUE)",
             representacion = "04_bases_congeladas_24h",
             fuente = "Solo dataset03 / primeros 255 dias"),
        archivo_ref, compress = "xz")

manifest07 <- list(
  version = "2026-11-09",
  entrada = "04_matrices_representadas_[grupo].rds",
  referencia = "255 dias de entrenamiento; 7 tanques",
  tanques = tanques,
  grupos = ndias,
  K_heredado_paso06 = as.integer(man06$K),
  entradas_md5 = tools::md5sum(c(rutas, unname(rutas04), unname(rutas06))),
  archivo_referencia = basename(archivo_ref),
  md5_referencia = unname(tools::md5sum(archivo_ref)),
  fm_por_tanque = TRUE, fm_multivariante_conjunta = FALSE,
  indicador_principal = "score_FM_media",
  sensibilidad = c("score_FM_minimo", "score_FM_mediana"),
  sin_reajuste = TRUE, sin_etiquetas = TRUE,
  sin_umbrales = TRUE, sin_alarmas = TRUE,
  test_exclusivamente_puntuado = TRUE,
  observacion = "La evaluacion test posterior es retrospectiva no ciega"
)
manifest07$md5_salidas <- tools::md5sum(file.path(proc,
  paste0("07_profundidad_FM_", gr, ".rds")))
saveRDS(manifest07,
        file.path(proc, "07_manifiesto_profundidad_FM.rds"), compress = "xz")

writeLines(c(
  "BATADAL | PASO 07 - PROFUNDIDAD FM (7 TANQUES)",
  paste0("Fecha de ejecucion: ", Sys.time()),
  "Entradas: matrices representadas Paso 04, referencia Paso 06 y metadatos.",
  "Referencia FM: solo 255 dias normales; no se reestima por grupo.",
  "Siete profundidades univariadas funcionales por dia: L_T1 a L_T7.",
  "Profundidad marginal por tanque: fda.usc::depth.FM (FM1).",
  "Indicador principal: score_FM_media = 1 - media(FM_tanque).",
  "Sensibilidad: 1 - minimo(FM_tanque), 1 - mediana(FM_tanque).",
  "NO equivale a profundidad multivariante conjunta de los tanques.",
  "No usa ATT_FLAG, etiquetas, ventanas de ataques, umbrales ni alarmas.",
  "Diagnosticos temporales impresos solamente en datos normales 255/110.",
  "Siguiente Paso 08: calibrar T2, SPE, FM y score conjunto en 110 dias.",
  "Cautela: el test ya se consulto historicamente; evaluacion retrospectiva."
), file.path(rep, "07_informe_profundidad_FM.txt"), useBytes = TRUE)

cat("\n=== CONTROL DE CONTINUIDAD PASO 06 -> 07 ===\n")
print(data.frame(
  grupo = gr,
  dias = as.integer(ndias),
  tanques_FM = rep(7L, 4L),
  referencia_fija = rep("255 entrenamiento", 4L)
), row.names = FALSE)
cat("\n=== PROFUNDIDAD FM: ENTRENAMIENTO Y CALIBRACION ===\n")
print(data.frame(
  grupo = c("entrenamiento", "calibracion"),
  FM_media = c(mean(res$entrenamiento$FM_media),
               mean(res$calibracion$FM_media)),
  score_FM_media_promedio = c(mean(res$entrenamiento$score_FM_media),
                             mean(res$calibracion$score_FM_media)),
  score_FM_maximo = c(max(res$entrenamiento$score_FM_media),
                      max(res$calibracion$score_FM_media))
), row.names = FALSE)
cat("\n=== DIAGNOSTICO TEMPORAL FM SOLO REFERENCIA ===\n")
print(diag_fm, row.names = FALSE)
cat("\n=== VERIFICACION DE AGREGACION ===\n")
cat("Maximo error de score_FM_media contra 1-media(FM_tanques): ",
    signif(max(vapply(res, function(x)
      max(abs(x$score_FM_media - (1 - rowMeans(x$FM_por_tanque)))),
      numeric(1))), 4), "\n", sep = "")
cat("Scores FM de dataset04 y test guardados, SIN evaluar ni fijar umbrales.\n")
cat("PASO 07 FINALIZADO. Siguiente: Paso 08, umbrales de calibracion.\n")
