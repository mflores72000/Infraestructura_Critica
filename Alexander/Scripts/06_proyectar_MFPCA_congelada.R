# =============================================================================
# BATADAL | PASO 06 - PROYECCION DE LA MFPCA GLOBAL CONGELADA
# Version: 2026-11-09 | Secuencia reproducible 00 -> 01 -> 02 -> 03 -> 04 -> 05 -> 06
# =============================================================================
# ALCANCE CIENTIFICO
# - Unidad: una fila = un dia completo, 24 columnas por senal.
# - Se reutiliza la representacion congelada del Paso 04.
# - Se reutilizan medias, escalas, pesos, K y cargas APRENDIDOS SOLO con
#   los 255 dias normales de entrenamiento en el Paso 05.
# - Proyecta entrenamiento, calibracion (110), dataset04 (174) y test (87).
# - Obtiene T2 y SPE del modelo MFPCA global: UN SCORE POR DIA.
# - NO reentrena, NO selecciona componentes, NO determina umbrales,
#   NO usa etiquetas, NO genera alarmas, NO calcula metricas de test.
# - La profundidad funcional FM se incorporara en un paso especifico.
# - Los diagnosticos temporales se muestran SOLO en referencia normal.
# =============================================================================

options(stringsAsFactors = FALSE)

raiz <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
proc <- file.path(raiz, "Datos", "Procesados")
modelos <- file.path(raiz, "Modelos")
tab <- file.path(raiz, "Resultados", "Tablas")
graf <- file.path(raiz, "Resultados", "Graficos")
rep <- file.path(raiz, "Resultados", "Reportes")
for (p in c(tab, graf, rep)) dir.create(p, recursive = TRUE, showWarnings = FALSE)

grupos <- c("entrenamiento", "calibracion", "dataset04", "test")
ndias <- c(entrenamiento = 255L, calibracion = 110L,
           dataset04 = 174L, test = 87L)
horas <- sprintf("h%02d", 0:23)

ruta_cfg <- file.path(raiz, "Configuracion", "00_configuracion.rds")
ruta_meta <- file.path(proc, "02_metadatos_matrices.rds")
ruta_03 <- file.path(proc, "03_modelos_bases_entrenamiento.rds")
ruta_03rep <- file.path(proc, "03_matrices_representadas_entrenamiento.rds")
ruta_man04 <- file.path(proc, "04_manifiesto_representaciones.rds")
ruta_modelo <- file.path(modelos, "05_modelo_MFPCA_global.rds")
ruta_04ent <- file.path(proc, "04_matrices_representadas_entrenamiento.rds")
rutas_02 <- setNames(file.path(proc, paste0("02_matrices_", grupos, ".rds")), grupos)
rutas_04 <- setNames(file.path(proc, paste0("04_matrices_representadas_", grupos, ".rds")), grupos)

obligatorios <- c(ruta_cfg, ruta_meta, ruta_03, ruta_03rep,
                  ruta_man04, ruta_modelo, unname(rutas_02), unname(rutas_04))
if (!all(file.exists(obligatorios))) {
  stop("Faltan entradas de los Pasos 00-05:\n",
       paste(obligatorios[!file.exists(obligatorios)], collapse = "\n"))
}

cfg <- readRDS(ruta_cfg)
meta <- readRDS(ruta_meta)
man04 <- readRDS(ruta_man04)
modelo <- readRDS(ruta_modelo)

# 06.1. Invariantes de protocolo y trazabilidad.
if (!identical(normalizePath(cfg$raiz, winslash = "/", mustWork = TRUE), raiz) ||
    !identical(cfg$datos$horas, 0:23) ||
    cfg$separacion$n_ajuste != 255L ||
    cfg$separacion$n_calibracion != 110L ||
    isTRUE(cfg$separacion$seleccionar_con_test) ||
    isTRUE(cfg$evaluacion$generar_alarmas_horarias)) {
  stop("El Paso 00 no coincide con el protocolo 255/110, deteccion diaria.")
}
if (!identical(as.integer(man04$grupos[grupos]), as.integer(ndias)) ||
    isTRUE(man04$etiquetas_utilizadas) ||
    isTRUE(man04$modelos_reajustados) ||
    !identical(as.character(man04$variables), as.character(meta$variables)) ||
    !identical(as.character(man04$senales_MFPCA), as.character(modelo$variables))) {
  stop("No hay continuidad entre el Paso 04 y el modelo del Paso 05.")
}
if (!identical(as.character(modelo$tipo), "MFPCA_global_discretizada_24h") ||
    !isTRUE(modelo$transformacion_fija) ||
    isTRUE(modelo$uso_etiquetas_ataque) ||
    isTRUE(modelo$uso_calibracion) ||
    isTRUE(modelo$uso_test) ||
    modelo$n_entrenamiento != 255L ||
    !identical(modelo$horas, 0:23)) {
  stop("El archivo del Paso 05 no corresponde a un modelo congelado.")
}

# El Paso 04 registra huellas digitales de sus propias entradas:
# cfg, metadatos02, modelos03, reconstruccion03 y matrices02 por grupo.
entradas04 <- c(ruta_cfg, ruta_meta, ruta_03, ruta_03rep, unname(rutas_02))
huellas04 <- unname(tools::md5sum(entradas04))
if (length(man04$md5_entradas) != length(huellas04) ||
    !identical(unname(as.character(man04$md5_entradas)), huellas04)) {
  stop("Alguna entrada del Paso 04 fue modificada. No proyectar antes de auditar.")
}
# El Paso 05 registra cfg, metadatos02, manifiesto04 y matriz04 entrenamiento.
entradas05 <- c(ruta_cfg, ruta_meta, ruta_man04, ruta_04ent)
huellas05 <- unname(tools::md5sum(entradas05))
if (length(modelo$md5_fuentes) != length(huellas05) ||
    !identical(unname(as.character(modelo$md5_fuentes)), huellas05)) {
  stop("Las entradas del modelo del Paso 05 cambiaron: revisar trazabilidad.")
}

variables <- as.character(modelo$variables)
constantes <- as.character(modelo$constantes_excluidas)
K <- as.integer(modelo$K)
p <- length(variables)
h <- length(modelo$horas)
q <- p * h
if (p != 36L || length(constantes) != 7L || h != 24L ||
    K < 1L || K > 50L || q != 864L ||
    !identical(variables, as.character(man04$senales_MFPCA)) ||
    anyDuplicated(variables) || "ATT_FLAG" %in% variables) {
  stop("Cantidad, orden o identificacion de senales incorrecta.")
}

V <- modelo$cargas
lambda <- as.numeric(modelo$autovalores[seq_len(K)])
if (!is.matrix(V) || !is.numeric(V) ||
    !identical(dim(V), c(q, K)) ||
    !identical(rownames(V), as.character(modelo$orden_columnas)) ||
    any(!is.finite(V)) || any(!is.finite(lambda)) || any(lambda <= 0) ||
    max(abs(crossprod(V) - diag(K))) > 1e-7) {
  stop("Las direcciones MFPCA o los autovalores del Paso 05 son invalidos.")
}

medias <- modelo$medias_horarias
varfunc <- modelo$varianza_funcional_integrada
if (!identical(names(medias), variables) ||
    !identical(names(varfunc), variables) ||
    length(varfunc) != 36L ||
    any(!is.finite(varfunc)) || any(varfunc <= 0)) {
  stop("Medias y variabilidades no coinciden con las senales de MFPCA.")
}
for (v in variables) {
  if (length(medias[[v]]) != h ||
      any(!is.finite(medias[[v]])) ||
      !identical(names(medias[[v]]), horas)) {
    stop("Media horaria invalida en el Paso 05 para: ", v)
  }
}

# 06.2. Aplicar LA MISMA transformacion que el Paso 05, sin reestimar.
# Para cada j: Y_ijh = (X_ijh - mu_jh) / sqrt(24 * v_j).
# Para cada dia i: scores = Y_i V; T2 = suma(score_k^2 / lambda_k);
# SPE = ||Y_i - scores_i V'||^2.
proyectar_grupo <- function(nombre) {
  Xlista <- readRDS(rutas_04[[nombre]])
  fechas <- as.character(meta$fechas[[nombre]])
  n <- as.integer(ndias[[nombre]])
  cols <- as.character(modelo$orden_columnas)
  if (length(fechas) != n || anyDuplicated(fechas) ||
      !identical(names(Xlista), as.character(modelo$todas_variables))) {
    stop("Orden de dias o variables alterado para: ", nombre)
  }

  bloques <- lapply(variables, function(v) {
    M <- Xlista[[v]]
    if (!is.matrix(M) || !is.numeric(M) ||
        !identical(dim(M), c(n, h)) ||
        !identical(rownames(M), fechas) ||
        !identical(colnames(M), horas) || any(!is.finite(M))) {
      stop("Matriz del Paso 04 invalida: ", nombre, " / ", v)
    }
    C <- sweep(M, 2L, unname(medias[[v]]), FUN = "-")
    C <- C / sqrt(h * unname(varfunc[[v]]))
    colnames(C) <- paste(v, horas, sep = "__")
    C
  })
  names(bloques) <- variables
  Y <- do.call(cbind, bloques)
  dimnames(Y) <- list(fechas, cols)
  if (!identical(dim(Y), c(n, q)) || any(!is.finite(Y))) {
    stop("Proyeccion mal formada para ", nombre)
  }

  scores <- Y %*% V
  colnames(scores) <- paste0("MFPC", seq_len(K))
  rownames(scores) <- fechas
  Yrec <- scores %*% t(V)
  res <- Y - Yrec
  SPE <- rowSums(res^2)
  T2 <- rowSums(sweep(scores^2, 2L, lambda, FUN = "/"))
  if (any(!is.finite(SPE)) || any(SPE < -1e-10) ||
      any(!is.finite(T2)) || any(T2 < -1e-10)) {
    stop("Score global no valido en: ", nombre)
  }

  # La suma de los residuos por senal debe reproducir SPE global.
  aportes <- vapply(seq_along(variables), function(j) {
    idx <- ((j - 1L) * h + 1L):(j * h)
    rowSums(res[, idx, drop = FALSE]^2)
  }, numeric(n))
  if (!is.matrix(aportes)) aportes <- matrix(aportes, nrow = n)
  dimnames(aportes) <- list(fechas, variables)
  if (max(abs(rowSums(aportes) - SPE)) > 1e-7) {
    stop("La suma de aportes no coincide con SPE global: ", nombre)
  }

  # Guardar sin etiquetas ni umbrales. No se incluyen datos sensibles.
  tabla_scores <- data.frame(fecha = fechas,
                             T2_global = as.numeric(T2),
                             SPE_global = as.numeric(SPE),
                             stringsAsFactors = FALSE)
  tabla_componentes <- data.frame(fecha = fechas,
                                  scores, check.names = FALSE,
                                  stringsAsFactors = FALSE)
  tabla_aportes <- data.frame(fecha = fechas,
                              aportes, check.names = FALSE,
                              stringsAsFactors = FALSE)
  utils::write.csv(tabla_scores,
                   file.path(tab, paste0("06_scores_globales_", nombre, ".csv")),
                   row.names = FALSE)
  utils::write.csv(tabla_componentes,
                   file.path(tab, paste0("06_scores_MFPC_", nombre, ".csv")),
                   row.names = FALSE)
  utils::write.csv(tabla_aportes,
                   file.path(tab, paste0("06_aportes_SPE_por_senal_", nombre, ".csv")),
                   row.names = FALSE)

  list(fechas = fechas, n = n, T2 = T2, SPE = SPE,
       scores = scores, aportes_SPE = aportes)
}

cat("\n=== BATADAL | PASO 06: PROYECCION CON MODELO CONGELADO ===\n")
cat("K = ", K, " | senales = ", p, " | horas = ", h,
    " | dimensiones = ", q, "\n", sep = "")

proyecciones <- setNames(lapply(grupos, proyectar_grupo), grupos)

# 06.3. Comprobacion exacta de que el Paso 06 reproduce el Paso 05
# cuando se aplica a los mismos 255 dias y con el mismo operador.
training <- proyecciones$entrenamiento
sc05 <- modelo$scores_entrenamiento
spe05 <- as.numeric(modelo$SPE_entrenamiento[training$fechas])
if (!is.matrix(sc05) ||
    !identical(dim(sc05), dim(training$scores)) ||
    !identical(rownames(sc05), training$fechas) ||
    any(!is.finite(spe05))) {
  stop("Las referencias del Paso 05 no coinciden con entrenamiento.")
}
error_scores <- max(abs(training$scores - sc05))
error_SPE <- max(abs(training$SPE - spe05))
if (!is.finite(error_scores) || !is.finite(error_SPE) ||
    error_scores > 1e-8 || error_SPE > 1e-8) {
  stop("La proyeccion de entrenamiento NO reproduce el Paso 05: ",
       "error_scores=", signif(error_scores, 5),
       "; error_SPE=", signif(error_SPE, 5))
}

# 06.4. Diagnosticos de estacionariedad SOLO con referencia normal.
acfs <- function(x, lag) {
  if (length(x) <= lag || stats::sd(x) == 0) return(NA_real_)
  as.numeric(stats::acf(x, plot = FALSE, lag.max = lag)$acf[lag + 1L])
}
diagnostico_temporal <- function(grupo, indicador, x) {
  data.frame(grupo = grupo, indicador = indicador,
             n_dias = length(x),
             media = mean(x), mediana = stats::median(x),
             percentil_95 = unname(stats::quantile(x, 0.95)),
             acf_1 = acfs(x, 1L), acf_7 = acfs(x, 7L),
             tendencia_spearman = suppressWarnings(stats::cor(
               seq_along(x), x, method = "spearman")),
             stringsAsFactors = FALSE)
}
ref <- c("entrenamiento", "calibracion")
diag_ref <- do.call(rbind, unlist(lapply(ref, function(g) {
  x <- proyecciones[[g]]
  list(diagnostico_temporal(g, "T2", x$T2),
       diagnostico_temporal(g, "SPE", x$SPE))
}), recursive = FALSE))
rownames(diag_ref) <- NULL
utils::write.csv(diag_ref,
                 file.path(tab, "06_diagnostico_temporal_referencia.csv"),
                 row.names = FALSE)

# Graficos SOLO con referencia normal. No se miran puntuaciones del test
# antes de que se definan y congelen los limites de control.
for (ind in c("T2", "SPE")) {
  ar <- c(proyecciones$entrenamiento[[ind]], proyecciones$calibracion[[ind]])
  grDevices::png(file.path(graf, paste0("06_", ind, "_referencia_255_110.png")),
                 width = 1200, height = 640, res = 130)
  graphics::plot(ar, type = "l", lwd = 1,
                 main = paste0("BATADAL: ", ind, " en referencia normal"),
                 xlab = "Dia cronologico en dataset03", ylab = paste0(ind, " global"))
  graphics::abline(v = 255.5, lty = 2, col = "red")
  graphics::legend("topright", legend = c("Score diario", "Inicio calibracion"),
                   col = c("black", "red"), lty = c(1, 2), bty = "n")
  grDevices::dev.off()
}

# Guardar objeto separado por grupo, sin colocar etiquetas en ningun score.
# El Paso 07 usara SOLO los puntajes de calibracion para fijar limites.
for (g in grupos) {
  saveRDS(proyecciones[[g]],
          file.path(proc, paste0("06_proyeccion_", g, ".rds")),
          compress = "xz")
}

manifiesto06 <- list(
  version = "2026-11-09",
  entrada_modelo = "Modelos/05_modelo_MFPCA_global.rds",
  md5_modelo05 = unname(tools::md5sum(ruta_modelo)),
  md5_matrices04 = tools::md5sum(unname(rutas_04)),
  K = K, variables = variables, horas = 0:23,
  n_por_grupo = ndias,
  entrenamiento_reproducido_error_max_scores = error_scores,
  entrenamiento_reproducido_error_max_SPE = error_SPE,
  sin_reajuste = TRUE, sin_etiquetas = TRUE,
  umbrales_calculados = FALSE, alarmas_calculadas = FALSE,
  observacion = "test previamente explorado: evaluacion retrospectiva no ciega"
)
saveRDS(manifiesto06,
        file.path(proc, "06_manifiesto_proyeccion.rds"), compress = "xz")

writeLines(c(
  "BATADAL | PASO 06 - PROYECCION SIN REAJUSTE",
  paste0("Fecha de ejecucion: ", Sys.time()),
  paste0("K del Paso 05: ", K),
  "Filas = dias, columnas = 36 senales x 24 horas = 864.",
  "Sin nuevas bases, medias, pesos ni componentes.",
  "T2 y SPE calculados sin etiquetas y sin umbrales.",
  paste0("Error maximo scores entren./Paso05: ", signif(error_scores, 6)),
  paste0("Error maximo SPE entren./Paso05: ", signif(error_SPE, 6)),
  "Diagnosticos de ACF y tendencia: SOLO datos normales de referencia.",
  "Ponderaciones muy altas o senales binarias raras requieren sensibilidad",
  "en experimentos posteriores, sin seleccionar parametros con test.",
  "El valor de la varianza explicada NO es una metrica de deteccion.",
  "Siguiente: incorporar profundidad FM, evaluar estabilidad de calibracion",
  "y definir umbrales usando solo los 110 dias normales.",
  "Test es evaluacion retrospectiva no ciega por exploraciones anteriores."
), file.path(rep, "06_informe_proyeccion.txt"), useBytes = TRUE)

cat("\n=== CONTROL DE CONTINUIDAD PASO 05 -> 06 ===\n")
cat("Error maximo de scores: ", signif(error_scores, 6), "\n", sep = "")
cat("Error maximo de SPE: ", signif(error_SPE, 6), "\n", sep = "")
cat("\n=== DIMENSIONES PROYECTADAS ===\n")
print(data.frame(grupo = grupos, dias = as.integer(ndias),
                 horas = h, senales_MFPCA = p, componentes = K), row.names = FALSE)
cat("\n=== DIAGNOSTICO TEMPORAL SOLO REFERENCIA ===\n")
print(diag_ref, row.names = FALSE)
cat("\nScores de dataset04 y test GUARDADOS, no evaluados ni usados para ajustar.\n")
cat("PASO 06 FINALIZADO. Continuacion: profundidad FM y calibracion.\n")
