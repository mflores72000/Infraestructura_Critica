# =============================================================================
# BATADAL | PASO 05 - NORMALIZACION Y MFPCA GLOBAL (SOLO ENTRENAMIENTO)
# Version: 2026-11-09, protocolo del articulo revisado por el tutor.
# Entradas: 00_configuracion.rds; 02_metadatos_matrices.rds;
#           04_manifiesto_representaciones.rds;
#           04_matrices_representadas_entrenamiento.rds
# SALIDAS: 05_modelo_MFPCA_global.rds, diagnosticos CSV, graficos y reporte.
# RESTRICCION: NO lee calibracion, dataset04 ni test; NO usa ATT_FLAG;
# NO calcula umbrales ni scores de evaluacion. Siguiente: Paso 06.
# UNIDAD: cada fila = 1 dia y cada senal aporta 24 columnas (h00:h23).
# MFPCA DISCRETIZADA: PCA/SVD en grilla funcional ponderada; no se afirma
# usar exactamente el algoritmo MFPCA() de Happ y Greven.
# =============================================================================
options(stringsAsFactors = FALSE)

raiz <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
proc <- file.path(raiz, "Datos", "Procesados")
tab <- file.path(raiz, "Resultados", "Tablas")
graf <- file.path(raiz, "Resultados", "Graficos")
rep <- file.path(raiz, "Resultados", "Reportes")
mods <- file.path(raiz, "Modelos")
for (p in c(proc, tab, graf, rep, mods))
  dir.create(p, recursive = TRUE, showWarnings = FALSE)

rutas <- c(
  cfg = file.path(raiz, "Configuracion", "00_configuracion.rds"),
  meta = file.path(proc, "02_metadatos_matrices.rds"),
  manifesto04 = file.path(proc, "04_manifiesto_representaciones.rds"),
  training04 = file.path(proc, "04_matrices_representadas_entrenamiento.rds")
)
if (!all(file.exists(rutas)))
  stop("Faltan archivos de pasos previos:\n",
       paste(rutas[!file.exists(rutas)], collapse = "\n"))

cfg <- readRDS(rutas[["cfg"]])
meta <- readRDS(rutas[["meta"]])
m04 <- readRDS(rutas[["manifesto04"]])
Xlista <- readRDS(rutas[["training04"]])

if (!identical(normalizePath(cfg$raiz, winslash = "/", mustWork = TRUE), raiz) ||
    !identical(cfg$datos$horas, 0:23) ||
    cfg$separacion$n_ajuste != 255L ||
    cfg$separacion$n_calibracion != 110L ||
    isTRUE(cfg$separacion$seleccionar_con_test) ||
    isTRUE(cfg$evaluacion$generar_alarmas_horarias)) {
  stop("Configuracion distinta del protocolo 255/110 y alarma diaria.")
}

variables <- as.character(meta$variables)
activa <- as.character(m04$senales_MFPCA)
constantes <- as.character(m04$constantes)
binarias <- as.character(m04$binarias)
continuas <- as.character(m04$continuas)
fechas <- as.character(meta$fechas$entrenamiento)
if (length(variables) != 43L || anyDuplicated(variables) ||
    !identical(names(Xlista), variables) ||
    !identical(as.character(m04$variables), variables) ||
    length(activa) != 36L || length(constantes) != 7L ||
    length(continuas) != 28L || length(binarias) != 8L ||
    !identical(activa, variables[variables %in% c(continuas, binarias)]) ||
    length(fechas) != 255L || anyDuplicated(fechas) ||
    "ATT_FLAG" %in% variables ||
    isTRUE(m04$etiquetas_utilizadas) ||
    isTRUE(m04$modelos_reajustados)) {
  stop("Inconsistencia entre Paso 02 y manifiesto del Paso 04.")
}

n <- 255L
h <- 24L
colhoras <- sprintf("h%02d", 0:23)
for (v in variables) {
  M <- Xlista[[v]]
  if (!is.matrix(M) || !is.numeric(M) ||
      !identical(dim(M), c(n, h)) ||
      !identical(rownames(M), fechas) ||
      !identical(colnames(M), colhoras) || any(!is.finite(M))) {
    stop("Matriz invalida del Paso 04: ", v)
  }
}

# 05.1. Estadisticos funcionales aprendidos EXCLUSIVAMENTE con 255 dias.
# v_j = media de la varianza muestral entre dias, sobre las 24 horas.
# Se escala por 1/sqrt(v_j), y por 1/sqrt(24) para aproximar el producto
# interior funcional promedio horario. El total de varianza de una senal
# normalizada es 1 en TRAINING. Se registran escalas pequenas para una
# posterior sensibilidad de pesos y exclusion de binarias, NO se ajustan
# usando validacion ni test.
medias <- list()
varianzas <- numeric(length(activa))
names(varianzas) <- activa
Ybloques <- vector("list", length(activa))
names(Ybloques) <- activa

for (v in activa) {
  M <- Xlista[[v]]
  mu <- colMeans(M)
  C <- sweep(M, 2L, mu, FUN = "-")
  q <- sum(C^2) / ((n - 1) * h)
  if (!is.finite(q) || q <= 1e-14)
    stop("La senal ", v, " tiene varianza funcional casi nula: ", q,
         ". No se permite un peso inverso inestable.")
  medias[[v]] <- setNames(as.numeric(mu), colhoras)
  varianzas[[v]] <- q
  Ybloques[[v]] <- C / sqrt(q * h)
  colnames(Ybloques[[v]]) <- paste(v, colhoras, sep = "__")
}
Y <- do.call(cbind, Ybloques)  # 255 x (36 * 24) = 255 x 864
rownames(Y) <- fechas
if (!identical(dim(Y), c(255L, 864L)) || any(!is.finite(Y)) ||
    max(abs(colMeans(Y))) > 1e-8)
  stop("Error al formar la matriz de datos funcionales ponderados.")

pesos <- 1 / sqrt(varianzas)
contrib <- vapply(Ybloques, function(M) sum(apply(M, 2L, var)), numeric(1))
if (max(abs(contrib - 1)) > 1e-8)
  stop("Cada senal debe aportar una unidad de variabilidad normalizada.")

umbral_diagnostico <- stats::quantile(pesos, probs = 0.90, names = FALSE)
pesos_tab <- data.frame(
  variable = activa,
  clase = ifelse(activa %in% binarias, "binaria_escalonada", "continua"),
  varianza_integrada_entrenamiento = as.numeric(varianzas),
  desviacion_funcional = sqrt(as.numeric(varianzas)),
  factor_normalizacion = as.numeric(pesos),
  factor_en_matriz_SVD = as.numeric(pesos) / sqrt(h),
  contribucion_varianza_ponderada = as.numeric(contrib),
  peso_superior_percentil_90 = as.numeric(pesos) > umbral_diagnostico,
  stringsAsFactors = FALSE
)

# 05.1b. Comparacion de ponderaciones sobre las 36 varianzas SOLO TRAIN.
# Modelo PRINCIPAL = SIN TRUNCAR. MFPCA_V10 se reestima en Paso 12,
# declarada SENSIBILIDAD EXPLORATORIA POST-TEST.
piso_var_p10 <- as.numeric(stats::quantile(unname(varianzas), 0.10,
                                           names=FALSE, type=7))
varianzas_p10 <- pmax(as.numeric(varianzas), piso_var_p10)
pesos_p10 <- 1/sqrt(varianzas_p10)
comparar_pesos <- data.frame(
  variable=activa,clase=ifelse(activa %in% binarias,'binaria_escalonada','continua'),
  varianza_funcional_training=unname(as.numeric(varianzas)),
  piso_p10_varianza_training=rep(piso_var_p10,length(activa)),
  varianza_efectiva_p10=varianzas_p10,
  factor_original_sin_truncar=unname(as.numeric(pesos)),
  factor_con_truncamiento_p10=pesos_p10,
  razon_factor_p10_vs_original=pesos_p10/unname(as.numeric(pesos)),
  truncada_por_piso=as.numeric(varianzas)<piso_var_p10,
  stringsAsFactors=FALSE)
if (nrow(comparar_pesos)!=36L || any(comparar_pesos$razon_factor_p10_vs_original>1+1e-10))
  stop('Contraste de pesos p10 no reproducible.')
utils::write.csv(comparar_pesos,
  file.path(tab,'05_contraste_ponderaciones_p10.csv'),row.names=FALSE)

# 05.2. SVD global: ninguna columna se forma con otras particiones.
# Con n=255 dias y matriz centrada, rango no mayor que 254.
# No elegir componentes por F1, etiquetas ni scores de test.
limite_K <- as.integer(cfg$mfpca$max_componentes)
objetivo <- as.numeric(cfg$mfpca$varianza_objetivo)
if (limite_K < 1L || limite_K >= n || objetivo <= 0 || objetivo >= 1)
  stop("Limite de componentes o meta de varianza invalidos.")
kmax <- min(limite_K, n - 1L, ncol(Y))
descomp <- svd(Y, nu = 0L, nv = kmax)
autovalores <- descomp$d^2 / (n - 1)
if (!all(is.finite(autovalores)) || any(autovalores < 0))
  stop("Autovalores invalidos en la SVD global.")
total_var <- sum(autovalores)
if (total_var <= 0) stop("Varianza total no positiva.")
# Traza teorica: 36 contribuciones unitarias, salvo redondeo.
if (abs(total_var - length(activa)) > 1e-5)
  stop("La traza de la matriz estandarizada no coincide con 36.")
explicada <- autovalores / total_var
acumulada <- cumsum(explicada)
primer_objetivo <- which(acumulada >= objetivo)[1L]
if (is.na(primer_objetivo) || primer_objetivo > kmax) {
  kseleccionado <- kmax
  logro_objetivo <- FALSE
} else {
  kseleccionado <- as.integer(primer_objetivo)
  logro_objetivo <- TRUE
}
if (kseleccionado < 1L || kseleccionado > ncol(descomp$v))
  stop("K seleccionado fuera del rango calculado.")

V <- descomp$v[, seq_len(kseleccionado), drop = FALSE]
colnames(V) <- paste0("MFPC", seq_len(kseleccionado))
rownames(V) <- colnames(Y)
Ttrain <- Y %*% V
rownames(Ttrain) <- fechas
colnames(Ttrain) <- colnames(V)
recon <- Ttrain %*% t(V)
resid <- Y - recon
SPE_train <- rowSums(resid^2)
if (any(SPE_train < -1e-10) || any(!is.finite(SPE_train)))
  stop("Error de reconstruccion global invalido.")

# 05.3. Diagnostico de estabilidad segun K SOLO dentro de training.
ks <- sort(unique(c(5L, 10L, 15L, 20L, 25L, 30L, 40L, 50L,
                    kseleccionado)))
ks <- ks[ks >= 1L & ks <= kmax]
sensibilidad <- do.call(rbind, lapply(ks, function(k) {
  vk <- descomp$v[, seq_len(k), drop = FALSE]
  err <- Y - (Y %*% vk) %*% t(vk)
  data.frame(K = k, varianza_acumulada = acumulada[[k]],
             SPE_media_entrenamiento = mean(rowSums(err^2)),
             SPE_mediana_entrenamiento = stats::median(rowSums(err^2)),
             RMSE_ponderado_por_dia = sqrt(mean(rowSums(err^2))),
             stringsAsFactors = FALSE)
}))

# 05.4. Reconstruction MFPCA por senal, en unidades originales de la
# representacion del Paso 04. No confundir con el RMSE al ajustar bases.
errores_var <- do.call(rbind, lapply(seq_along(activa), function(j) {
  v <- activa[[j]]
  ind <- ((j - 1L) * h + 1L):(j * h)
  M <- Xlista[[v]]
  Mrec <- sweep(recon[, ind, drop = FALSE] * sqrt(varianzas[[v]] * h),
                2L, medias[[v]], FUN = "+")
  E <- M - Mrec
  data.frame(variable = v,
             tipo = ifelse(v %in% binarias, "binaria_escalonada", "continua"),
             varianza_integrada_entrenamiento = varianzas[[v]],
             RMSE_residual_MFPCA = sqrt(mean(E^2)),
             NRMSE_residual_MFPCA = sqrt(mean(E^2)) / sqrt(varianzas[[v]]),
             SPE_medio_ponderado = mean(rowSums(resid[, ind, drop = FALSE]^2)),
             stringsAsFactors = FALSE)
}))

# 05.5. Diagnostico temporal interno: dos bloques cronologicos disjuntos
# dentro de entrenamiento. Se reestima SOLO el subespacio (sin tocar
# pesos/modelo final) para estudiar semejanza: cosenos de angulos principales.
medir_estabilidad <- function(Y1, Y2, r) {
  centrar <- function(M) sweep(M, 2L, colMeans(M), "-")
  a <- svd(centrar(Y1), nu = 0L, nv = r)$v
  b <- svd(centrar(Y2), nu = 0L, nv = r)$v
  ss <- svd(crossprod(a[, seq_len(r), drop = FALSE],
                      b[, seq_len(r), drop = FALSE]),
            nu = 0L, nv = 0L)$d
  c(media_coseno = mean(ss), minimo_coseno = min(ss))
}
indices_a <- seq_len(127L)
indices_b <- 128L:255L
r_est <- sort(unique(c(3L, 5L, 10L)))
r_est <- r_est[r_est <= kmax]
estabilidad <- do.call(rbind, lapply(r_est, function(r) {
  cosenos <- medir_estabilidad(Y[indices_a, , drop = FALSE],
                               Y[indices_b, , drop = FALSE], r)
  data.frame(K = r, coseno_medio_angulos_principales = unname(cosenos[1L]),
             coseno_minimo_angulos_principales = unname(cosenos[2L]),
             fechas_bloque_1 = paste(fechas[1L], fechas[127L], sep = " a "),
             fechas_bloque_2 = paste(fechas[128L], fechas[255L], sep = " a "),
             stringsAsFactors = FALSE)
}))

# 05.6. Guardar modelo congelable. El Paso 06 aplicara exactamente
# estos vectores de medias, escalas y direcciones a otros grupos.
modelo <- list(
  version = "2026-11-09", tipo = "MFPCA_global_discretizada_24h",
  entrenamiento = "dataset03: primeros 255 dias completos",
  fechas_entrenamiento = fechas, variables = activa,
  todas_variables = variables, continuas = continuas,
  binarias = binarias, constantes_excluidas = constantes,
  horas = 0:23, n_entrenamiento = n,
  medias_horarias = medias,
  varianza_funcional_integrada = varianzas,
  factores_normalizacion = pesos,
  factor_discretizacion = sqrt(24),
  ponderacion = "(x_jh - mu_jh) / sqrt(24 * v_j); v_j = promedio_h var_i(x_jh)",
  politica_pesos='ORIGINAL_SIN_TRUNCAR',
  piso_p10_solo_diagnostico=piso_var_p10,
  truncamiento_aplicado_al_modelo=FALSE,
  orden_columnas = colnames(Y),
  autovalores = autovalores, proporcion_varianza = explicada,
  varianza_acumulada = acumulada,
  K = as.integer(kseleccionado), K_maximo_evaluado = as.integer(kmax),
  objetivo_varianza = objetivo, logro_objetivo = logro_objetivo,
  cargas = V,
  scores_entrenamiento = Ttrain,
  SPE_entrenamiento = setNames(as.numeric(SPE_train), fechas),
  transformacion_fija = TRUE,
  uso_etiquetas_ataque = FALSE, uso_calibracion = FALSE,
  uso_test = FALSE,
  md5_fuentes = tools::md5sum(rutas),
  versiones = c(R = as.character(getRversion()),
                fda = if (requireNamespace("fda", quietly = TRUE))
                  as.character(utils::packageVersion("fda")) else "NO_INSTALADO",
                fda.usc = if (requireNamespace("fda.usc", quietly = TRUE))
                  as.character(utils::packageVersion("fda.usc")) else "NO_INSTALADO")
)

saveRDS(modelo, file.path(mods, "05_modelo_MFPCA_global.rds"), compress = "xz")
utils::write.csv(pesos_tab,
                 file.path(tab, "05_ponderaciones_entrenamiento.csv"), row.names = FALSE)
utils::write.csv(data.frame(
  componente = seq_along(autovalores), autovalor = autovalores,
  proporcion_varianza = explicada, varianza_acumulada = acumulada),
  file.path(tab, "05_autovalores_varianza_acumulada.csv"), row.names = FALSE)
utils::write.csv(sensibilidad,
                 file.path(tab, "05_sensibilidad_K_entrenamiento.csv"), row.names = FALSE)
utils::write.csv(errores_var,
                 file.path(tab, "05_error_residual_MFPCA_por_senal.csv"), row.names = FALSE)
utils::write.csv(estabilidad,
                 file.path(tab, "05_estabilidad_bloques_entrenamiento.csv"), row.names = FALSE)
utils::write.csv(data.frame(fecha = fechas, SPE_entrenamiento = SPE_train),
                 file.path(tab, "05_SPE_entrenamiento_diagnostico.csv"), row.names = FALSE)

# Graficos exclusivos de TRAINING: varianza explicada y errores/resumen.
grDevices::png(file.path(graf, "05_MFPCA_varianza_acumulada.png"),
               width = 1200, height = 690, res = 130)
graphics::plot(seq_len(kmax), acumulada[seq_len(kmax)], type = "b", pch = 16,
               xlab = "Numero de componentes K", ylab = "Varianza acumulada",
               main = "MFPCA global: 255 dias normales de entrenamiento",
               ylim = c(0, 1))
graphics::abline(h = objetivo, lty = 2, col = "red")
graphics::abline(v = kseleccionado, lty = 3, col = "blue")
graphics::legend("bottomright",
                 legend = c("Varianza acumulada", "Objetivo", "K retenido"),
                 lty = c(1, 2, 3), col = c("black", "red", "blue"), bty = "n")
grDevices::dev.off()

grDevices::png(file.path(graf, "05_MFPCA_scree_autovalores.png"),
               width = 1200, height = 690, res = 130)
graphics::plot(seq_len(kmax), autovalores[seq_len(kmax)],
               type = "b", pch = 16, cex = 0.65,
               xlab = "Componente", ylab = "Autovalor",
               main = "Espectro MFPCA (solo entrenamiento)")
grDevices::dev.off()

reporte <- c(
  "BATADAL | PASO 05 - MFPCA GLOBAL DISCRETIZADA",
  paste0("Fecha de ejecucion: ", Sys.time()),
  "FUENTES: 00/02/04. Solo 04_matrices_representadas_entrenamiento.rds.",
  "Una fila = un dia; 36 senales variables x 24 horas = 864 columnas.",
  "Las 7 senales constantes permanecen EXCLUIDAS; sin cuarta alarma.",
  "B-splines/Fourier ya fijadas por el Paso 03; sin reajustarlas.",
  "MEDIAS, ESCALAS, PESOS, COMPONENTES: calculados SOLO en 255 dias de training.",
  "Ponderacion por inversa raiz de variabilidad funcional integrada.",
  "No se lee calibracion, dataset04, test ni ATT_FLAG.",
  "Seleccion de K: primer K que alcanza objetivo de varianza, con maximo fijado.",
  "Si Kmax no alcanza objetivo, se retiene Kmax y se declara NO alcanzado.",
  paste0("K seleccionado: ", kseleccionado),
  paste0("Proporcion explicada: ", round(acumulada[[kseleccionado]], 6)),
  paste0("Objetivo alcanzado: ", logro_objetivo),
  paste0("Varianzas integradas min/max: ",
         paste(signif(range(varianzas), 5), collapse = " / ")),
  "IMPORTANTE: RMSE representacion (Paso 04) != SPE de la MFPCA.",
  "Diagnosticos de estabilidad temporal descriptivos, dentro de entrenamiento.",
  "Sensibilidad a ponderacion y exclusion de binarias: experimentos posteriores",
  "que no seleccionaran hiperparametros con test.",
  "SALIDAS: Modelos/05_modelo_MFPCA_global.rds, Resultados/Tablas/05_*.csv",
  "SIGUIENTE: Paso 06, proyectar SIN REAJUSTE a calibracion/dataset04/test."
)
writeLines(reporte, file.path(rep, "05_informe_MFPCA_entrenamiento.txt"),
           useBytes = TRUE)

cat("\n=== BATADAL | PASO 05: MFPCA GLOBAL SOLO ENTRENAMIENTO ===\n")
cat("Dimension Y: ", nrow(Y), " dias x ", ncol(Y), " variables-hora\n", sep = "")
cat("Continuas: ", length(continuas), " | Binarias: ", length(binarias),
    " | Constantes excluidas: ", length(constantes), "\n", sep = "")
cat("\n=== DIMENSIONALIDAD Y VARIANZA ===\n")
cat("K seleccionado: ", kseleccionado, " / maximo ", kmax, "\n", sep = "")
cat("Varianza acumulada (%): ",
    round(100 * acumulada[[kseleccionado]], 4), "\n", sep = "")
cat("Objetivo del 90% alcanzado: ", logro_objetivo, "\n", sep = "")
cat("\n=== PONDERACIONES EXTREMAS (DIAGNOSTICO) ===\n")
print(utils::head(pesos_tab[order(-pesos_tab$factor_normalizacion),
                            c("variable", "clase", "varianza_integrada_entrenamiento",
                              "factor_normalizacion")], 8L), row.names = FALSE)
cat("\n=== SENSIBILIDAD A K: ENTRENAMIENTO ===\n")
print(sensibilidad, row.names = FALSE)
cat("\n=== ESTABILIDAD TEMPORAL INTERNA ===\n")
print(estabilidad, row.names = FALSE)
cat("\nPASO 05 FINALIZADO. Siguiente: Paso 06, proyeccion con modelo congelado.\n")
