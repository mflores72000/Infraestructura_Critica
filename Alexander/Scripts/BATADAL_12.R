# =============================================================================
# BATADAL | PASO 12 - SENSIBILIDAD DE PESOS Y RESOLUCION (POST-TEST)
# Secuencia: 00 -> ... -> 11 -> 11A -> 12
# Version: 2026-11-10
# =============================================================================
# PROPOSITO: contrastar tres VARIANTES EXPLORATORIAS, no sustituir originales:
#  A. MFPCA_V10: piso de varianza funcional = percentil 10 de TRAINING.
#  B. PCA_SD10: piso de SD de las 121 caracteristicas = p10 de TRAINING.
#  C. PCA_2DEC: redondear las 28 senales continuas a 2 decimales en TODOS los
#     grupos ANTES de generar las caracteristicas diarias, luego reentrenar PCA.
#  - A/B/C se definieron DESPUES de inspeccionar test: validacion NO ciega.
#  - Medias, SVD, pesos y K: solo 255 dias de entrenamiento.
#  - Umbrales SPE/T2: solo 110 dias de calibracion (orden k=106, alfa=.05).
#  - El test solo se proyecta DESPUES de guardar modelos/umbrales variantes.
#  - Etiquetas oficiales se abren DESPUES de guardar variantes y umbrales.
#  - No se cambia ni sobrescribe ningun archivo 00--11A.
#  - UNA alarma global por dia; no se generan alarmas horarias.
# =============================================================================
options(stringsAsFactors = FALSE)
raiz <- normalizePath(getwd(), winslash = '/', mustWork = TRUE)
proc <- file.path(raiz, 'Datos', 'Procesados')
mods <- file.path(raiz, 'Modelos')
tab <- file.path(raiz, 'Resultados', 'Tablas')
graf <- file.path(raiz, 'Resultados', 'Graficos')
reportes <- file.path(raiz, 'Resultados', 'Reportes')
for (carp in c(proc, mods, tab, graf, reportes))
  dir.create(carp, recursive = TRUE, showWarnings = FALSE)

md5 <- function(archivo) unname(as.character(tools::md5sum(archivo)))
fuentes <- c(
  cfg = file.path(raiz, 'Configuracion', '00_configuracion.rds'),
  meta = file.path(proc, '02_metadatos_matrices.rds'),
  man04 = file.path(proc, '04_manifiesto_representaciones.rds'),
  mfpca05 = file.path(mods, '05_modelo_MFPCA_global.rds'),
  manifest06 = file.path(proc, '06_manifiesto_proyeccion.rds'),
  reglas08 = file.path(mods, '08_reglas_umbrales_diarios.rds'),
  manifest08 = file.path(proc, '08_manifiesto_calibracion.rds'),
  etiquetas09 = file.path(proc, '09_etiquetas_diarias_test.rds'),
  metricas10 = file.path(tab, '10_metricas_diarias_test.csv'),
  modelo11 = file.path(mods, '11_modelo_PCA_convencional.rds'),
  reglas11 = file.path(mods, '11_reglas_PCA_convencional.rds'),
  manifest11 = file.path(proc, '11_manifiesto_comparacion_PCA.rds'),
  metricas11 = file.path(tab, '11_metricas_PCA_test.csv'),
  diagnostico11A = file.path(tab, '11A_resumen_SPE_por_grupo.csv'),
  contraste05 = file.path(tab,'05_contraste_ponderaciones_p10.csv'),
  train04 = file.path(proc, '04_matrices_representadas_entrenamiento.rds'),
  calib04 = file.path(proc, '04_matrices_representadas_calibracion.rds'),
  train02 = file.path(proc, '02_matrices_entrenamiento.rds'),
  calib02 = file.path(proc, '02_matrices_calibracion.rds'),
  train11 = file.path(proc, '11_scores_PCA_entrenamiento.rds'),
  calib11 = file.path(proc, '11_scores_PCA_calibracion.rds')
)
if (any(!file.exists(fuentes)))
  stop('Faltan entradas del proyecto:\n',
       paste(fuentes[!file.exists(fuentes)], collapse = '\n'))
hash_inicial <- vapply(fuentes, md5, character(1))
cfg <- readRDS(fuentes[['cfg']]); meta <- readRDS(fuentes[['meta']])
m04 <- readRDS(fuentes[['man04']]); m05 <- readRDS(fuentes[['mfpca05']])
man06 <- readRDS(fuentes[['manifest06']]); man08 <- readRDS(fuentes[['manifest08']])
reg08 <- readRDS(fuentes[['reglas08']]); m11 <- readRDS(fuentes[['modelo11']])
reg11 <- readRDS(fuentes[['reglas11']]); man11 <- readRDS(fuentes[['manifest11']])
if (!identical(normalizePath(cfg$raiz, winslash = '/', mustWork = TRUE), raiz) ||
    cfg$separacion$n_ajuste != 255L || cfg$separacion$n_calibracion != 110L ||
    isTRUE(cfg$separacion$seleccionar_con_test) ||
    isTRUE(cfg$evaluacion$generar_alarmas_horarias) ||
    !identical(as.character(m04$senales_MFPCA), as.character(m05$variables)) ||
    !identical(as.character(m05$variables), as.character(m11$orden_senales)) ||
    length(m05$variables) != 36L || length(m05$continuas) != 28L ||
    length(m05$binarias) != 8L || length(m05$constantes_excluidas) != 7L ||
    !isTRUE(m05$transformacion_fija) || m05$K != 29L ||
    m11$K != 25L || !isTRUE(man11$no_modifico_pasos_anteriores) ||
    !isTRUE(man11$evaluacion_retrospectiva_no_ciega) ||
    !isTRUE(reg08$sin_uso_test_para_umbrales) ||
    !identical(md5(fuentes[['mfpca05']]), as.character(man06$md5_modelo05)) ||
    !identical(md5(fuentes[['reglas08']]), as.character(man08$md5_reglas)) ||
    !identical(md5(fuentes[['modelo11']]), as.character(reg11$md5_modelo11)) ||
    !identical(md5(fuentes[['modelo11']]), as.character(man11$md5_modelo11)) ||
    !identical(md5(fuentes[['reglas11']]), as.character(man11$md5_reglas11)))
  stop('Continuidad 05/08/11 alterada; no ejecutar analisis de sensibilidad.')

ng <- c(entrenamiento = 255L, calibracion = 110L, dataset04 = 174L, test = 87L)
vars <- as.character(m05$variables)
horas <- sprintf('h%02d', 0:23)
validar_matrices <- function(x, grupo, tipo) {
  fecha <- as.character(meta$fechas[[grupo]])
  if (length(fecha) != ng[[grupo]] || anyDuplicated(fecha) ||
      !identical(names(x), as.character(m05$todas_variables)))
    stop('Numero u orden de variables/fechas erroneo: ', grupo, ' / ', tipo)
  for (v in vars) {
    M <- x[[v]]
    if (!is.matrix(M) || !is.numeric(M) ||
        !identical(dim(M), c(as.integer(ng[[grupo]]), 24L)) ||
        !identical(rownames(M), fecha) || !identical(colnames(M), horas) ||
        any(!is.finite(M)))
      stop('Matriz incorrecta: ', grupo, ' / ', v, ' / ', tipo)
  }
  invisible(TRUE)
}

calcular_orden <- function(x) {
  if (length(x) != 110L || any(!is.finite(x))) stop('Calibracion no valida.')
  sort(as.numeric(x))[[106L]]
}
metricas <- function(score, limite, verdad, nombre) {
  alarma <- as.integer(score > limite)
  TP <- sum(alarma == 1L & verdad == 1L)
  FP <- sum(alarma == 1L & verdad == 0L)
  TN <- sum(alarma == 0L & verdad == 0L)
  FN <- sum(alarma == 0L & verdad == 1L)
  if (TP + FN != 24L || TN + FP != 63L)
    stop('Matriz de confusion incoherente: ', nombre)
  positivos <- 24L; negativos <- 63L
  auc <- (sum(rank(score, ties.method = 'average')[verdad == 1L]) -
          positivos * (positivos + 1) / 2) / (positivos * negativos)
  orden <- order(-score)
  sc <- score[orden]; yy <- verdad[orden]
  ult <- which(!duplicated(sc, fromLast = TRUE))
  tpac <- cumsum(yy)[ult]; fpac <- cumsum(1L - yy)[ult]
  ap <- sum(diff(c(0, tpac / positivos)) * tpac / (tpac + fpac))
  data.frame(metodo = nombre, TP = TP, FP = FP, TN = TN, FN = FN,
             sensibilidad = TP / positivos, especificidad = TN / negativos,
             precision = if (TP + FP > 0) TP / (TP + FP) else 0,
             F1 = if (2 * TP + FP + FN > 0) 2 * TP / (2 * TP + FP + FN) else 0,
             ROC_AUC = as.numeric(auc), Average_Precision = as.numeric(ap),
             stringsAsFactors = FALSE)
}

# -----------------------------------------------------------------------------
# 12.A | MFPCA con varianzas truncadas al percentil 10 del TRAINING.
# Conserva las B-splines/Fourier, 36 senales y medias horarias del Paso 05.
# -----------------------------------------------------------------------------
x4train <- readRDS(fuentes[['train04']])
x4cal <- readRDS(fuentes[['calib04']])
validar_matrices(x4train, 'entrenamiento', 'representada')
validar_matrices(x4cal, 'calibracion', 'representada')
var05 <- m05$varianza_funcional_integrada
if (!identical(names(var05), vars) || any(var05 <= 0) ||
    !identical(names(m05$medias_horarias), vars))
  stop('Pesos originales del Paso 05 incompletos.')
piso_var <- as.numeric(stats::quantile(unname(var05), .10, names = FALSE, type = 7))
var12 <- pmax(unname(var05), piso_var)
names(var12) <- vars
c05 <- utils::read.csv(fuentes[['contraste05']],stringsAsFactors=FALSE)
if (nrow(c05)!=36L || !identical(as.character(c05$variable),vars) ||
    max(abs(c05$varianza_funcional_training-unname(var05)))>1e-10 ||
    max(abs(c05$varianza_efectiva_p10-unname(var12)))>1e-10 ||
    max(abs(c05$piso_p10_varianza_training-piso_var))>1e-10)
  stop('Paso 12: el piso p10 no reproduce exactamente el Paso 05.')
cat('VERIFICACION PESOS 05 -> 12: OK | truncadas: ',
    sum(c05$truncada_por_piso),'\n',sep='')
matriz_ponderada <- function(lista, grupo, var_efectiva) {
  validar_matrices(lista, grupo, 'representada')
  bloque <- lapply(vars, function(v) {
    M <- sweep(lista[[v]], 2L, unname(m05$medias_horarias[[v]]), '-')
    M <- M / sqrt(24 * var_efectiva[[v]])
    colnames(M) <- paste(v, horas, sep = '__')
    M
  })
  Y <- do.call(cbind, bloque)
  dimnames(Y) <- list(as.character(meta$fechas[[grupo]]),
                      as.character(m05$orden_columnas))
  if (any(!is.finite(Y)) || ncol(Y) != 864L) stop('Matriz MFPCA no valida.')
  Y
}
Y0 <- matriz_ponderada(x4train, 'entrenamiento', var05)
S0 <- Y0 %*% m05$cargas
E0 <- Y0 - S0 %*% t(m05$cargas)
if (max(abs(rowSums(E0^2) - as.numeric(m05$SPE_entrenamiento))) > 1e-7)
  stop('MFPCA original no reproducida: Paso 05.')
Ytrain <- matriz_ponderada(x4train, 'entrenamiento', var12)
sv12 <- svd(Ytrain, nu = 0L, nv = 50L)
e12 <- sv12$d^2 / 254
ac12 <- cumsum(e12 / sum(e12))
K12 <- which(ac12 >= .90)[1L]
if (is.na(K12) || K12 > 50L) K12 <- 50L
V12 <- sv12$v[, seq_len(K12), drop = FALSE]
rownames(V12) <- colnames(Ytrain)
colnames(V12) <- paste0('MFPC', seq_len(K12))
lambda12 <- e12[seq_len(K12)]
if (any(lambda12 <= 0) || max(abs(crossprod(V12) - diag(K12))) > 1e-6)
  stop('Descomposicion MFPCA variante incorrecta.')
proyectar_mf <- function(X, grupo) {
  Y <- matriz_ponderada(X, grupo, var12)
  C <- Y %*% V12
  E <- Y - C %*% t(V12)
  data.frame(fecha = as.character(meta$fechas[[grupo]]),
             T2 = as.numeric(rowSums(sweep(C^2, 2L, lambda12, '/'))),
             SPE = as.numeric(rowSums(E^2)))
}
mf_tr <- proyectar_mf(x4train, 'entrenamiento')
mf_ca <- proyectar_mf(x4cal, 'calibracion')
lim_mf <- vapply(mf_ca[c('T2','SPE')], calcular_orden, numeric(1))
modelo_mf <- list(escenario='MFPCA_V10', exploratorio_post_test=TRUE,
  n_train=255L, n_cal=110L, variables=vars, K=as.integer(K12),
  p10_varianza=piso_var, varianzas_originales=var05,
  varianzas_efectivas=var12, medias=m05$medias_horarias,
  cargas=V12, autovalores_retenidos=lambda12,
  varianza_acumulada=ac12[[K12]],
  md5_original05=md5(fuentes[['mfpca05']]))

# -----------------------------------------------------------------------------
# 12.B-C | PCA sobre estadisticas DIARIAS CRUDAS.
# NO utiliza representaciones de Paso 04 ni etiquetas en la seleccion.
# -----------------------------------------------------------------------------
extraer_feat <- function(lista, grupo, redondear_dos = FALSE) {
  validar_matrices(lista, grupo, 'cruda')
  z <- list()
  for (v in as.character(m11$orden_senales)) {
    M <- lista[[v]]
    if (v %in% m11$variables_continuas) {
      if (redondear_dos) M <- round(M, digits = 2L)
      mu <- rowMeans(M)
      z[[paste0(v, '__media')]] <- mu
      z[[paste0(v, '__desviacion')]] <- sqrt(rowSums((M - mu)^2) / 23)
      z[[paste0(v, '__minimo')]] <- apply(M, 1L, min)
      z[[paste0(v, '__maximo')]] <- apply(M, 1L, max)
    } else if (v %in% m11$variables_binarias) {
      if (!all(M %in% c(0, 1))) stop('Binaria no 0/1: ', v)
      z[[paste0(v, '__proporcion_1')]] <- rowMeans(M)
      z[[paste0(v, '__transiciones')]] <- rowSums(
        M[, 2:24, drop = FALSE] != M[, 1:23, drop = FALSE])
    } else stop('Senal fuera de tipos: ', v)
  }
  F <- do.call(cbind, z)
  rownames(F) <- as.character(meta$fechas[[grupo]])
  if (!identical(colnames(F), as.character(m11$nombres_caracteristicas_128)) ||
      ncol(F) != 128L || any(!is.finite(F)))
    stop('Caracteristicas no compatibles con Paso 11.')
  F
}
x2train <- readRDS(fuentes[['train02']]); x2cal <- readRDS(fuentes[['calib02']])
Ftr <- extraer_feat(x2train, 'entrenamiento', FALSE)
Fca <- extraer_feat(x2cal, 'calibracion', FALSE)
if (!identical(colnames(Ftr)[colnames(Ftr) %in% m11$caracteristicas_activas],
               as.character(m11$caracteristicas_activas)) ||
    max(abs(colMeans(Ftr)[m11$caracteristicas_activas] -
            m11$medias_caracteristicas)) > 1e-8)
  stop('Caracteristicas convencionales no reproducidas desde el Paso 11.')
check_original <- function(F, scores, grupo) {
  Z <- sweep(sweep(F[, m11$caracteristicas_activas, drop = FALSE],
                   2L, m11$medias_caracteristicas, '-'),
             2L, m11$desv_caracteristicas, '/')
  C <- Z %*% m11$cargas
  spe <- rowSums((Z - C %*% t(m11$cargas))^2)
  if (max(abs(spe - scores$SPE)) > 1e-8)
    stop('SPE PCA Paso 11 no reproducido: ', grupo)
}
check_original(Ftr, readRDS(fuentes[['train11']]), 'entrenamiento')
check_original(Fca, readRDS(fuentes[['calib11']]), 'calibracion')

ajustar_pca <- function(Ftrain, escenario, truncar_sd = FALSE) {
  media <- colMeans(Ftrain)
  sd0 <- apply(Ftrain, 2L, stats::sd)
  conservar <- is.finite(sd0) & sd0 > 1e-12
  if (sum(conservar) < 10L || any(!is.finite(media)))
    stop('Pocas caracteristicas de entrenamiento para: ', escenario)
  sd_real <- sd0[conservar]
  piso <- if (truncar_sd) as.numeric(stats::quantile(
    sd_real, .10, names = FALSE, type = 7)) else NA_real_
  escala <- if (truncar_sd) pmax(sd_real, piso) else sd_real
  z <- sweep(sweep(Ftrain[, conservar, drop = FALSE], 2L,
                   media[conservar], '-'), 2L, escala, '/')
  des <- svd(z, nu = 0L, nv = min(50L, ncol(z)))
  eigen <- des$d^2 / (nrow(z) - 1L)
  acumulada <- cumsum(eigen / sum(eigen))
  kk <- which(acumulada >= .90)[1L]
  kmax <- min(50L, ncol(z), sum(eigen > max(eigen) * 1e-10))
  if (is.na(kk) || kk > kmax) kk <- kmax
  V <- des$v[, seq_len(kk), drop = FALSE]
  rownames(V) <- colnames(z)
  list(escenario = escenario, exploratorio_post_test = TRUE,
       K = as.integer(kk), variables = colnames(z),
       medias = media[conservar], sd_training = sd_real,
       escalas_efectivas = escala, piso_sd = piso,
       nombre_128 = colnames(Ftrain), cargas = V,
       autovalores = eigen[seq_len(kk)],
       varianza_acumulada = acumulada[[kk]],
       n_caracteristicas_activas = ncol(z), n_train = 255L,
       n_cal = 110L, truncar_sd = truncar_sd)
}
proyectar_pca <- function(F, modelo, grupo) {
  if (!identical(colnames(F), as.character(modelo$nombre_128)))
    stop('Caracteristicas PCA desordenadas en ', grupo)
  z <- sweep(sweep(F[, modelo$variables, drop = FALSE],
                   2L, modelo$medias, '-'),
             2L, modelo$escalas_efectivas, '/')
  C <- z %*% modelo$cargas
  E <- z - C %*% t(modelo$cargas)
  data.frame(fecha = as.character(meta$fechas[[grupo]]),
             T2 = as.numeric(rowSums(sweep(C^2, 2L, modelo$autovalores, '/'))),
             SPE = as.numeric(rowSums(E^2)))
}
m_sd <- ajustar_pca(Ftr, 'PCA_SD10', truncar_sd = TRUE)
p_sd_tr <- proyectar_pca(Ftr, m_sd, 'entrenamiento')
p_sd_ca <- proyectar_pca(Fca, m_sd, 'calibracion')
lim_sd <- vapply(p_sd_ca[c('T2','SPE')], calcular_orden, numeric(1))

Ftr2 <- extraer_feat(x2train, 'entrenamiento', TRUE)
Fca2 <- extraer_feat(x2cal, 'calibracion', TRUE)
m_2dec <- ajustar_pca(Ftr2, 'PCA_2DEC', truncar_sd = FALSE)
p_2_tr <- proyectar_pca(Ftr2, m_2dec, 'entrenamiento')
p_2_ca <- proyectar_pca(Fca2, m_2dec, 'calibracion')
lim_2dec <- vapply(p_2_ca[c('T2','SPE')], calcular_orden, numeric(1))

# GUARDAR TODOS los modelos y umbrales ANTES de leer test o etiquetas oficiales.
modelos12 <- list(MFPCA_V10=modelo_mf, PCA_SD10=m_sd, PCA_2DEC=m_2dec)
limites12 <- list(MFPCA_V10=lim_mf, PCA_SD10=lim_sd, PCA_2DEC=lim_2dec)
arch_modelos <- file.path(mods, '12_modelos_sensibilidad_post_test.rds')
arch_reglas <- file.path(mods, '12_umbrales_sensibilidad_post_test.rds')
saveRDS(modelos12, arch_modelos, compress='xz')
saveRDS(list(escenarios=names(limites12), limites=limites12,
             n_cal=110L, alpha=.05, k=106L, comparador='>',
             variantes_disenadas_tras_observar_test=TRUE,
             sin_etiquetas_para_calibracion=TRUE),
        arch_reglas, compress='xz')
pretest <- list(
  etapa='SENSIBILIDAD_EXPLORATORIA_POST_TEST',
  fecha_congelacion=as.character(Sys.time()),
  md5_modelos=md5(arch_modelos), md5_reglas=md5(arch_reglas),
  md5_entradas=hash_inicial,
  variantes=c('MFPCA_V10','PCA_SD10','PCA_2DEC'),
  etiquetas_para_ajuste=FALSE, etiquetas_para_umbrales=FALSE,
  no_validacion_ciega=TRUE)
arch_pretest <- file.path(proc, '12_manifiesto_variantes_congeladas.rds')
saveRDS(pretest, arch_pretest, compress='xz')

# SOLO AHORA proyeccion en dataset04 y test (reglas previamente congeladas).
scenarios <- list(
  MFPCA_V10=list(train=mf_tr, calibracion=mf_ca),
  PCA_SD10=list(train=p_sd_tr, calibracion=p_sd_ca),
  PCA_2DEC=list(train=p_2_tr, calibracion=p_2_ca)
)
for (grupo in c('dataset04', 'test')) {
  archivo04 <- file.path(proc, paste0('04_matrices_representadas_',grupo,'.rds'))
  archivo02 <- file.path(proc, paste0('02_matrices_',grupo,'.rds'))
  if (!file.exists(archivo04) || !file.exists(archivo02))
    stop('Faltan matrices necesarias: ',grupo)
  x4 <- readRDS(archivo04); x2 <- readRDS(archivo02)
  scenarios$MFPCA_V10[[grupo]] <- proyectar_mf(x4, grupo)
  scenarios$PCA_SD10[[grupo]] <- proyectar_pca(
    extraer_feat(x2, grupo, FALSE), m_sd, grupo)
  scenarios$PCA_2DEC[[grupo]] <- proyectar_pca(
    extraer_feat(x2, grupo, TRUE), m_2dec, grupo)
}

# Verificaciones por grupo/escenario; guardar resultados solo bajo prefijo 12.
for (esc in names(scenarios)) {
  for (grupo in c('train','calibracion','dataset04','test')) {
    zz <- scenarios[[esc]][[grupo]]
    nesp <- if (grupo == 'train') 255L else ng[[grupo]]
    if (nrow(zz) != nesp || any(!is.finite(zz$SPE)) ||
        any(!is.finite(zz$T2)) || any(zz$SPE < -1e-8))
      stop('Scores de sensibilidad incorrectos: ',esc,' / ',grupo)
    zz$alarma_SPE <- as.integer(zz$SPE > limites12[[esc]][['SPE']])
    zz$alarma_T2 <- as.integer(zz$T2 > limites12[[esc]][['T2']])
    scenarios[[esc]][[grupo]] <- zz
    if (grupo == 'calibracion' && sum(zz$alarma_SPE) > 4L)
      stop('Calibracion SPE con mas de 4 excedencias: ',esc)
    utils::write.csv(zz, file.path(tab,
      paste0('12_scores_',esc,'_',grupo,'.csv')), row.names=FALSE)
  }
}

# AHORA Y SOLO AHORA se leen etiquetas del Paso 09 para evaluacion descriptiva.
y <- readRDS(fuentes[['etiquetas09']])
if (nrow(y) != 87L || sum(as.integer(y$ATT_FLAG_dia)) != 24L ||
    sum(as.integer(y$ATT_FLAG_dia) == 0L) != 63L ||
    !identical(as.character(y$fecha), as.character(meta$fechas$test)))
  stop('Etiquetas test incompatibles con el Paso 09.')
verdad <- as.integer(y$ATT_FLAG_dia)
variantes <- do.call(rbind, lapply(names(scenarios), function(esc) {
  d <- scenarios[[esc]]$test
  rbind(metricas(d$SPE,limites12[[esc]][['SPE']],verdad,
                 paste0(esc,'_SPE')),
        metricas(d$T2,limites12[[esc]][['T2']],verdad,
                 paste0(esc,'_T2')))
}))
ref10 <- utils::read.csv(fuentes[['metricas10']], stringsAsFactors=FALSE)
ref11 <- utils::read.csv(fuentes[['metricas11']], stringsAsFactors=FALSE)
if (!all(c('SPE','T2') %in% ref10$metodo) ||
    !all(c('PCA_SPE','PCA_T2') %in% ref11$metodo))
  stop('Resultados originales 10/11 sin indicadores esperados.')
cols <- c('metodo','TP','FP','TN','FN','sensibilidad','especificidad',
          'precision','F1','ROC_AUC','Average_Precision')
comparacion <- rbind(
  transform(ref10[ref10$metodo %in% c('SPE','T2'),cols],
            metodo=paste0('MFPCA_ORIGINAL_',metodo)),
  ref11[ref11$metodo %in% c('PCA_SPE','PCA_T2'),cols],
  variantes[,cols]
)
rownames(comparacion) <- NULL

parametros <- do.call(rbind, lapply(names(modelos12), function(nm) {
  m <- modelos12[[nm]]
  data.frame(escenario=nm,K=m$K,
    varianza_acumulada_pct=round(m$varianza_acumulada*100,5),
    variables_o_caracteristicas=if (nm=='MFPCA_V10') 36L else m$n_caracteristicas_activas,
    piso_10pct=if (nm=='MFPCA_V10') m$p10_varianza else m$piso_sd,
    tipo_piso=if (nm=='MFPCA_V10') 'varianza_funcional'
               else if (nm=='PCA_SD10') 'SD_caracteristica' else 'sin_piso',
    fuentes_solo_entrenamiento=TRUE,
    prueba_post_test_exploratoria=TRUE)
}))
umbrales_df <- do.call(rbind, lapply(names(limites12), function(nm)
  data.frame(escenario=nm, indicador=names(limites12[[nm]]),
             k=106L, n_calibracion=110L, umbral=unname(limites12[[nm]]))))

# Descripcion de la magnitud de P_J280 en las variantes; no imputar datos.
carac <- 'P_J280__minimo'
inspeccion <- data.frame(
  diagnostico=c('SD_original_P_J280_minimo','piso_SD_10pct',
                'SD_efectiva_PCA_SD10','varianza_funcional_P_J280',
                'piso_varianza_funcional_10pct','varianza_efectiva_MFPCA_V10'),
  valor=c(as.numeric(m11$desv_caracteristicas[[carac]]),m_sd$piso_sd,
          as.numeric(m_sd$escalas_efectivas[[carac]]),
          as.numeric(var05[['P_J280']]),piso_var,
          as.numeric(var12[['P_J280']]))
)

# Los diagramas son puramente exploratorios; el test ya fue estudiado.
png(file.path(graf,'12_sensibilidad_SPE_F1_especificidad.png'),
    width=1220,height=720,res=130)
sp <- comparacion[grepl('SPE$',comparacion$metodo),,drop=FALSE]
metricplot <- rbind(F1=sp$F1, Especificidad=sp$especificidad)
colnames(metricplot) <- sp$metodo
par(mar=c(11,4,4,1))
barplot(metricplot,beside=TRUE,las=2,ylim=c(0,1),
  ylab='Proporcion',main='BATADAL: sensibilidad exploratoria de SPE',
  legend.text=rownames(metricplot),args.legend=list(x='topright',bty='n'))
dev.off()

utils::write.csv(comparacion,file.path(tab,'12_comparacion_sensibilidad.csv'),row.names=FALSE)
utils::write.csv(parametros,file.path(tab,'12_parametros_escenarios.csv'),row.names=FALSE)
utils::write.csv(umbrales_df,file.path(tab,'12_umbrales_escenarios.csv'),row.names=FALSE)
utils::write.csv(inspeccion,file.path(tab,'12_pesos_escala_P_J280.csv'),row.names=FALSE)

# Solo comprobar huellas de entradas anteriores; NO sobrescribir 00--11A.
hash_final <- vapply(fuentes, md5, character(1))
if (!identical(hash_inicial, hash_final))
  stop('Se ha modificado una entrada de pasos anteriores: verificar.')
manifest12 <- list(
  paso=12L, tipo='POST_TEST_SENSIBILIDAD_EXPLORATORIA',
  fuentes_md5=hash_inicial, md5_modelos=md5(arch_modelos),
  md5_umbrales=md5(arch_reglas), md5_pretest=md5(arch_pretest),
  etiquetas_para_entrenar=FALSE, etiquetas_para_calibrar=FALSE,
  result_test_no_ciego=TRUE, no_sustituye_resultados_originales=TRUE,
  n_dias=c(entrenamiento=255L,calibracion=110L,dataset04=174L,test=87L))
saveRDS(manifest12,file.path(proc,'12_manifiesto_sensibilidad.rds'),compress='xz')
reporte <- c(
  'BATADAL | PASO 12 | SENSIBILIDAD POST-TEST EXPLORATORIA',
  paste('Fecha:',Sys.time()),
  'Se conservaron intactos los archivos de los Pasos 00-11A.',
  'Variantes disenadas despues de conocer resultados del test: NO VALIDACION CIEGA.',
  'En MFPCA_V10 se truncaron varianzas funcionales al percentil 10 de training.',
  'En PCA_SD10 se truncaron SD de caracteristicas al percentil 10 de training.',
  'En PCA_2DEC se redondearon 28 senales continuas a 2 decimales,',
  'por igual, en entrenamiento, calibracion y test, ANTES de calcular estadisticos.',
  'No se ajustaron modelos ni limites usando etiquetas de test.',
  'Los tres experimentos son sensibilidades motivadas por el examen de test.',
  'No afirmar superioridad prospectiva ni seleccionar la mejor variante por F1.',
  'Las 7 variables constantes siguen fuera; 8 binarias quedan como 0/1.',
  'Resultados = alarmas DIARIAS, sin localizacion de horas o causas.',
  '', 'PARAMETROS:',capture.output(print(parametros,row.names=FALSE)),
  '', 'COMPARACION RETROSPECTIVA:',capture.output(print(comparacion,row.names=FALSE)),
  '', 'P_J280:',capture.output(print(inspeccion,row.names=FALSE))
)
writeLines(reporte,file.path(reportes,'12_informe_sensibilidad.txt'),useBytes=TRUE)

cat('\n=== CONTROL DE CONTINUIDAD PASO 11A -> 12 ===\n')
cat('Huellas 05/08/11 verificadas y fuentes originales sin cambios: TRUE\n')
cat('SPE original de pasos 05 y 11 reproducido.\n')
cat('Las variantes se congelaron ANTES de leer test/etiquetas en este script.\n')
cat('\n=== PARAMETROS DE SENSIBILIDAD ===\n')
print(parametros,row.names=FALSE,digits=6)
cat('\n=== CAMBIOS DE ESCALA P_J280 ===\n')
print(inspeccion,row.names=FALSE,digits=7)
cat('\n=== COMPARACION RETROSPECTIVA DE SPE Y T2 ===\n')
print(comparacion,row.names=FALSE,digits=5)
cat('\n=== UMBRALES SOLO CALIBRACION ===\n')
print(umbrales_df,row.names=FALSE,digits=7)
cat('\nPASO 12 FINALIZADO: EXPLORATORIO; no se alteraron resultados originales.\n')
