# =============================================================================
# BATADAL | PASO 11 - PCA CONVENCIONAL DE REFERENCIA: RESUMENES DIARIOS
# Continuidad: 00 -> 01 -> 02 -> 03 -> 04 -> 05 -> 06 -> 07 -> 08 -> 09 -> 10 -> 11
# Version: 2026-11-10
# =============================================================================
# OBJETIVO: comparar la MFPCA funcional con una PCA convencional sobre
# estadisticos DIARIOS calculados directamente de los registros CRUDOS:
#   28 continuas: media, desviacion estandar, minimo, maximo (4 por senal)
#    8 binarias: proporcion de horas en 1 y cambios entre horas consecutivas
#    7 constantes en entrenamiento: excluidas de este comparador tambien.
# Total teorico: 128 caracteristicas; quitar SOLO las constantes en training.
#
# PRINCIPIOS:
# - Clasificacion de sensores, medias/SD, cargas y K: SOLO 255 dias training.
# - Calibracion empirica alpha=0.05: SOLO 110 dias normales, k=106.
# - Se guardan modelo y umbrales ANTES de abrir dataset04 o test.
# - Etiquetas test: SOLO para evaluacion, DESPUES de congelar el modelo.
# - La comparacion principal PREFIJADA es MFPCA-SPE vs PCA-SPE.
# - PCA-T2 y PCA-M (maximo de dos puntuaciones robustas) complementarios.
# - NO sustituye/reescribe modelos, tablas, alarmas ni ficheros 00-10.
# - Ningun resultado puede demostrar por si mismo generalizacion prospectiva:
#   test ya habia sido inspeccionado en exploraciones anteriores.
# =============================================================================
options(stringsAsFactors = FALSE)
raiz <- normalizePath(getwd(), winslash = '/', mustWork = TRUE)
proc <- file.path(raiz, 'Datos', 'Procesados')
mods <- file.path(raiz, 'Modelos')
tab <- file.path(raiz, 'Resultados', 'Tablas')
graf <- file.path(raiz, 'Resultados', 'Graficos')
rep_dir <- file.path(raiz, 'Resultados', 'Reportes')
for (dd in c(proc, mods, tab, graf, rep_dir))
  dir.create(dd, recursive = TRUE, showWarnings = FALSE)

rutas <- c(
  config = file.path(raiz, 'Configuracion', '00_configuracion.rds'),
  meta02 = file.path(proc, '02_metadatos_matrices.rds'),
  manifiesto04 = file.path(proc, '04_manifiesto_representaciones.rds'),
  modelo05 = file.path(mods, '05_modelo_MFPCA_global.rds'),
  manifiesto06 = file.path(proc, '06_manifiesto_proyeccion.rds'),
  train = file.path(proc, '02_matrices_entrenamiento.rds'),
  calib = file.path(proc, '02_matrices_calibracion.rds'),
  reglas08 = file.path(mods, '08_reglas_umbrales_diarios.rds'),
  manifest08 = file.path(proc, '08_manifiesto_calibracion.rds'),
  alarmas08 = file.path(proc, '08_alarmas_test.rds'),
  etiquetas09 = file.path(proc, '09_etiquetas_diarias_test.rds'),
  manifest09 = file.path(proc, '09_manifiesto_etiquetas.rds'),
  metricas10 = file.path(tab, '10_metricas_diarias_test.csv'),
  roc10 = file.path(tab, '10_puntos_ROC.csv'),
  pr10 = file.path(tab, '10_puntos_Precision_Recall.csv'),
  manifest10 = file.path(proc, '10_manifiesto_evaluacion.rds')
)
if (any(!file.exists(rutas)))
  stop('Faltan entradas de pasos previos:\n',
       paste(rutas[!file.exists(rutas)], collapse = '\n'))
md5 <- function(p) unname(as.character(tools::md5sum(p)))
cfg <- readRDS(rutas[['config']])
meta <- readRDS(rutas[['meta02']])
m04 <- readRDS(rutas[['manifiesto04']])
m05 <- readRDS(rutas[['modelo05']])
man06 <- readRDS(rutas[['manifiesto06']])
reg08 <- readRDS(rutas[['reglas08']])
man08 <- readRDS(rutas[['manifest08']])
man09 <- readRDS(rutas[['manifest09']])
man10 <- readRDS(rutas[['manifest10']])

# Control criptografico antes de entrenar: no se permitira comparar versiones
# mezcladas del modelo principal, umbrales y etiquetas reconstruidas.
if (!identical(normalizePath(cfg$raiz, winslash = '/', mustWork = TRUE), raiz) ||
    cfg$separacion$n_ajuste != 255L || cfg$separacion$n_calibracion != 110L ||
    !identical(cfg$datos$horas, 0:23) ||
    isTRUE(cfg$separacion$seleccionar_con_test) ||
    isTRUE(cfg$evaluacion$generar_alarmas_horarias) ||
    m05$K != 29L || length(m05$variables) != 36L ||
    !isTRUE(m05$transformacion_fija) ||
    !isTRUE(reg08$sin_uso_test_para_umbrales) ||
    !isTRUE(reg08$sin_etiquetas) ||
    !isTRUE(man10$no_reajuste) ||
    !isTRUE(man10$evaluacion_retrospectiva_no_ciega))
  stop('Protocolo 00-10 modificado: revisar antes de continuar.')
if (!identical(md5(rutas[['modelo05']]), as.character(man06$md5_modelo05)) ||
    !identical(md5(rutas[['reglas08']]), as.character(man08$md5_reglas)) ||
    !identical(md5(rutas[['reglas08']]), as.character(man10$md5_entrada_reglas08)) ||
    !identical(md5(rutas[['alarmas08']]), as.character(man10$md5_entrada_alarmas08)) ||
    !identical(md5(rutas[['etiquetas09']]), as.character(man10$md5_entrada_etiquetas09)) ||
    !identical(md5(rutas[['etiquetas09']]), as.character(man09$md5_etiquetas)))
  stop('Huellas de los Pasos 05/08/09/10 no coinciden. Detener.')
ref_10 <- man10$md5_salidas
ix_10 <- which(basename(names(ref_10)) == '10_metricas_diarias_test.csv')
if (length(ix_10) != 1L ||
    !identical(md5(rutas[['metricas10']]), as.character(unname(ref_10[[ix_10]]))))
  stop('Las metricas funcionales del Paso 10 cambiaron.')
for (nm in c('roc10','pr10')) {
  ix <- which(basename(names(ref_10)) == basename(rutas[[nm]]))
  if (length(ix) != 1L ||
      !identical(md5(rutas[[nm]]), as.character(unname(ref_10[[ix]]))))
    stop('Las curvas funcionales del Paso 10 cambiaron: ',nm)
}

variables <- as.character(meta$variables)
continuas <- as.character(m04$continuas)
binarias <- as.character(m04$binarias)
constantes <- as.character(m04$constantes)
activas <- as.character(m04$senales_MFPCA)
if (length(variables) != 43L || length(continuas) != 28L ||
    length(binarias) != 8L || length(constantes) != 7L ||
    !identical(activas, variables[variables %in% c(continuas, binarias)]) ||
    !identical(activas, as.character(m05$variables)) ||
    !identical(as.character(m04$variables), variables) ||
    'ATT_FLAG' %in% variables)
  stop('Clasificacion de senales incompatible con los Pasos 02/04/05.')
ndias <- c(entrenamiento = 255L, calibracion = 110L,
           dataset04 = 174L, test = 87L)
horas <- sprintf('h%02d', 0:23)
validar_matrices <- function(lista, grupo) {
  fechas <- as.character(meta$fechas[[grupo]])
  n <- ndias[[grupo]]
  if (length(fechas) != n || anyDuplicated(fechas) ||
      !identical(names(lista), variables))
    stop('Variable, orden o fecha inconsistente en ', grupo)
  for (v in variables) {
    X <- lista[[v]]
    if (!is.matrix(X) || !is.numeric(X) ||
        !identical(dim(X), c(as.integer(n), 24L)) ||
        !identical(rownames(X), fechas) ||
        !identical(colnames(X), horas) ||
        any(!is.finite(X)))
      stop('Matriz cruda invalida: ', grupo, ' / ', v)
  }
  invisible(fechas)
}

# Cada caracteristica resume un DIA completo, sin suavizado funcional.
# La desviacion estandar es muestral, con divisor 23.
extraer_caracteristicas <- function(lista, grupo) {
  fechas <- validar_matrices(lista, grupo)
  datos <- list()
  for (v in activas) {
    X <- lista[[v]]
    if (v %in% continuas) {
      media <- rowMeans(X)
      desv <- sqrt(rowSums((X - media)^2) / 23)
      datos[[paste0(v, '__media')]] <- media
      datos[[paste0(v, '__desviacion')]] <- desv
      datos[[paste0(v, '__minimo')]] <- apply(X, 1L, min)
      datos[[paste0(v, '__maximo')]] <- apply(X, 1L, max)
    } else if (v %in% binarias) {
      if (!all(X %in% c(0, 1)))
        stop('Senal binaria con valores distintos de 0/1: ', grupo, ' / ', v)
      datos[[paste0(v, '__proporcion_1')]] <- rowMeans(X)
      datos[[paste0(v, '__transiciones')]] <- rowSums(
        X[, 2:24, drop = FALSE] != X[, 1:23, drop = FALSE])
    } else {
      stop('Senal activa sin tipo: ', v)
    }
  }
  M <- do.call(cbind, datos)
  rownames(M) <- fechas
  if (!is.matrix(M) || !is.numeric(M) ||
      !identical(dim(M), c(as.integer(ndias[[grupo]]), 128L)) ||
      any(!is.finite(M)) || anyDuplicated(colnames(M)))
    stop('Matriz de caracteristicas invalida para ', grupo)
  M
}

# PASO 11.1: ajustar SOLO CON ENTRENAMIENTO.
train_raw <- readRDS(rutas[['train']])
Ftrain <- extraer_caracteristicas(train_raw, 'entrenamiento')
medias <- colMeans(Ftrain)
desv <- apply(Ftrain, 2L, stats::sd)
# Se eliminan exclusivamente caracteristicas SIN variacion durante training.
# No se eliminan por evaluacion supervisada ni por varianza de test.
activas_feat <- is.finite(desv) & desv > 1e-12
if (!all(is.finite(medias)) || sum(activas_feat) < 10L)
  stop('Desviaciones estandar de caracteristicas de training invalidas.')
nombres_act <- colnames(Ftrain)[activas_feat]
nombres_excl <- colnames(Ftrain)[!activas_feat]
Ztrain <- sweep(sweep(Ftrain[, activas_feat, drop = FALSE],
                      2L, medias[activas_feat], '-'),
                2L, desv[activas_feat], '/')
if (max(abs(colMeans(Ztrain))) > 1e-8 || any(!is.finite(Ztrain)))
  stop('Error de centrado/escalado de la PCA de referencia.')

sv <- svd(Ztrain, nu = 0L, nv = min(50L, ncol(Ztrain), 254L))
eigen <- sv$d^2 / 254
rango <- sum(eigen > max(eigen) * 1e-10)
kmax <- min(as.integer(cfg$mfpca$max_componentes), rango,
            ncol(Ztrain), 254L)
objetivo <- as.numeric(cfg$mfpca$varianza_objetivo)
if (length(objetivo) != 1L || abs(objetivo - 0.90) > 1e-12 ||
    length(kmax) != 1L || kmax < 1L || kmax > ncol(sv$v))
  stop('Parametros de PCA de referencia invalidos.')
acumulada <- cumsum(eigen / sum(eigen))
k_obj <- which(acumulada >= objetivo)
K <- if (length(k_obj) && k_obj[1L] <= kmax) k_obj[1L] else kmax
V <- sv$v[, seq_len(K), drop = FALSE]
rownames(V) <- nombres_act
colnames(V) <- paste0('PC', seq_len(K))
lambda <- eigen[seq_len(K)]
if (any(lambda <= 0) || !identical(colnames(Ztrain), rownames(V)))
  stop('Cargas PCA o autovalores inconsistentes.')
modelo11 <- list(
  paso = 11L, version = '2026-11-10', metodo = 'PCA_convencional_estadisticos_diarios',
  tipo_entrada = '02_matrices_crudas_sin_suavizado',
  variables_continuas = continuas, variables_binarias = binarias,
  variables_constantes_excluidas = constantes, orden_senales = activas,
  n_entrenamiento = 255L, n_calibracion = 110L,
  fechas_entrenamiento = as.character(meta$fechas$entrenamiento),
  nombres_caracteristicas_128 = colnames(Ftrain),
  caracteristicas_activas = nombres_act,
  caracteristicas_sin_variacion = nombres_excl,
  medias_caracteristicas = medias[activas_feat],
  desv_caracteristicas = desv[activas_feat],
  K = as.integer(K), kmax = as.integer(kmax), objetivo_varianza = objetivo,
  varianza_acumulada = acumulada, autovalores = eigen,
  cargas = V, autovalores_retenidos = lambda,
  parametros_elegidos_solo_entrenamiento = TRUE,
  sin_etiquetas_en_ajuste = TRUE,
  sin_test_en_ajuste = TRUE,
  md5_entrada02_entrenamiento = md5(rutas[['train']]),
  md5_referencia_05 = md5(rutas[['modelo05']])
)
archivo_modelo <- file.path(mods, '11_modelo_PCA_convencional.rds')
saveRDS(modelo11, archivo_modelo, compress = 'xz')

proyectar <- function(F, fechas, modelo) {
  if (!identical(colnames(F), modelo$nombres_caracteristicas_128) ||
      !identical(rownames(F), fechas))
    stop('Caracteristicas o fechas incompatibles con modelo congelado.')
  Z <- sweep(sweep(F[, modelo$caracteristicas_activas, drop = FALSE],
                   2L, modelo$medias_caracteristicas, '-'),
             2L, modelo$desv_caracteristicas, '/')
  C <- Z %*% modelo$cargas
  E <- Z - C %*% t(modelo$cargas)
  T2 <- rowSums(sweep(C^2, 2L, modelo$autovalores_retenidos, '/'))
  SPE <- rowSums(E^2)
  if (any(!is.finite(c(T2, SPE))) || any(c(T2, SPE) < -1e-8))
    stop('Scores de PCA no validos.')
  data.frame(fecha = fechas, T2 = as.numeric(T2),
             SPE = as.numeric(pmax(0, SPE)), stringsAsFactors = FALSE)
}
train <- proyectar(Ftrain, as.character(meta$fechas$entrenamiento), modelo11)
# Prueba algebraica de SPE en training: la suma de varianzas residuales.
SPE_teorico <- (sum(eigen) - sum(lambda)) * 254 / 255
if (abs(mean(train$SPE) - SPE_teorico) > 1e-5)
  stop('SPE medio no coincide con varianza residual de la PCA.')

# PASO 11.2: calibracion SOLO con 110 dias, sin etiquetas.
cal_raw <- readRDS(rutas[['calib']])
Fcal <- extraer_caracteristicas(cal_raw, 'calibracion')
cal <- proyectar(Fcal, as.character(meta$fechas$calibracion), modelo11)
mediana_train <- vapply(train[c('T2','SPE')], stats::median, numeric(1))
IQR_train <- vapply(train[c('T2','SPE')], stats::IQR, numeric(1))
if (any(!is.finite(IQR_train)) || any(IQR_train <= 0))
  stop('IQR de training no positivo para score combinado de referencia.')
combinar <- function(tabla) {
  a <- (tabla$T2 - mediana_train[['T2']]) / IQR_train[['T2']]
  b <- (tabla$SPE - mediana_train[['SPE']]) / IQR_train[['SPE']]
  pmax(a, b)
}
train$M <- combinar(train)
cal$M <- combinar(cal)
alpha <- as.numeric(cfg$calibracion$alpha_individual)
if (length(alpha) != 1L || abs(alpha - 0.05) > 1e-12)
  stop('Alpha distinto del 5% definido en Pasos anteriores.')
n_cal <- nrow(cal)
kcal <- as.integer(ceiling((n_cal + 1L) * (1 - alpha)))
if (n_cal != 110L || kcal != 106L)
  stop('Estadistico de orden no coincide con Paso 08: n=110 y k=106.')
limites <- vapply(cal[c('T2','SPE','M')], function(v) {
  sort(as.numeric(v))[[kcal]]
}, numeric(1))
if (any(!is.finite(limites)) || any(limites <= 0 & names(limites) != 'M'))
  stop('Umbral PCA convencional no finito.')
metodos <- c(T2='PCA_T2', SPE='PCA_SPE', M='PCA_M_conjunto')
reglas11 <- list(
  metodo = 'PCA_convencional_resumenes_diarios', K = as.integer(K),
  n_entrenamiento = 255L, n_calibracion = 110L,
  alpha = alpha, rango_k = kcal, comparador = '>',
  umbrales = limites, mediana_entrenamiento = mediana_train,
  IQR_entrenamiento = IQR_train, etiquetas_utilizadas = FALSE,
  uso_test_para_umbrales = FALSE,
  alcance = 'UNA alarma global por dia',
  comparacion_principal_predefinida = 'PCA_SPE frente a MFPCA_SPE',
  md5_modelo11 = md5(archivo_modelo),
  md5_reglas_funcionales08 = md5(rutas[['reglas08']])
)
archivo_reglas <- file.path(mods, '11_reglas_PCA_convencional.rds')
saveRDS(reglas11, archivo_reglas, compress = 'xz')

# Hasta ESTE PUNTO no se ha abierto test, dataset04 ni etiquetas.
# Congelamos modelo + umbrales antes de cualquier evaluacion retrospectiva.
registro_pretest <- list(
  estado = 'CONGELADO_ANTES_DE_EVALUACION',
  md5_modelo = md5(archivo_modelo), md5_reglas = md5(archivo_reglas),
  md5_training = md5(rutas[['train']]), md5_calibracion = md5(rutas[['calib']]),
  K = as.integer(K), umbrales = limites,
  indicador_primario = 'PCA_SPE',
  sin_etiquetas_en_ajuste = TRUE, sin_test_en_ajuste = TRUE)
archivo_pretest <- file.path(proc, '11_manifiesto_congelacion_pretest.rds')
saveRDS(registro_pretest, archivo_pretest, compress = 'xz')

# PASO 11.3: proyectar grupos restantes SIN reentrenamiento ni recalibracion.
calcular_alarmas <- function(z) {
  z$alarma_T2 <- as.integer(z$T2 > limites[['T2']])
  z$alarma_SPE <- as.integer(z$SPE > limites[['SPE']])
  z$alarma_M <- as.integer(z$M > limites[['M']])
  z
}
train <- calcular_alarmas(train)
cal <- calcular_alarmas(cal)
if (any(colSums(cal[c('alarma_T2','alarma_SPE','alarma_M')]) > 4L))
  stop('Frecuencia de calibracion imposible para umbral de orden 106.')
# A partir de aqui se permite proyectar dataset04/test; NO modificar reglas.
otros <- list()
for (grupo in c('dataset04','test')) {
  archivo <- file.path(proc, paste0('02_matrices_', grupo, '.rds'))
  if (!file.exists(archivo)) stop('Faltan matrices crudas: ', archivo)
  F <- extraer_caracteristicas(readRDS(archivo), grupo)
  z <- proyectar(F, as.character(meta$fechas[[grupo]]), modelo11)
  z$M <- combinar(z)
  otros[[grupo]] <- calcular_alarmas(z)
}
conjuntos <- c(list(entrenamiento = train, calibracion = cal), otros)
for (grupo in names(conjuntos)) {
  z <- conjuntos[[grupo]]
  if (nrow(z) != ndias[[grupo]] || anyNA(z) ||
      !identical(as.character(z$fecha), as.character(meta$fechas[[grupo]])))
    stop('Dimension o fecha erronea en salida: ', grupo)
  saveRDS(z, file.path(proc, paste0('11_scores_PCA_',grupo,'.rds')), compress='xz')
  utils::write.csv(z, file.path(tab,paste0('11_scores_PCA_',grupo,'.csv')),
                   row.names=FALSE)
}

# PASO 11.4: evaluar retrospectivamente SOLO AHORA contra etiquetas Paso 09.
y <- readRDS(rutas[['etiquetas09']])
if (nrow(y) != 87L ||
    !identical(as.character(y$fecha),as.character(otros$test$fecha)) ||
    sum(as.integer(y$ATT_FLAG_dia)) != 24L ||
    sum(as.integer(y$ATT_FLAG_dia) == 0L) != 63L ||
    sum(as.integer(y$horas_ataque)) != 407L ||
    !identical(md5(rutas[['etiquetas09']]),as.character(man09$md5_etiquetas)))
  stop('Etiquetas de test incompatibles con Paso 09.')
verdad <- as.integer(y$ATT_FLAG_dia)
tab_func <- utils::read.csv(rutas[['metricas10']], stringsAsFactors=FALSE)
if (!all(c('metodo','TP','FP','TN','FN','F1','ROC_AUC','Average_Precision') %in%
         names(tab_func)) ||
    !all(c('SPE','M_conjunto') %in% tab_func$metodo))
  stop('Tabla funcional del Paso 10 con columnas o metodos inesperados.')

# AUC por Mann-Whitney y AP agrupando empates (misma convencion que Paso 10).
calcular_curvas <- function(score, verdad, metodo) {
  if (any(!is.finite(score)) || length(score) != length(verdad))
    stop('Score invalido: ', metodo)
  np <- sum(verdad == 1L); nn <- sum(verdad == 0L)
  auc <- (sum(rank(score, ties.method='average')[verdad == 1L]) -
          np * (np + 1) / 2) / (np * nn)
  ii <- order(-score)
  s <- as.numeric(score[ii]); t <- verdad[ii]
  ultimo <- which(!duplicated(s, fromLast=TRUE))
  tp <- cumsum(t)[ultimo]; fp <- cumsum(1L-t)[ultimo]
  recall <- tp/np; precision <- tp/(tp+fp)
  ap <- sum(diff(c(0,recall)) * precision)
  list(AUC=as.numeric(auc), AP=as.numeric(ap),
       ROC=data.frame(metodo=metodo,FPR=c(0,fp/nn),TPR=c(0,recall)),
       PR=data.frame(metodo=metodo,recall=c(0,recall),
                     precision=c(1,precision)))
}
calcular_metricas <- function(score, pred, metodo) {
  TP <- sum(pred==1L & verdad==1L); FP <- sum(pred==1L & verdad==0L)
  TN <- sum(pred==0L & verdad==0L); FN <- sum(pred==0L & verdad==1L)
  if (TP+FN!=24L || TN+FP!=63L) stop('Matriz erronea: ',metodo)
  roc <- calcular_curvas(score,verdad,metodo)
  precision <- if(TP+FP>0L) TP/(TP+FP) else 0
  data.frame(metodo=metodo, n_dias=87L, TP=TP,FP=FP,TN=TN,FN=FN,
    sensibilidad=TP/24, especificidad=TN/63, precision=precision,
    F1=if(2L*TP+FP+FN>0L) 2*TP/(2*TP+FP+FN) else 0,
    ROC_AUC=roc$AUC, Average_Precision=roc$AP)
}
test <- otros$test
res11 <- do.call(rbind, list(
  calcular_metricas(test$T2,test$alarma_T2,'PCA_T2'),
  calcular_metricas(test$SPE,test$alarma_SPE,'PCA_SPE'),
  calcular_metricas(test$M,test$alarma_M,'PCA_M_conjunto')))
rownames(res11) <- NULL
# Curvas ROC/PR de los tres indicadores PCA, para anexar graficos comparables.
curvas_baseline <- list(
  PCA_T2=calcular_curvas(test$T2,verdad,'PCA_T2'),
  PCA_SPE=calcular_curvas(test$SPE,verdad,'PCA_SPE'),
  PCA_M_conjunto=calcular_curvas(test$M,verdad,'PCA_M_conjunto')
)
roc_baseline <- do.call(rbind,lapply(curvas_baseline,`[[`,'ROC'))
pr_baseline <- do.call(rbind,lapply(curvas_baseline,`[[`,'PR'))
rownames(roc_baseline) <- rownames(pr_baseline) <- NULL
principal <- rbind(
  data.frame(metodo='MFPCA_SPE', tab_func[tab_func$metodo=='SPE',
     c('n_dias','TP','FP','TN','FN','sensibilidad','especificidad',
       'precision','F1','ROC_AUC','Average_Precision')]),
  res11[res11$metodo=='PCA_SPE',,drop=FALSE],
  data.frame(metodo='MFPCA_M', tab_func[tab_func$metodo=='M_conjunto',
     c('n_dias','TP','FP','TN','FN','sensibilidad','especificidad',
       'precision','F1','ROC_AUC','Average_Precision')]),
  res11[res11$metodo=='PCA_M_conjunto',,drop=FALSE]
)
rownames(principal) <- NULL

# Cobertura de ataques reconstruidos; una o mas alarmas en el episodio.
ids <- strsplit(as.character(y$IDs_ataque), ';', fixed=TRUE)
eventos <- do.call(rbind, lapply(c('PCA_T2','PCA_SPE','PCA_M_conjunto'), function(m) {
  alarma <- switch(m, PCA_T2=test$alarma_T2,
                   PCA_SPE=test$alarma_SPE, PCA_M_conjunto=test$alarma_M)
  do.call(rbind, lapply(8:14,function(id) {
    ix <- which(vapply(ids,function(z) as.character(id) %in% z,logical(1)))
    if (!length(ix)) stop('Episodio sin fechas: ',id)
    data.frame(metodo=m, ID_ataque=id, dias_afectados=length(ix),
      dias_con_alarma=sum(alarma[ix]),
      episodio_detectado=as.integer(any(alarma[ix] == 1L)))
  }))
}))
cobertura <- aggregate(episodio_detectado ~ metodo, data=eventos,
                     FUN=sum)
names(cobertura)[2L] <- 'episodios_detectados_de_7'

# Exportar evidencia para tutor, incluyendo comparacion sin seleccion en test.
utils::write.csv(data.frame(caracteristica=colnames(Ftrain),
    media_entrenamiento=as.numeric(medias),
    desv_entrenamiento=as.numeric(desv),
    incluida_en_PCA=as.logical(activas_feat)),
  file.path(tab,'11_caracteristicas_pca.csv'),row.names=FALSE)
utils::write.csv(data.frame(componente=seq_along(eigen),autovalor=eigen,
    varianza_explicada=eigen/sum(eigen),varianza_acumulada=acumulada),
  file.path(tab,'11_pca_autovalores.csv'),row.names=FALSE)
utils::write.csv(data.frame(indicador=names(limites),umbral=as.numeric(limites),
    alpha=alpha,n_calibracion=n_cal,orden_k=kcal),
  file.path(tab,'11_umbrales_PCA.csv'),row.names=FALSE)
utils::write.csv(res11,file.path(tab,'11_metricas_PCA_test.csv'),row.names=FALSE)
utils::write.csv(principal,file.path(tab,'11_comparacion_MFPCA_vs_PCA.csv'),
                 row.names=FALSE)
utils::write.csv(eventos,file.path(tab,'11_cobertura_PCA_por_episodio.csv'),
                 row.names=FALSE)
utils::write.csv(cobertura,file.path(tab,'11_resumen_cobertura_PCA.csv'),
                 row.names=FALSE)
utils::write.csv(roc_baseline,file.path(tab,'11_puntos_ROC_PCA.csv'),row.names=FALSE)
utils::write.csv(pr_baseline,file.path(tab,'11_puntos_PR_PCA.csv'),row.names=FALSE)

# Comparar ROC/PR de SPE convencional frente a SPE funcional, sin reestimar.
roc_func <- utils::read.csv(rutas[['roc10']],stringsAsFactors=FALSE)
pr_func <- utils::read.csv(rutas[['pr10']],stringsAsFactors=FALSE)
if (!all(c('metodo','FPR','TPR') %in% names(roc_func)) ||
    !all(c('metodo','recall','precision') %in% names(pr_func)) ||
    !any(roc_func$metodo == 'SPE') || !any(pr_func$metodo == 'SPE'))
  stop('Los puntos ROC/PR de SPE funcional no tienen su estructura esperada.')
roc_f <- roc_func[roc_func$metodo=='SPE',,drop=FALSE]
pr_f <- pr_func[pr_func$metodo=='SPE',,drop=FALSE]
roc_b <- roc_baseline[roc_baseline$metodo=='PCA_SPE',,drop=FALSE]
pr_b <- pr_baseline[pr_baseline$metodo=='PCA_SPE',,drop=FALSE]

# Graficos base R, sin dependencias nuevas.
png(file.path(graf,'11_varianza_acumulada_PCA.png'),width=1150,height=720,res=125)
plot(seq_along(acumulada),100*acumulada,type='l',lwd=2,
  xlab='Numero de componentes PCA',ylab='Varianza acumulada (%)',
  main='Referencia convencional: varianza PCA (255 dias)')
abline(h=90,lty=2,col='gray40'); abline(v=K,lty=3,col='gray40')
text(K,92,paste0('K=',K),pos=4,cex=.9); dev.off()

png(file.path(graf,'11_PCA_SPE_calibracion.png'),width=1150,height=720,res=125)
plot(cal$SPE,type='l',lwd=1.6,xlab='Dia de calibracion (110)',
  ylab='SPE PCA convencional',main='PCA convencional: umbral calibrado sin test')
abline(h=limites[['SPE']],lty=2,col='firebrick',lwd=2); dev.off()

png(file.path(graf,'11_PCA_SPE_test.png'),width=1150,height=720,res=125)
plot(test$SPE,type='l',lwd=1.5,xlab='Dia de test (87)',
  ylab='SPE PCA convencional',main='Test retrospectivo: PCA convencional y umbral fijo')
abline(h=limites[['SPE']],lty=2,col='firebrick',lwd=2)
points(which(verdad==1L),test$SPE[verdad==1L],pch=16,col='navy',cex=.8)
legend('topright',legend=c('SPE convencional','Umbral calibrado','Dia con ataque'),
       lty=c(1,2,NA),pch=c(NA,NA,16),col=c('black','firebrick','navy'),bty='n')
dev.off()

png(file.path(graf,'11_ROC_SPE_funcional_vs_convencional.png'),width=1150,height=720,res=125)
plot(roc_f$FPR,roc_f$TPR,type='l',lwd=2,col='navy',
  xlim=c(0,1),ylim=c(0,1),xlab='1 - Especificidad',ylab='Sensibilidad',
  main='BATADAL test: ROC de SPE funcional y convencional')
lines(roc_b$FPR,roc_b$TPR,lwd=2,col='darkorange3')
abline(a=0,b=1,lty=3,col='gray50')
legend('bottomright',legend=c('MFPCA-SPE','PCA-SPE'),
       lty=1,lwd=2,col=c('navy','darkorange3'),bty='n');dev.off()

png(file.path(graf,'11_PR_SPE_funcional_vs_convencional.png'),width=1150,height=720,res=125)
plot(pr_f$recall,pr_f$precision,type='l',lwd=2,col='navy',
  xlim=c(0,1),ylim=c(0,1),xlab='Sensibilidad (recall)',ylab='Precision',
  main='BATADAL test: curvas precision-recall de SPE')
lines(pr_b$recall,pr_b$precision,lwd=2,col='darkorange3')
legend('bottomleft',legend=c('MFPCA-SPE','PCA-SPE'),
       lty=1,lwd=2,col=c('navy','darkorange3'),bty='n');dev.off()

png(file.path(graf,'11_comparacion_SPE_F1_ROC_AP.png'),width=1150,height=720,res=125)
val <- rbind(F1=principal$F1[1:2],ROC_AUC=principal$ROC_AUC[1:2],
             AP=principal$Average_Precision[1:2])
colnames(val)<-c('MFPCA-SPE','PCA-SPE')
barplot(val,beside=TRUE,ylim=c(0,1),xlab='Comparacion retrospectiva por dia',
        ylab='Valor',main='Comparacion prefijada: MFPCA-SPE frente a PCA-SPE',
        legend.text=rownames(val),args.legend=list(x='topright',bty='n'))
dev.off()

informe <- c(
  'BATADAL | PASO 11 | PCA CONVENCIONAL DE REFERENCIA',
  paste('Fecha de ejecucion:',Sys.time()),
  'Continuidad 00-10 comprobada mediante metadatos y huellas digitales.',
  'Datos crudos del Paso 02: dias por filas, 24 horas por columnas.',
  '28 senales continuas: media, SD muestral, minimo, maximo diarios.',
  '8 binarias: proporcion de horas en estado 1 y numero de transiciones.',
  '7 constantes en training excluidas de ambos enfoques principales.',
  paste('Caracteristicas totales:',ncol(Ftrain)),
  paste('Caracteristicas activas:',length(nombres_act)),
  paste('Caracteristicas constantes eliminadas:',length(nombres_excl)),
  paste('PCA retenida K:',K),
  paste('Varianza acumulada:',round(acumulada[K]*100,4),'%'),
  'Se utilizo la misma particion: train 255 / cal 110 / test 87.',
  'La calibracion de PCA usa el estadistico de orden 106 de 110 (alpha=0.05).',
  'Se guardaron modelo y reglas ANTES de leer test o etiquetas de ataque.',
  'Comparacion primaria PREFIJADA: MFPCA-SPE versus PCA-SPE.',
  'PCA-T2 y PCA-M son comparaciones secundarias; no escoger por test.',
  'PCA-M = max de 2 scores escalados por IQR de training;',
  'MFPCA-M = max de 3 scores e incluye FM; NO son combinaciones identicas.',
  'Matrices de confusion y AUC/AP se calculan SOLO de las 87 etiquetas diarias.',
  'Las metricas de test son RETROSPECTIVAS Y NO CIEGAS.',
  'No hay alarmas horarias, busqueda de sensor causal ni generalizacion demostrada.',
  'P10: sensibilidad exploratoria posterior prevista en Paso 12; no modifica comparacion original.',
  'PENDIENTE: variabilidad de estimaciones, autocorrelacion y posibles cambios de regimen.',
  'No se sobrescribio ningun archivo del Paso 00 al Paso 10.',
  '', 'RESULTADO PCA TEST:',
  capture.output(print(res11,row.names=FALSE)),
  '', 'COMPARACION PRINCIPAL:',
  capture.output(print(principal[1:2,],row.names=FALSE))
)
writeLines(informe,file.path(rep_dir,'11_informe_PCA_comparacion.txt'),useBytes=TRUE)
manifest11 <- list(paso=11L, n_ajuste=255L, n_calibracion=110L, n_test=87L,
  K=as.integer(K), md5_modelo11=md5(archivo_modelo),
  md5_reglas11=md5(archivo_reglas),
  md5_congelacion_pretest=md5(archivo_pretest),
  md5_metricas10=md5(rutas[['metricas10']]),
  no_modifico_pasos_anteriores=TRUE,
  evaluacion_retrospectiva_no_ciega=TRUE,
  comparacion_primaria='MFPCA-SPE vs PCA-SPE')
saveRDS(manifest11,file.path(proc,'11_manifiesto_comparacion_PCA.rds'),compress='xz')

cat('\n=== CONTROL DE CONTINUIDAD PASO 10 -> 11 ===\n')
cat('Huellas 05/08/09/10 verificadas. Ningun archivo de esos pasos fue modificado.\n')
cat('Mismas particiones: entrenamiento=255, calibracion=110, dataset04=174, test=87.\n')
cat('\n=== CARACTERISTICAS DE PCA CONVENCIONAL ===\n')
cat('Iniciales: ',ncol(Ftrain),' | activas: ',length(nombres_act),
    ' | sin variacion: ',length(nombres_excl),'\n',sep='')
cat('K=',K,' | varianza acumulada (%)=',round(100*acumulada[K],4),'\n',sep='')
cat('\n=== UMBRALES PCA SOLO CALIBRACION ===\n')
print(data.frame(indicador=names(limites),k=kcal,umbral=as.numeric(limites)),
      row.names=FALSE,digits=7)
cat('\n=== METRICAS PCA CONVENCIONAL TEST ===\n')
print(res11,row.names=FALSE,digits=5)
cat('\n=== COMPARACION PRINCIPAL: MFPCA-SPE VS PCA-SPE ===\n')
print(principal[1:2,],row.names=FALSE,digits=5)
cat('\n=== COBERTURA PCA POR EPISODIOS ===\n')
print(cobertura,row.names=FALSE)
cat('\nPASO 11 FINALIZADO. Pendiente: sensibilidad de pesos y analisis robustez.\n')
