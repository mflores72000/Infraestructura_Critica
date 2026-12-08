# BATADAL Paso 12B: ablacion de binarias y comparacion FM (POST-TEST)
# Ajuste: 255 dias, calibracion: 110 dias; test solo para evaluar.
# NO reemplaza los resultados originales. UNA alarma por dia.
options(stringsAsFactors=FALSE)
raiz <- normalizePath(getwd(),winslash='/',mustWork=TRUE)
proc <- file.path(raiz,'Datos','Procesados')
mods <- file.path(raiz,'Modelos'); tab <- file.path(raiz,'Resultados','Tablas')
for(p in c(mods,tab))dir.create(p,recursive=TRUE,showWarnings=FALSE)
entrada <- c(modelo05=file.path(mods,'05_modelo_MFPCA_global.rds'),
  meta=file.path(proc,'02_metadatos_matrices.rds'),
  training=file.path(proc,'04_matrices_representadas_entrenamiento.rds'),
  calibracion=file.path(proc,'04_matrices_representadas_calibracion.rds'),
  test=file.path(proc,'04_matrices_representadas_test.rds'),
  FMcal=file.path(proc,'07_profundidad_FM_calibracion.rds'),
  FMtest=file.path(proc,'07_profundidad_FM_test.rds'),
  etiquetas=file.path(proc,'09_etiquetas_diarias_test.rds'),
  metricas=file.path(tab,'10_metricas_diarias_test.csv'))
if(any(!file.exists(entrada)))stop('Faltan entradas 12B: ',paste(names(entrada)[!file.exists(entrada)],collapse=', '))
md5 <- function(x)unname(as.character(tools::md5sum(x)))
hashes <- vapply(entrada,md5,character(1))
m05 <- readRDS(entrada[['modelo05']]);meta <- readRDS(entrada[['meta']])
vars <- as.character(m05$continuas)
if(length(vars)!=28L || length(m05$binarias)!=8L)stop('Clasificacion de senales invalida.')
crear <- function(lista,grupo) {
  f <- as.character(meta$fechas[[grupo]])
  bloques <- lapply(vars,function(v){
    X <- lista[[v]]
    if(!is.matrix(X) || !identical(dim(X),c(as.integer(length(f)),24L)) ||
       !identical(rownames(X),f) || any(!is.finite(X)))
      stop('Matriz de ',grupo,' incorrecta para ',v)
    Y <- sweep(X,2L,unname(m05$medias_horarias[[v]]),'-') /
      sqrt(24 * as.numeric(m05$varianza_funcional_integrada[[v]]))
    colnames(Y) <- paste0(v,'__',sprintf('h%02d',0:23))
    Y
  })
  Y <- do.call(cbind,bloques);rownames(Y) <- f;Y
}
Ytr <- crear(readRDS(entrada[['training']]),'entrenamiento')
Ycal <- crear(readRDS(entrada[['calibracion']]),'calibracion')
if(nrow(Ytr)!=255L || nrow(Ycal)!=110L || ncol(Ytr)!=672L ||
   max(abs(colMeans(Ytr)))>1e-8)stop('Dimension o centrado 12B incorrecto.')
sv <- svd(Ytr,nu=0L,nv=50L)
lambda <- sv$d^2/254
# Mantener el criterio del comparador del proyecto: 90 % de la traza
# estimada mediante las primeras 50 direcciones, como en Paso 05.
cum <- cumsum(lambda/sum(lambda))
K <- which(cum>=.90)[1L];if(is.na(K))K<-50L
V <- sv$v[,seq_len(K),drop=FALSE]
proyectar <- function(Y){
 Z <- Y%*%V
 data.frame(fecha=rownames(Y),
  T2=as.numeric(rowSums(sweep(Z^2,2L,lambda[seq_len(K)],'/'))),
  SPE=as.numeric(rowSums((Y-Z%*%t(V))^2)))
}
cal <- proyectar(Ycal)
limites <- c(SPE=sort(cal$SPE)[[106L]],T2=sort(cal$T2)[[106L]])
fmcal <- readRDS(entrada[['FMcal']]);fmtest <- readRDS(entrada[['FMtest']])
lim_fm <- c(FM_minimo=sort(fmcal$score_FM_minimo)[[106L]],
            FM_mediana=sort(fmcal$score_FM_mediana)[[106L]])
# Congelacion ANTES de leer test y sus etiquetas.
modelo12B <- list(nombre='MFPCA_28_continuas_sin_binarias',
  K=as.integer(K),varianza_acumulada=cum[[K]],cargas=V,
  lambda=lambda[seq_len(K)],variables=vars,
  n_train=255L,n_cal=110L,post_test_exploratorio=TRUE)
saveRDS(modelo12B,file.path(mods,'12B_modelo_ablacion.rds'),compress='xz')
saveRDS(list(umbral=limites,umbral_FM=lim_fm,orden_calibracion=106L,
  post_test_exploratorio=TRUE),file.path(mods,'12B_umbrales_ablacion_FM.rds'))
# Evaluacion retrospectiva, no supervisada en el ajuste.
te <- proyectar(crear(readRDS(entrada[['test']]),'test'))
y <- readRDS(entrada[['etiquetas']])
if(!identical(as.character(te$fecha),as.character(y$fecha)) || nrow(y)!=87L ||
   sum(y$ATT_FLAG_dia)!=24L)stop('Etiquetas 12B desalineadas.')
verdad <- as.integer(y$ATT_FLAG_dia)
medir <- function(nombre,score,umbral) {
  pred <- as.integer(score>umbral)
  TP <- sum(pred==1L & verdad==1L);FP <- sum(pred==1L & verdad==0L)
  TN <- sum(pred==0L & verdad==0L);FN <- sum(pred==0L & verdad==1L)
  n1 <- 24L;n0 <- 63L
  rocs <- (sum(rank(score,ties.method='average')[verdad==1L])-
           n1*(n1+1)/2)/(n1*n0)
  inds <- order(-score);ys <- verdad[inds];ss <- score[inds]
  fin <- which(!duplicated(ss,fromLast=TRUE))
  tps <- cumsum(ys)[fin]
  ap <- sum(diff(c(0,tps/n1))*tps/fin)
  data.frame(metodo=nombre,TP=TP,FP=FP,TN=TN,FN=FN,
   sensibilidad=TP/n1,especificidad=TN/n0,
   precision=if(TP+FP>0)TP/(TP+FP) else 0,
   F1=if(2*TP+FP+FN>0)2*TP/(2*TP+FP+FN) else 0,
   ROC_AUC=rocs,Average_Precision=ap,
   estatus='EXPLORATORIO_POST_TEST',stringsAsFactors=FALSE)
}
if(!identical(as.character(fmtest$fechas),as.character(te$fecha)))
 stop('Fechas profundidad test desalineadas.')
res <- rbind(medir('MFPCA_SIN_BINARIAS_SPE',te$SPE,limites[['SPE']]),
 medir('FM_MINIMO',fmtest$score_FM_minimo,lim_fm[['FM_minimo']]),
 medir('FM_MEDIANA',fmtest$score_FM_mediana,lim_fm[['FM_mediana']]))
base <- utils::read.csv(entrada[['metricas']],stringsAsFactors=FALSE)
for(nm in c('SPE','FM')) {
 z <- base[base$metodo==nm,c('metodo','TP','FP','TN','FN','sensibilidad',
  'especificidad','precision','F1','ROC_AUC','Average_Precision'),drop=FALSE]
 if(nrow(z)!=1L)stop('Falta referencia de ',nm)
 z$metodo <- if(nm=='SPE')'MFPCA_ORIGINAL_SPE' else 'FM_MEDIA_ORIGINAL'
 z$estatus <- 'ORIGINAL_RETROSPECTIVO'
 res <- rbind(res,z)
}
if(nrow(res)!=5L || any(res$TP+res$FP+res$TN+res$FN!=87L))
 stop('Resultados 12B incoherentes.')
utils::write.csv(res,file.path(tab,'12B_ablacion_binarias_agregacion_FM.csv'),row.names=FALSE)
utils::write.csv(data.frame(fecha=te$fecha,verdad=verdad,
 SPE_sin_binarias=te$SPE,
 alarma_sin_binarias=as.integer(te$SPE>limites[['SPE']]),
 FM_minimo=fmtest$score_FM_minimo,
 alarma_FM_minimo=as.integer(fmtest$score_FM_minimo>lim_fm[['FM_minimo']]),
 FM_mediana=fmtest$score_FM_mediana,
 alarma_FM_mediana=as.integer(fmtest$score_FM_mediana>lim_fm[['FM_mediana']])),
 file.path(tab,'12B_predicciones_test_EXPLORATORIO.csv'),row.names=FALSE)
if(!identical(hashes,vapply(entrada,md5,character(1))))
  stop('Alguna fuente historica cambio durante el Paso 12B.')
saveRDS(list(paso='12B',fuentes_md5=hashes,exploratorio_post_test=TRUE,
  etiquetas_solo_evaluacion=TRUE),file.path(proc,'12B_manifiesto_exploratorio.rds'))
cat('PASO 12B OK. Ablacion sin binarias y FM minimo/mediana: POST-TEST.\n')
print(res,row.names=FALSE,digits=5)
