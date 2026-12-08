# =============================================================================
# BATADAL | PASO 13 - COMPARACION PAREADA Y ROBUSTEZ TEMPORAL POST-TEST
# Secuencia: 00 -> ... -> 11 -> 11A -> 12 -> 13
# Version: 2026-11-10
# =============================================================================
# PROPOSITO
# (1) Reproducir sin reajuste las 5 versiones de SPE ya evaluadas.
# (2) Verificar orden de fechas, huellas, umbrales y metricas publicadas.
# (3) Cuantificar incertidumbre EXPLORATORIA con bootstrap circular de bloques
#     de dias, remuestreando conjuntamente etiquetas y predicciones.
# (4) Comparar diferencias PAREADAS de F1, sensibilidad, especificidad,
#     ROC-AUC y Average Precision: nunca elegir con test un nuevo modelo.
# (5) Resumir los siete episodios oficiales y documentar las limitaciones.
#
# NO lee senales para transformar, NO reentrena, NO recalibra, NO modifica
# salidas 00-12, NO genera alarmas horarias, NO es validacion independiente.
# El bootstrap por bloques no corrige el uso anterior de test para plantear
# variantes ni garantiza inferencia nominal con solo 7 episodios.
# =============================================================================
options(stringsAsFactors = FALSE)
raiz <- normalizePath(getwd(), winslash = '/', mustWork = TRUE)
proc <- file.path(raiz, 'Datos', 'Procesados')
mods <- file.path(raiz, 'Modelos')
tab  <- file.path(raiz, 'Resultados', 'Tablas')
graf <- file.path(raiz, 'Resultados', 'Graficos')
repd <- file.path(raiz, 'Resultados', 'Reportes')
for (carpeta in c(proc, mods, tab, graf, repd))
  dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)

md5 <- function(p) unname(as.character(tools::md5sum(p)))
rutas <- c(
  cfg=file.path(raiz, 'Configuracion', '00_configuracion.rds'),
  meta=file.path(proc, '02_metadatos_matrices.rds'),
  mfpca05=file.path(mods, '05_modelo_MFPCA_global.rds'),
  reglas08=file.path(mods, '08_reglas_umbrales_diarios.rds'),
  ref08_test=file.path(proc, '08_alarmas_test.rds'),
  ref08_cal=file.path(proc, '08_alarmas_calibracion.rds'),
  etiquetas09=file.path(proc, '09_etiquetas_diarias_test.rds'),
  met10=file.path(tab, '10_metricas_diarias_test.csv'),
  modelo11=file.path(mods, '11_modelo_PCA_convencional.rds'),
  reglas11=file.path(mods, '11_reglas_PCA_convencional.rds'),
  ref11_test=file.path(proc, '11_scores_PCA_test.rds'),
  ref11_cal=file.path(proc, '11_scores_PCA_calibracion.rds'),
  met11=file.path(tab, '11_metricas_PCA_test.csv'),
  comp12=file.path(tab, '12_comparacion_sensibilidad.csv'),
  modelo12=file.path(mods, '12_modelos_sensibilidad_post_test.rds'),
  reglas12=file.path(mods, '12_umbrales_sensibilidad_post_test.rds'),
  manifest12=file.path(proc, '12_manifiesto_sensibilidad.rds'),
  MFPCA_V10_test=file.path(tab, '12_scores_MFPCA_V10_test.csv'),
  PCA_SD10_test=file.path(tab, '12_scores_PCA_SD10_test.csv'),
  PCA_2DEC_test=file.path(tab, '12_scores_PCA_2DEC_test.csv'),
  MFPCA_V10_cal=file.path(tab, '12_scores_MFPCA_V10_calibracion.csv'),
  PCA_SD10_cal=file.path(tab, '12_scores_PCA_SD10_calibracion.csv'),
  PCA_2DEC_cal=file.path(tab, '12_scores_PCA_2DEC_calibracion.csv')
)
if (any(!file.exists(rutas))) stop('Faltan entradas:\n',
  paste(rutas[!file.exists(rutas)], collapse='\n'))
hashes_entrada <- vapply(rutas, md5, character(1))
cfg <- readRDS(rutas[['cfg']]); meta <- readRDS(rutas[['meta']])
m05 <- readRDS(rutas[['mfpca05']]); reg08 <- readRDS(rutas[['reglas08']])
reg11 <- readRDS(rutas[['reglas11']]); mod11 <- readRDS(rutas[['modelo11']])
reg12 <- readRDS(rutas[['reglas12']]); man12 <- readRDS(rutas[['manifest12']])
mod12 <- readRDS(rutas[['modelo12']])

if (!identical(normalizePath(cfg$raiz, winslash='/', mustWork=TRUE), raiz) ||
    cfg$separacion$n_ajuste != 255L || cfg$separacion$n_calibracion != 110L ||
    isTRUE(cfg$evaluacion$generar_alarmas_horarias) ||
    as.integer(m05$K) != 29L || as.integer(mod11$K) != 25L ||
    !isTRUE(reg08$sin_uso_test_para_umbrales) ||
    !isTRUE(man12$result_test_no_ciego) ||
    !isTRUE(man12$no_sustituye_resultados_originales) ||
    !isTRUE(reg12$variantes_disenadas_tras_observar_test) ||
    !identical(as.character(man12$md5_modelos), md5(rutas[['modelo12']])) ||
    !identical(as.character(man12$md5_umbrales), md5(rutas[['reglas12']])) ||
    !identical(as.character(reg11$md5_modelo11),md5(rutas[['modelo11']])))
  stop('Continuidad o naturaleza exploratoria del Paso 12 inconsistente.')

# Contrastar huellas de las fuentes que el Paso 12 archivo explicitamente.
comprobar_huella <- function(entrada_12, ruta_nueva) {
  h <- man12$fuentes_md5[[entrada_12]]
  if (length(h)!=1L || is.na(h) || !identical(as.character(h), md5(ruta_nueva)))
    stop('Una fuente del Paso 12 cambio: ', entrada_12)
}
comprobar_huella('mfpca05', rutas[['mfpca05']])
comprobar_huella('reglas08', rutas[['reglas08']])
comprobar_huella('modelo11', rutas[['modelo11']])
comprobar_huella('reglas11', rutas[['reglas11']])
comprobar_huella('etiquetas09', rutas[['etiquetas09']])
comprobar_huella('metricas10', rutas[['met10']])
comprobar_huella('metricas11', rutas[['met11']])

if (!identical(sort(names(reg12$limites)),
               sort(c('MFPCA_V10','PCA_SD10','PCA_2DEC'))) ||
    !identical(sort(names(mod12)),sort(names(reg12$limites))))
  stop('Las tres variantes del Paso 12 no coinciden.')

# Fechas y verdad reconstruida son INAMOVIBLES en la comparacion diaria.
y <- readRDS(rutas[['etiquetas09']])
if (nrow(y)!=87L || sum(as.integer(y$ATT_FLAG_dia))!=24L ||
    sum(as.integer(y$ATT_FLAG_dia)==0L)!=63L ||
    sum(as.integer(y$horas_ataque))!=407L ||
    !identical(as.character(y$fecha),as.character(meta$fechas$test)) ||
    anyDuplicated(as.character(y$fecha)))
  stop('Etiquetas o fechas de test incompatibles con el Paso 09.')
verdad <- as.integer(y$ATT_FLAG_dia)

um08 <- reg08$umbrales$umbral[
  reg08$umbrales$indicador=='SPE' &
  reg08$umbrales$regla=='individual_05']
um11 <- unname(reg11$umbrales[['SPE']])
if (length(um08)!=1L || length(um11)!=1L ||
    any(!is.finite(c(um08,um11))))
  stop('Umbrales SPE originales no disponibles.')

# Cada metodo: score continuo + alarma binaria; ninguna alarma es recalibrada.
leer_escenario <- function(nombre, grupo) {
  ruta <- rutas[[paste0(nombre,'_',grupo)]]
  x <- utils::read.csv(ruta, stringsAsFactors=FALSE, check.names=FALSE)
  fechas <- as.character(meta$fechas[[if (grupo=='cal') 'calibracion' else 'test']])
  if (nrow(x)!=length(fechas) || !identical(as.character(x$fecha),fechas) ||
      any(!is.finite(x$SPE)) || !all(x$alarma_SPE %in% 0:1))
    stop('Fechas, SPE o alarmas incorrectas: ',nombre,'/',grupo)
  x
}
z08 <- readRDS(rutas[['ref08_test']]); z08cal <- readRDS(rutas[['ref08_cal']])
z11 <- readRDS(rutas[['ref11_test']]); z11cal <- readRDS(rutas[['ref11_cal']])
if (!identical(as.character(z08$fecha),as.character(y$fecha)) ||
    !identical(as.character(z11$fecha),as.character(y$fecha)) ||
    !identical(as.character(z08cal$fecha),as.character(meta$fechas$calibracion)) ||
    !identical(as.character(z11cal$fecha),as.character(meta$fechas$calibracion)))
  stop('Las fechas de los Pasos 08/11 no coinciden con la auditoria.')

metodos <- c('MFPCA_ORIGINAL_SPE','MFPCA_V10_SPE', 'PCA_SPE',
             'PCA_SD10_SPE','PCA_2DEC_SPE')
P <- data.frame(fecha=as.character(y$fecha),verdad=verdad,
                IDs_ataque=as.character(y$IDs_ataque),stringsAsFactors=FALSE)
scores <- matrix(NA_real_, nrow=87L,ncol=length(metodos),
                 dimnames=list(P$fecha,metodos))
alarmas <- matrix(NA_integer_,nrow=87L,ncol=length(metodos),
                  dimnames=list(P$fecha,metodos))
limites <- c(MFPCA_ORIGINAL_SPE=as.numeric(um08),
             MFPCA_V10_SPE=as.numeric(reg12$limites[['MFPCA_V10']][['SPE']]),
             PCA_SPE=as.numeric(um11),
             PCA_SD10_SPE=as.numeric(reg12$limites[['PCA_SD10']][['SPE']]),
             PCA_2DEC_SPE=as.numeric(reg12$limites[['PCA_2DEC']][['SPE']]))
if (!identical(names(limites),metodos) || any(!is.finite(limites)))
  stop('Limites de los cinco metodos faltantes.')
scores[,'MFPCA_ORIGINAL_SPE'] <- as.numeric(z08$SPE)
alarmas[,'MFPCA_ORIGINAL_SPE'] <- as.integer(z08$alarma_SPE_05)
scores[,'PCA_SPE'] <- as.numeric(z11$SPE)
alarmas[,'PCA_SPE'] <- as.integer(z11$alarma_SPE)
for (esc in names(reg12$limites)) {
  x <- leer_escenario(esc,'test')
  met <- paste0(esc,'_SPE')
  scores[,met] <- as.numeric(x$SPE)
  alarmas[,met] <- as.integer(x$alarma_SPE)
}
if (anyNA(scores) || anyNA(alarmas) ||
    !identical(unname(alarmas),unname((scores >
             matrix(rep(limites,each=87L),nrow=87L)) * 1L)))
  stop('La comparacion no reproduce los umbrales congelados.')

# Confirmar las frecuencias de calibracion. Se usan SOLO para AUDITAR.
calibraciones <- c(
  MFPCA_ORIGINAL_SPE=sum(as.integer(z08cal$alarma_SPE_05)),
  MFPCA_V10_SPE=sum(leer_escenario('MFPCA_V10','cal')$alarma_SPE),
  PCA_SPE=sum(as.integer(z11cal$alarma_SPE)),
  PCA_SD10_SPE=sum(leer_escenario('PCA_SD10','cal')$alarma_SPE),
  PCA_2DEC_SPE=sum(leer_escenario('PCA_2DEC','cal')$alarma_SPE))
if (any(calibraciones<0) || any(calibraciones>4L))
  stop('Alguna calibracion supera 4 excedencias entre 110 dias.')
calibracion_df <- data.frame(
  metodo=metodos,umbral=unname(limites),n_dias=110L,
  alarmas_calibracion=unname(calibraciones),
  tasa_empirica=unname(calibraciones)/110,
  stringsAsFactors=FALSE)

# Funciones de evaluacion sin nuevos ajustes.
medir <- function(y0, p0, s0) {
  npos <- sum(y0==1L); nneg <- sum(y0==0L)
  TP <- sum(y0==1L & p0==1L); FP <- sum(y0==0L & p0==1L)
  TN <- sum(y0==0L & p0==0L); FN <- sum(y0==1L & p0==0L)
  if (npos==0L || nneg==0L) return(c(
    sensibilidad=NA_real_,especificidad=NA_real_,precision=NA_real_,
    F1=NA_real_,ROC_AUC=NA_real_,Average_Precision=NA_real_))
  orden <- order(-s0)
  ss <- s0[orden]; yy <- y0[orden]
  ultimo <- which(!duplicated(ss,fromLast=TRUE))
  tpac <- cumsum(yy)[ultimo]
  precision_tramo <- tpac / ultimo
  recuerdo_tramo <- tpac/npos
  ap <- sum(diff(c(0,recuerdo_tramo))*precision_tramo)
  auc <- (sum(rank(s0,ties.method='average')[y0==1L])-
          npos*(npos+1)/2)/(npos*nneg)
  c(sensibilidad=TP/npos,especificidad=TN/nneg,
    precision=if (TP+FP) TP/(TP+FP) else 0,
    F1=if (2*TP+FP+FN) 2*TP/(2*TP+FP+FN) else 0,
    ROC_AUC=as.numeric(auc),Average_Precision=as.numeric(ap))
}
principal <- do.call(rbind,lapply(metodos,function(m) {
  p <- alarmas[,m]
  cts <- c(TP=sum(verdad==1L & p==1L),FP=sum(verdad==0L & p==1L),
           TN=sum(verdad==0L & p==0L),FN=sum(verdad==1L & p==0L))
  data.frame(metodo=m,t(cts),t(medir(verdad,p,scores[,m])),row.names=NULL)
}))
rownames(principal) <- NULL

# Confirmar que los indicadores reproducen 10, 11 y 12 ANTES de bootstrap.
refs <- list(
  MFPCA_ORIGINAL_SPE=list(file=rutas[['met10']],nombre='SPE'),
  PCA_SPE=list(file=rutas[['met11']],nombre='PCA_SPE'),
  MFPCA_V10_SPE=list(file=rutas[['comp12']],nombre='MFPCA_V10_SPE'),
  PCA_SD10_SPE=list(file=rutas[['comp12']],nombre='PCA_SD10_SPE'),
  PCA_2DEC_SPE=list(file=rutas[['comp12']],nombre='PCA_2DEC_SPE'))
for (m in metodos) {
  ref <- refs[[m]]
  r <- utils::read.csv(ref$file,stringsAsFactors=FALSE)
  r <- r[r$metodo == ref$nombre,,drop=FALSE]
  if (nrow(r)!=1L) stop('Metrica previa ausente: ',m)
  o <- principal[principal$metodo==m,,drop=FALSE]
  cnt <- c('TP','FP','TN','FN')
  mt <- c('sensibilidad','especificidad','precision','F1','ROC_AUC','Average_Precision')
  if (any(as.numeric(unlist(r[1,cnt],use.names=FALSE)) !=
          as.numeric(unlist(o[1,cnt],use.names=FALSE))) ||
      any(abs(as.numeric(unlist(r[1,mt],use.names=FALSE)) -
              as.numeric(unlist(o[1,mt],use.names=FALSE)))>1e-6))
    stop('Las metricas no reproducen las publicadas en Paso 10/11/12: ',m)
}

for (m in metodos) {
  P[[paste0('score_',m)]] <- scores[,m]
  P[[paste0('alarma_',m)]] <- alarmas[,m]
}
# Mismo calendario y etiquetas, no una muestra nueva.
utiles_id <- lapply(as.character(y$IDs_ataque),function(v)
  if (!nzchar(v)) character(0) else strsplit(v,';',fixed=TRUE)[[1L]])
episodios <- do.call(rbind,lapply(8:14,function(id) {
  ix <- which(vapply(utiles_id,function(v) as.character(id) %in% v,logical(1)))
  if (!length(ix)) stop('No esta el episodio ',id)
  data.frame(ID_ataque=id,metodo=metodos,
             dias_con_ataque=length(ix),
             dias_ataque_detectados=colSums(alarmas[ix,,drop=FALSE]),
             episodio_detectado=as.integer(colSums(alarmas[ix,,drop=FALSE])>0),
             row.names=NULL)
}))
rownames(episodios) <- NULL

# =============================================================================
# Bootstrap pareado CIRCULAR de bloques de 3, 7 y 14 dias.
# Cada remuestreo conserva la alineacion dia/etiqueta/scores/alarma de TODOS
# los modelos. Bloques circulares aprox. conservan dependencia a corto plazo.
# Este procedimiento es EXPLORATORIO: pocos episodios, no validacion ciega.
# =============================================================================
semilla <- 20261110L
B <- 1500L
longitudes <- c(3L,7L,14L)
comparaciones <- data.frame(
  variante=c('MFPCA_V10_SPE','PCA_SD10_SPE','PCA_2DEC_SPE',
             'PCA_2DEC_SPE','MFPCA_ORIGINAL_SPE'),
  referencia=c('MFPCA_ORIGINAL_SPE','MFPCA_V10_SPE','MFPCA_V10_SPE',
               'PCA_SPE','PCA_SPE'), stringsAsFactors=FALSE)
metricas_delta <- c('sensibilidad','especificidad','F1','ROC_AUC','Average_Precision')
set.seed(semilla)
muestrear_bloques <- function(n, L) {
  inicios <- sample.int(n,size=ceiling(n/L),replace=TRUE)
  indices <- unlist(lapply(inicios, function(i) ((i-1L+0:(L-1L)) %% n)+1L),
                    use.names=FALSE)
  indices[seq_len(n)]
}
comparar_una_muestra <- function(ix) {
  yy <- verdad[ix]
  if (sum(yy==0L)==0L || sum(yy==1L)==0L) return(NULL)
  z <- lapply(metodos,function(m) medir(yy,alarmas[ix,m],scores[ix,m]))
  names(z) <- metodos
  z
}
bootstrap <- list()
for (L in longitudes) {
  nr <- nrow(comparaciones) # cinco FILAS/pares, no dos columnas
  if (nr!=5L) stop('Se exigen cinco comparaciones bootstrap.')
  dif <- array(NA_real_,dim=c(B,nr,length(metricas_delta)))
  for (b in seq_len(B)) {
    ix <- muestrear_bloques(length(verdad),L)
    met <- comparar_una_muestra(ix)
    if (is.null(met)) next
    for (j in seq_len(nr)) {
      vv <- as.character(comparaciones$variante[[j]])
      rr <- as.character(comparaciones$referencia[[j]])
      dif[b,j,] <- met[[vv]][metricas_delta]-met[[rr]][metricas_delta]
    }
  }
  for (j in seq_len(nr)) for (q in seq_along(metricas_delta)) {
    v <- dif[,j,q]; v <- v[is.finite(v)]
    if (length(v)<.90*B) stop('Demasiadas replicas sin ambas clases: L=',L)
    ob <- principal[principal$metodo==comparaciones$variante[[j]],metricas_delta[[q]]] -
          principal[principal$metodo==comparaciones$referencia[[j]],metricas_delta[[q]]]
    bootstrap[[length(bootstrap)+1L]] <- data.frame(
      longitud_bloque=L,replicas_pedidas=B,replicas_validas=length(v),
      variante=comparaciones$variante[[j]],
      referencia=comparaciones$referencia[[j]],
      metrica=metricas_delta[[q]],
      diferencia_observada=as.numeric(ob),
      percentil_2_5=unname(stats::quantile(v,.025,names=FALSE,type=7)),
      mediana_bootstrap=stats::median(v),
      percentil_97_5=unname(stats::quantile(v,.975,names=FALSE,type=7)),
      contiene_cero=(min(stats::quantile(v,c(.025,.975),names=FALSE))<=0 &&
                     max(stats::quantile(v,c(.025,.975),names=FALSE))>=0),
      stringsAsFactors=FALSE)
  }
}
bootstrap <- do.call(rbind,bootstrap)
rownames(bootstrap) <- NULL
# Cobertura exacta: 3 bloques x 5 pares x 5 metricas = 75 filas.
claves_esp <- unlist(lapply(longitudes,function(L)
  unlist(lapply(seq_len(nrow(comparaciones)),function(j)
    paste(L, comparaciones$variante[[j]], comparaciones$referencia[[j]],
          metricas_delta, sep='|')),use.names=FALSE)),use.names=FALSE)
claves <- paste(bootstrap$longitud_bloque,bootstrap$variante,
                bootstrap$referencia,bootstrap$metrica,sep='|')
validacion <- c(filas=nrow(bootstrap)==75L,
  cobertura=setequal(claves,claves_esp),
  duplicados=!anyDuplicated(claves),
  replicas=all(is.finite(bootstrap$replicas_validas)) &&
           all(bootstrap$replicas_validas >= ceiling(.90*B)))
writeLines(c('BATADAL | Paso 13',
 paste('Filas calculadas:',nrow(bootstrap)),
 paste(names(validacion),validacion,sep=': '),
 paste('Faltantes:',paste(setdiff(claves_esp,claves),collapse='; '))),
 file.path(repd,'13_diagnostico_cobertura_bootstrap.txt'))
if (!all(validacion)) stop('Bootstrap incompleto; revisar Resultados/Reportes/13_diagnostico_cobertura_bootstrap.txt')
cat('PASO 13: bootstrap 75/75 combinaciones comprobadas.\n')

# Comparacion dia a dia de errores, sin tests de significacion independientes.
fallos <- P[,c('fecha','verdad','IDs_ataque',paste0('alarma_',metodos)),drop=FALSE]
fallos$tipo <- ifelse(fallos$verdad==1L,'dia_con_ataque','dia_sin_ataque')

# Salidas con prefijo 13 exclusivamente, preservando 00-12.
archivos_salida <- c(
  resumen=file.path(tab,'13_comparacion_pareada_SPE.csv'),
  calibracion=file.path(tab,'13_calibracion_SPE.csv'),
  diario=file.path(tab,'13_predicciones_pareadas_test.csv'),
  fallos=file.path(tab,'13_errores_diarios_pareados.csv'),
  episodios=file.path(tab,'13_cobertura_episodios_SPE.csv'),
  bootstrap=file.path(tab,'13_bootstrap_bloques_diferencias.csv'))
utils::write.csv(principal,archivos_salida[['resumen']],row.names=FALSE)
utils::write.csv(calibracion_df,archivos_salida[['calibracion']],row.names=FALSE)
utils::write.csv(P,archivos_salida[['diario']],row.names=FALSE)
utils::write.csv(fallos,archivos_salida[['fallos']],row.names=FALSE)
utils::write.csv(episodios,archivos_salida[['episodios']],row.names=FALSE)
utils::write.csv(bootstrap,archivos_salida[['bootstrap']],row.names=FALSE)

# Graficos descriptivos (no optimizacion de umbrales).
png(file.path(graf,'13_F1_sensibilidad_especificidad_SPE.png'),
    width=1250,height=770,res=140)
matgraf <- rbind(F1=principal$F1, Sensibilidad=principal$sensibilidad,
                 Especificidad=principal$especificidad)
colnames(matgraf) <- principal$metodo
op <- par(mar=c(12,4,4,2))
barplot(matgraf,beside=TRUE,las=2,ylim=c(0,1),
        col=c('#2563eb','#0891b2','#64748b'),
        main='BATADAL - SPE: comparacion retrospectiva (87 dias)',
        ylab='Proporcion', cex.names=.73,
        legend.text=rownames(matgraf),
        args.legend=list(x='topright',bty='n',cex=.8))
par(op)
dev.off()

sub <- bootstrap[bootstrap$metrica=='F1' & bootstrap$longitud_bloque==7L,,drop=FALSE]
png(file.path(graf,'13_bootstrap_pareado_F1_bloques_7_dias.png'),
    width=1200,height=740,res=140)
par(mar=c(5,16,4,2))
lab <- paste(sub$variante,'menos',sub$referencia)
ran <- range(c(sub$percentil_2_5,sub$percentil_97_5,0))
plot(sub$diferencia_observada,seq_len(nrow(sub)),
     xlim=ran,ylim=c(.5,nrow(sub)+.5),yaxt='n',pch=19,
     xlab='Diferencia de F1: variante menos referencia',ylab='',
     main='Bootstrap pareado de bloques (7 dias): exploratorio')
axis(2,at=seq_len(nrow(sub)),labels=lab,las=1,cex.axis=.8)
segments(sub$percentil_2_5,seq_len(nrow(sub)),
         sub$percentil_97_5,seq_len(nrow(sub)),lwd=2)
abline(v=0,lty=2,col='gray50')
dev.off()

# No se modifica ninguna fuente de los Pasos 00-12.
if (!identical(hashes_entrada,vapply(rutas,md5,character(1))))
  stop('Una entrada anterior se modifico; verificar antes de citar resultados.')

man13 <- list(paso=13L,
  denominacion='comparacion_temporal_exploratoria_post_test',
  entrada_md5=hashes_entrada,salidas_md5=tools::md5sum(archivos_salida),
  semilla=semilla,replicas=B,longitudes_bloque=longitudes,
  bootstrap='circular_pareado_dias',
  variantes_post_test=TRUE,validacion_ciega=FALSE,
  no_se_reentrenan_modelos=TRUE,no_se_recalibran_umbrales=TRUE,
  comparacion_pareada_mismas_87_fechas=TRUE,
  sin_alarmas_horarias=TRUE)
saveRDS(man13,file.path(proc,'13_manifiesto_robustez.rds'),compress='xz')

informe <- c(
  'BATADAL | PASO 13 - ROBUSTEZ TEMPORAL / POST-TEST',
  paste('Ejecucion:',as.character(Sys.time())),
  'Mismo test: 87 dias, 24 positivos, 63 negativos, 7 episodios.',
  'Todos los scores y umbrales vienen de los Pasos 08, 11 y 12.',
  'Se reproducen exactamente las metricas de los Pasos 10, 11 y 12.',
  paste('Bootstrap circular pareado: seed=',semilla,' B=',B,
        ' bloques=',paste(longitudes,collapse=',')),
  'Los percentiles no son una validacion ciega ni garantizan cobertura al 95%.',
  'Dependencia, cambio de regimen y 7 episodios limitan inferencia.',
  'No elegir variante con el test. Variantes de Paso 12 son post-test.',
  'PCA_2DEC altera TODAS las 28 senales continuas, no solo P_J280.',
  'Comparar PCA_2DEC y MFPCA_V10 cambia A LA VEZ representacion y preprocesado.',
  'Se recomienda estudio adicional con test externo o regimen prospectivo.',
  '', 'METRICAS EXACTAS:', capture.output(print(principal,row.names=FALSE,digits=6)),
  '', 'CALIBRACION:',capture.output(print(calibracion_df,row.names=FALSE)),
  '', 'CAMBIOS PAREADOS DE F1, L=7:',
  capture.output(print(sub[,c('variante','referencia','diferencia_observada',
                               'percentil_2_5','percentil_97_5','replicas_validas')],
                       row.names=FALSE,digits=5)))
writeLines(informe,file.path(repd,'13_informe_robustez_y_limitaciones.txt'),
           useBytes=TRUE)

cat('\n=== CONTINUIDAD PASO 12 -> 13 ===\n')
cat('Huellas de modelos, reglas y etiquetas verificadas. Fuentes sin modificar.\n')
cat('Test=87 dias | positivos=24 | negativos=63 | episodios=7.\n')
cat('\n=== REPRODUCCION EXACTA DE LAS METRICAS SPE ===\n')
print(principal,row.names=FALSE,digits=5)
cat('\n=== CALIBRACION DE SPE (110 DIAS) ===\n')
print(calibracion_df,row.names=FALSE,digits=6)
cat('\n=== ROBUSTEZ DE DIFERENCIAS F1 (BLOQUES DE 7 DIAS) ===\n')
print(sub[,c('variante','referencia','diferencia_observada',
            'percentil_2_5','percentil_97_5','replicas_validas')],
      row.names=FALSE,digits=5)
cat('\n=== COBERTURA DE LOS SIETE EPISODIOS ===\n')
print(aggregate(episodio_detectado~metodo,data=episodios,FUN=sum),
      row.names=FALSE)
cat('\nPASO 13 FINALIZADO: robustez EXPLORATORIA; no selecciona nuevo ganador.\n')
