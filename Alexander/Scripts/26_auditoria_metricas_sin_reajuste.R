# BATADAL | PASO 26 - Auditoria complementaria ANTES de editar Word
# ADITIVO: NO entrena, NO calibra, NO lee las etiquetas para seleccionar modelos.
# NO modifica las salidas originales 00-25. Solo produce archivos 26_*.
options(stringsAsFactors=FALSE)
raiz <- normalizePath(getwd(), winslash='/', mustWork=TRUE)
base <- file.path(raiz, 'Datos', 'Procesados')
tab <- file.path(raiz, 'Resultados', 'Tablas')
repd <- file.path(raiz, 'Resultados', 'Reportes')
dir.create(tab,recursive=TRUE,showWarnings=FALSE)
dir.create(repd,recursive=TRUE,showWarnings=FALSE)
files <- c(rds_scores=file.path(base,'08_alarmas_test.rds'),
           rds_etiquetas=file.path(base,'09_etiquetas_diarias_test.rds'),
           pred_csv=file.path(tab,'10_predicciones_diarias_test.csv'),
           metricas_csv=file.path(tab,'10_metricas_diarias_test.csv'),
           curvas_roc=file.path(tab,'10_puntos_ROC.csv'),
           curvas_pr=file.path(tab,'10_puntos_Precision_Recall.csv'),
           scores_cal=file.path(tab,'08_scores_alarmas_calibracion.csv'),
           umbrales=file.path(tab,'08_umbrales_calibrados.csv'))
if (any(!file.exists(files))) stop('Faltan insumos originales: ',paste(names(files)[!file.exists(files)],collapse=', '))
a <- readRDS(files[['rds_scores']]); y <- readRDS(files[['rds_etiquetas']])
p <- utils::read.csv(files[['pred_csv']],check.names=FALSE,stringsAsFactors=FALSE)
m <- utils::read.csv(files[['metricas_csv']],check.names=FALSE,stringsAsFactors=FALSE)
roc <- utils::read.csv(files[['curvas_roc']],check.names=FALSE,stringsAsFactors=FALSE)
pr <- utils::read.csv(files[['curvas_pr']],check.names=FALSE,stringsAsFactors=FALSE)
cal <- utils::read.csv(files[['scores_cal']],check.names=FALSE,stringsAsFactors=FALSE)
u <- utils::read.csv(files[['umbrales']],check.names=FALSE,stringsAsFactors=FALSE)
if (nrow(a)!=87L || nrow(y)!=87L || nrow(p)!=87L || nrow(cal)!=110L ||
    !identical(as.character(a$fecha),as.character(p$fecha)) ||
    !identical(as.character(y$fecha),as.character(p$fecha)) ||
    !identical(as.integer(y$ATT_FLAG_dia),as.integer(p$ataque_documentado)) ||
    sum(y$ATT_FLAG_dia)!=24L) stop('Particiones o etiquetas no coinciden.')

# Misma definicion de AUC (Mann-Whitney con empates) y AP (grupos de score) usada en el Paso 10.
metricas_ranking <- function(score,verdad){
  if (any(!is.finite(score)) || anyNA(verdad) || !all(verdad %in% 0:1)) stop('Score o etiqueta invalida')
  pos <- sum(verdad==1L); neg <- sum(verdad==0L)
  auc <- (sum(rank(score,ties.method='average')[verdad==1L])-pos*(pos+1)/2)/(pos*neg)
  ix <- order(-score); s <- as.numeric(score[ix]); t <- as.integer(verdad[ix]);
  ult <- which(!duplicated(s,fromLast=TRUE))
  tp <- cumsum(t)[ult]; fp <- cumsum(1L-t)[ult]
  recall <- tp/pos; precision <- tp/(tp+fp)
  ap <- sum(diff(c(0,recall))*precision)
  c(ROC_AUC=auc,Average_Precision=ap)
}
verdad <- as.integer(y$ATT_FLAG_dia)
score_rds <- list(T2=as.numeric(a$T2), SPE=as.numeric(a$SPE),
                  FM=as.numeric(a$FM),M_conjunto=as.numeric(a$M))
score_csv <- list(T2=as.numeric(p$T2),SPE=as.numeric(p$SPE),
                  FM=as.numeric(p$score_1_menos_FM),M_conjunto=as.numeric(p$score_M),
                  OR_exploratoria=as.numeric(p$margen_OR_exploratorio),
                  Bonferroni=as.numeric(p$margen_Bonferroni_exploratorio))
resultado <- lapply(names(score_csv),function(metodo){
  v_csv <- metricas_ranking(score_csv[[metodo]],verdad)
  v_rds <- if (metodo %in% names(score_rds)) metricas_ranking(score_rds[[metodo]],verdad) else c(ROC_AUC=NA_real_,Average_Precision=NA_real_)
  fila <- m[m$metodo==metodo,,drop=FALSE]
  if(nrow(fila)!=1L)stop('Metodo duplicado o ausente: ',metodo)
  data.frame(metodo=metodo,n_dias=length(verdad),
             n_scores_unicos_rds=if(metodo %in% names(score_rds)) length(unique(score_rds[[metodo]])) else NA_integer_,
             n_scores_unicos_csv=length(unique(score_csv[[metodo]])),
             AUC_publicada=fila$ROC_AUC,AUC_RDS=unname(v_rds['ROC_AUC']),AUC_CSV=unname(v_csv['ROC_AUC']),
             diferencia_AUC_CSV_menos_publicada=unname(v_csv['ROC_AUC']-fila$ROC_AUC),
             AP_publicada=fila$Average_Precision,AP_RDS=unname(v_rds['Average_Precision']),AP_CSV=unname(v_csv['Average_Precision']),
             diferencia_AP_CSV_menos_publicada=unname(v_csv['Average_Precision']-fila$Average_Precision),
             stringsAsFactors=FALSE)
})
res <- do.call(rbind,resultado)
rownames(res) <- NULL
# Control binario independiente desde RDS.
alarma <- list(T2='alarma_T2_05',SPE='alarma_SPE_05',FM='alarma_FM_05',
              OR_exploratoria='alarma_OR_exploratoria',Bonferroni='alarma_Bonferroni',
              M_conjunto='alarma_M_conjunto')
conf <- do.call(rbind,lapply(names(alarma),function(metodo){
  columna <- alarma[[metodo]]; pred <- as.integer(a[[columna]])
  if(!identical(pred,as.integer(p[[columna]])))stop('Alarmas RDS/CSV difieren: ',metodo)
  fila <- m[m$metodo==metodo,,drop=FALSE]
  TP <- sum(pred==1L & verdad==1L); FP <- sum(pred==1L & verdad==0L)
  TN <- sum(pred==0L & verdad==0L); FN <- sum(pred==0L & verdad==1L)
  coincide <- isTRUE(all.equal(as.numeric(c(TP,FP,TN,FN)),as.numeric(fila[1,c('TP','FP','TN','FN')])))
  data.frame(metodo=metodo,TP=TP,FP=FP,TN=TN,FN=FN,coincide_tabla=coincide)
}))
if(any(!conf$coincide_tabla)) stop('Matrices de confusion incompatibles; revisar antes de Word.')
ref <- u[u$indicador=='SPE' & u$regla=='individual_05',,drop=FALSE]
if(nrow(ref)!=1L || ref$rango_k!=106L || abs(ref$umbral-sort(cal$SPE)[106])>1e-10)
 stop('Umbral SPE original no reproduce orden 106/110.')
utils::write.csv(res,file.path(tab,'26_auditoria_concordancia_metricas.csv'),row.names=FALSE,na='')
utils::write.csv(conf,file.path(tab,'26_auditoria_concordancia_confusion.csv'),row.names=FALSE)
# El numero de umbrales unicos de las curvas puede revelar perdida de precision en CSV.
niveles <- data.frame(metodo=names(score_csv),
 n_umbral_ROC=vapply(names(score_csv),function(k)sum(roc$metodo==k)-1L,integer(1)),
 n_umbral_PR=vapply(names(score_csv),function(k)sum(pr$metodo==k)-1L,integer(1)),
 n_score_csv=vapply(score_csv,function(z)length(unique(z)),integer(1)))
utils::write.csv(niveles,file.path(tab,'26_diagnostico_precision_exportacion.csv'),row.names=FALSE)
lineas <- c('BATADAL | AUDITORIA COMPLEMENTARIA SIN REAJUSTE',
            'La auditoria NO modifica el detector ni sus estadisticas originales.',
            paste('Fecha de auditoria:',Sys.time()),
            'Regla SPE original verificada: 106/110.',
            '',capture.output(print(res,row.names=FALSE,digits=10)),
            '',capture.output(print(conf,row.names=FALSE)),
            '',capture.output(print(niveles,row.names=FALSE)),
            '', 'Si AUC/AP RDS coinciden con los publicados pero CSV no, revisar precision de exportacion.',
            'Si AUC/AP RDS no coinciden, investigar la discrepancia antes de tocar Word.',
            '', 'Sesion R:',capture.output(sessionInfo()),
            '', 'MD5 de archivos de entrada:',capture.output(print(tools::md5sum(files))))
writeLines(lineas,file.path(repd,'26_informe_concordancia_previo_Word.txt'),useBytes=TRUE)
cat('AUDITORIA 26: salida diagnostica creada; no se modificaron modelos ni tablas 00-25.\n')
