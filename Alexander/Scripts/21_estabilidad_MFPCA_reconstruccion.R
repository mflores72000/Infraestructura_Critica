# =============================================================================
# BATADAL V8 | PASO 21 - ESTABILIDAD DE SUBESPACIOS Y RECONSTRUCCION
# Entrenamiento principal 255 / calibracion NORMAL 110. No usa test ni ATT_FLAG.
# El modelo original K=29 queda intacto; otros K son diagnosticos EXPLORATORIOS.
# =============================================================================
options(stringsAsFactors=FALSE)
raiz<-normalizePath(getwd(),winslash='/',mustWork=TRUE)
proc<-file.path(raiz,'Datos','Procesados');mod<-file.path(raiz,'Modelos')
tab<-file.path(raiz,'Resultados','Tablas')
gra<-file.path(raiz,'Resultados','Graficos')
repd<-file.path(raiz,'Resultados','Reportes')
req<-c(file.path(proc,'04_matrices_representadas_entrenamiento.rds'),
       file.path(proc,'04_matrices_representadas_calibracion.rds'),
       file.path(mod,'05_modelo_MFPCA_global.rds'),
       file.path(tab,'03_bases_seleccionadas.csv'))
if(any(!file.exists(req)))stop('PASO 21: faltan representaciones/05/03.')
A<-readRDS(req[1]); B<-readRDS(req[2]);m<-readRDS(req[3])
bases<-utils::read.csv(req[4],stringsAsFactors=FALSE)
vars<-as.character(m$variables)
if(m$K!=29L || !identical(m$politica_pesos,'ORIGINAL_SIN_TRUNCAR') ||
 length(vars)!=36L || any(!vars %in% names(A)) || any(!vars %in% names(B)))
 stop('PASO 21: el modelo principal ya no coincide con el protocolo original.')
armar<-function(M,esperado){
 bloques<-lapply(vars,function(v){
  X<-M[[v]]
  if(!is.matrix(X) || !identical(dim(X),c(esperado,24L)) || any(!is.finite(X)))
   stop('PASO 21: dimension o valores de ',v)
  mu<-as.numeric(m$medias_horarias[[v]])
  vv<-as.numeric(m$varianza_funcional_integrada[[v]])
  sweep(X,2L,mu,'-')/sqrt(24*vv)
 })
 Y<-do.call(cbind,bloques);colnames(Y)<-as.character(m$orden_columnas)
 Y
}
Yt<-armar(A,255L); Yc<-armar(B,110L)
if(max(abs(colMeans(Yt)))>1e-8)stop('PASO 21: el train no esta centrado.')
ks<-c(24L,25L,29L,33L,34L)
s <- svd(Yt,nu=0L,nv=max(ks))
vs<-s$v
# Comprobar reconstruccion exacta del SPE del modelo original antes de
# informar resultados nuevos (direcciones pueden cambiar de signo).
V29<-vs[,1:29,drop=FALSE]
e29<-rowSums((Yt-(Yt%*%V29)%*%t(V29))^2)
if(max(abs(e29-as.numeric(m$SPE_entrenamiento)))>1e-5)
 stop('PASO 21: SVD/orden de columnas incompatible con el principal.')
resumen<-list();por_senal<-list()
for(k in ks){
 V<-vs[,seq_len(k),drop=FALSE]
 Rtr<-Yt-(Yt%*%V)%*%t(V)
 Rca<-Yc-(Yc%*%V)%*%t(V)
 resumen[[as.character(k)]]<-data.frame(K=k,
  varianza_acumulada_entrenamiento=sum(s$d[seq_len(k)]^2)/sum(s$d^2),
  SPE_medio_train=mean(rowSums(Rtr^2)),SPE_medio_cal=mean(rowSums(Rca^2)),
  razon_cal_train=mean(rowSums(Rca^2))/mean(rowSums(Rtr^2)),
  uso_test=FALSE,ajusta_umbrales=FALSE,stringsAsFactors=FALSE)
 for(j in seq_along(vars)){
  v<-vars[j];idx<-((j-1L)*24L+1L):(j*24L)
  escala<-sqrt(as.numeric(m$varianza_funcional_integrada[[v]])*24)
  rmtr<-sqrt(mean((Rtr[,idx,drop=FALSE]*escala)^2))
  rmca<-sqrt(mean((Rca[,idx,drop=FALSE]*escala)^2))
  por_senal[[paste(k,v,sep='_')]]<-data.frame(K=k,variable=v,
    RMSE_residual_train=rmtr,RMSE_residual_cal=rmca,
    NRMSE_residual_train=rmtr/sqrt(as.numeric(m$varianza_funcional_integrada[[v]])),
    NRMSE_residual_cal=rmca/sqrt(as.numeric(m$varianza_funcional_integrada[[v]])),
    familia=bases$familia[match(v,bases$variable)],
    stringsAsFactors=FALSE)
 }
}
resumen<-do.call(rbind,resumen);rownames(resumen)<-NULL
por_senal<-do.call(rbind,por_senal);rownames(por_senal)<-NULL
# Un diagnostico de estabilidad de DIRECCIONES para subperiodos normales.
# El menor coseno cercano a cero es evidencia de direcciones no alineadas;
# el coseno medio no asegura estabilidad de todas las componentes.
center<-function(Q)sweep(Q,2L,colMeans(Q),'-')
sub1<-svd(center(Yt[1:127,,drop=FALSE]),nu=0L,nv=max(ks))$v
sub2<-svd(center(Yt[128:255,,drop=FALSE]),nu=0L,nv=max(ks))$v
est<-do.call(rbind,lapply(ks,function(k){
 z<-svd(crossprod(sub1[,seq_len(k),drop=FALSE],
                  sub2[,seq_len(k),drop=FALSE]),nu=0L,nv=0L)$d
 data.frame(K=k,coseno_medio=mean(z),coseno_minimo=min(z),
  coseno_maximo=max(z),n_componentes=k,
  nota='comparacion_dos_bloques_cronologicos_dentro_de_255_train',
  stringsAsFactors=FALSE)
}))
utils::write.csv(est,file.path(tab,'21_estabilidad_angulos_K_24_34.csv'),row.names=FALSE)
utils::write.csv(resumen,file.path(tab,'21_reconstruccion_global_normal_por_K.csv'),row.names=FALSE)
utils::write.csv(por_senal,file.path(tab,'21_reconstruccion_por_senal_normal_y_K.csv'),row.names=FALSE)
grDevices::png(file.path(gra,'21_estabilidad_cosenos_subespacios_K.png'),
 width=1200,height=690,res=115)
graphics::plot(est$K,est$coseno_medio,type='b',pch=16,
 ylim=c(0,1),xlab='Componentes K',ylab='Coseno entre subespacios',
 main='Estabilidad temporal descriptiva de MFPCA (255 train)')
graphics::lines(est$K,est$coseno_minimo,type='b',pch=17,lty=2)
graphics::abline(v=29,lty=3,col='grey40')
graphics::legend('bottomright',legend=c('Coseno medio','Coseno minimo','K principal=29'),
 lty=c(1,2,3),pch=c(16,17,NA),col=c('black','black','grey40'),bty='n')
grDevices::dev.off()
reporte<-c('BATADAL V8 | PASO 21 - ESTABILIDAD MFPCA Y RECONSTRUCCION NORMAL',
 'La estructura y pesos principales no cambian y test NO interviene.',
 'Las evaluaciones con K vecinos son diagnosticos internos, NO nuevos ganadores.',
 'Un coseno minimo bajo indica inestabilidad al menos de una direccion.',
 'La reconstruccion en calibracion se evalua con modelo/escala fijados en entrenamiento.',
 '',capture.output(print(est,row.names=FALSE)),
 '',capture.output(print(resumen,row.names=FALSE)),
 'La reconstruccion de bases (Paso 03) es diferente de la residual MFPCA (Paso 21).')
writeLines(reporte,file.path(repd,'21_informe_estabilidad_y_reconstruccion.txt'))
cat('PASO 21 FINALIZADO: estabilidad K y reconstruccion sin etiquetas ni test.\n')
