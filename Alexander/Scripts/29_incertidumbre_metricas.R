# Incertidumbre descriptiva con modelo congelado. No reajuste, no cobertura nominal.
source('Configuracion/Verificacion/funciones_revision.R',local=TRUE,encoding='UTF-8')
B<-4000L; set.seed(20261126L)
# scores y alarmas originales en RDS, no scores redondeados en CSV.
orig<-readRDS(file.path(proc,'08_alarmas_test.rds'))
stopifnot(identical(as.character(orig$fecha),as.character(pred$fecha)),identical(as.integer(orig$alarma_SPE_05),alarma))
score<-as.numeric(orig$SPE); stopifnot(max(abs(score-pred$SPE))<1e-8)
point<-metricas(y,alarma,score)[-(1:4)]
# Bloques moviles no circulares; concatenacion y recorte a 87 dias. Repite dias/episodios.
# Se remuestrea la tripleta (etiqueta, alarma, score) conjuntamente, no cada serie por separado.
comp<-leer('28_predicciones_controladas.csv')
raw<-comp[comp$brazo=='PCA_cruda_24h_controlada' & comp$estadistico=='SPE',]
stopifnot(identical(as.character(raw$fecha),as.character(pred$fecha)),identical(as.integer(raw$etiqueta),y))
raw_score<-as.numeric(raw$score);raw_a<-as.integer(raw$alarma)
point_diff<-metricas(y,raw_a,raw_score)[-(1:4)]-point
replicas<-list(); resumen<-list(); pares<-list(); resumen_pares<-list(); n<-length(y)
for(L in c(3L,7L,14L)){
 mat<-t(replicate(B,{
  starts<-sample.int(n-L+1L,ceiling(n/L),replace=TRUE)
  ix<-unlist(lapply(starts,function(i)seq.int(i,length.out=L)))[seq_len(n)]
  m<-metricas(y[ix],alarma[ix],score[ix])[-(1:4)]
  d<-metricas(y[ix],raw_a[ix],raw_score[ix])[-(1:4)]-m
  c(m,setNames(d,paste0('delta_',names(d))))
 }))
 dm<-mat[,paste0('delta_',names(point)),drop=FALSE]; colnames(dm)<-names(point)
 mat<-mat[,names(point),drop=FALSE]
 pares[[as.character(L)]]<-data.frame(bloque=L,replica=seq_len(B),dm,check.names=FALSE)
 resumen_pares[[as.character(L)]]<-do.call(rbind,lapply(names(point_diff),function(m){z<-dm[,m];ok<-is.finite(z);q<-if(any(ok))quantile(z[ok],c(.025,.975),type=7,names=FALSE)else c(NA,NA)
 data.frame(bloque=L,metrica=m,diferencia_cruda_menos_funcional=unname(point_diff[m]),p025=q[1],p975=q[2],replicas=B,validas=sum(ok),indefinidas=sum(!ok))}))
 replicas[[as.character(L)]]<-data.frame(bloque=L,replica=seq_len(B),mat,check.names=FALSE)
 resumen[[as.character(L)]]<-do.call(rbind,lapply(names(point),function(m){z<-mat[,m];ok<-is.finite(z);q<-if(any(ok))quantile(z[ok],c(.025,.975),type=7,names=FALSE)else c(NA,NA)
  data.frame(bloque=L,metrica=m,estimacion=unname(point[m]),p025=q[1],p975=q[2],replicas=B,validas=sum(ok),indefinidas=sum(!ok))}))
}
guardar(do.call(rbind,replicas),'29_bootstrap_bloques_metricas_replicas.csv')
guardar(do.call(rbind,resumen),'29_incertidumbre_metricas_bloques.csv')
guardar(do.call(rbind,pares),'29_bootstrap_diferencias_controladas_replicas.csv')
guardar(do.call(rbind,resumen_pares),'29_incertidumbre_diferencias_controladas.csv')
# Los siete episodios no se solapan en dias en este archivo. Abortamos si esto cambia.
ids<-as.character(etiq$IDs_ataque[y==1]);stopifnot(!any(grepl(';',ids,fixed=TRUE)),length(unique(ids))==7L)
ep<-split(which(y==1),ids); tot<-lengths(ep); det<-vapply(ep,function(i)sum(alarma[i]),numeric(1))
stopifnot(sum(tot)==24L,sum(det)==21L)
set.seed(20261127L)
be<-t(replicate(B,{i<-sample.int(7L,7L,replace=TRUE);c(sensibilidad_dias=sum(det[i])/sum(tot[i]),sensibilidad_macro=mean(det[i]/tot[i]),cobertura_episodios=mean(det[i]>0))}))
pe<-c(sensibilidad_dias=sum(det)/sum(tot),sensibilidad_macro=mean(det/tot),cobertura_episodios=mean(det>0))
guardar(data.frame(replica=seq_len(B),be),'29_bootstrap_episodios_replicas.csv')
guardar(do.call(rbind,lapply(names(pe),function(m)data.frame(metrica=m,estimacion=unname(pe[m]),p025=quantile(be[,m],.025,names=FALSE),p975=quantile(be[,m],.975,names=FALSE),replicas=B,n_episodios=7L))), '29_incertidumbre_episodios.csv')
guardar(data.frame(episodio=names(ep),dias=as.integer(tot),detectados=as.integer(det),sensibilidad=det/tot,sensibilidad_sin_episodio=(sum(det)-det)/(sum(tot)-tot)), '29_sensibilidad_por_episodio_y_exclusion.csv')
# Guardar los datos que permiten reproducir exactamente todos los intervalos.
writeLines(c('Intervalos percentiles DESCRIPTIVOS, condicionados a detector y test observado, no IC con cobertura garantizada.',
 'Bloques moviles no circulares de 3, 7 y 14 dias; 4000 replicas por longitud, semillas 20261126/20261127.',
 'Sensibilidad/especificidad/precision/F1/ranking con denominadores validos; replicas indefinidas se cuentan, no se convierten en cero.',
 'Diferencias PCA cruda menos funcional: mismo indice de remuestreo para ambos brazos, no prueba confirmatoria.',
 'Remuestreo por siete episodios completos solo para sensibilidad positiva y cobertura. No estima especificidad ni F1.',
 'Cobertura 7/7 remuestreada puede ser degenerada; no evidencia certeza poblacional. Solo siete episodios y un test retrospectivo.'),file.path(repd,'29_metodo_incertidumbre.txt'))
