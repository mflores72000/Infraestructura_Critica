# POST-TEST: comparacion controlada, no nueva validacion confirmatoria.
source('Configuracion/Verificacion/funciones_revision.R',local=TRUE,encoding='UTF-8')
Xf<-lapply(grupos,matrices,representada=TRUE); names(Xf)<-grupos
Xr<-lapply(grupos,matrices,representada=FALSE); names(Xr)<-grupos
Yf<-lapply(Xf,armar)
# Las medias de cada brazo se calculan en su propio entrenamiento; las escalas
# son exactamente las del modelo funcional original en ambos. Mismo K fijo, misma regla.
mu_raw<-lapply(Xr$entrenamiento,colMeans)
Yr<-lapply(Xr,armar,medias=mu_raw)
stopifnot(max(abs(colMeans(Yr$entrenamiento)))<1e-8)
V<-modelo$cargas; lam<-as.numeric(modelo$autovalores[seq_len(K)])
sv<-svd(Yr$entrenamiento,nu=0,nv=K)
Vraw<-sv$v; lraw<-sv$d[seq_len(K)]^2/(255-1)
stopifnot(all(lraw>0))
sc<-function(Y,V,lam){T<-Y%*%V;list(SPE=rowSums((Y-T%*%t(V))^2),T2=rowSums(sweep(T^2,2,lam,'/')))}
F<-lapply(Yf,sc,V=V,lam=lam); R<-lapply(Yr,sc,V=Vraw,lam=lraw)
# Equivalencia algebraica PCA en coordenadas YA suavizadas con la MFPCA discreta.
svf<-svd(Yf$entrenamiento,nu=0,nv=K)
F2<-lapply(Yf,sc,V=svf$v,lam=svf$d[seq_len(K)]^2/254)
stopifnot(max(abs(F$test$SPE-pred$SPE))<1e-8,max(abs(F$test$T2-pred$T2))<1e-7,
 max(abs(F2$test$SPE-F$test$SPE))<1e-8,max(abs(F2$test$T2-F$test$T2))<1e-7,
 identical(rownames(Yr$test),as.character(pred$fecha)))
res<-list(); dd<-list(); ii<-0L
for(b in c('funcional_original','PCA_cruda_24h_controlada'))for(m in c('SPE','T2')){
 z<-if(b=='funcional_original')F else R
 limite<-sort(z$calibracion[[m]])[106L]; a<-as.integer(z$test[[m]]>limite)
 if(b=='funcional_original' && m=='SPE')stopifnot(abs(limite-u)<1e-8,identical(a,alarma))
 ii<-ii+1L
 res[[ii]]<-data.frame(brazo=b,estadistico=m,K=K,coordenadas=864L,umbral=limite,
  alarmas_cal=sum(z$calibracion[[m]]>limite),n_cal=110L,as.list(metricas(y,a,z$test[[m]])),
  interpretacion='comparacion_retrospectiva_post_test_no_confirmatoria',check.names=FALSE)
 dd[[ii]]<-data.frame(fecha=pred$fecha,brazo=b,estadistico=m,etiqueta=y,score=z$test[[m]],umbral=limite,alarma=a)
}
guardar(do.call(rbind,res),'28_comparacion_controlada_metricas.csv')
guardar(do.call(rbind,dd),'28_predicciones_controladas.csv')
guardar(data.frame(control=c('SPE','T2'),max_diferencia=c(max(abs(F2$test$SPE-F$test$SPE)),max(abs(F2$test$T2-F$test$T2)))), '28_equivalencia_PCA_suavizada.csv')
saveRDS(list(V=Vraw,lambda=lraw,K=K,medias=mu_raw,escala_comun=escala,uso_test_para_ajuste=FALSE,diseno_post_test=TRUE),file.path(mod,'28_PCA_cruda_controlada_exploratoria.rds'))
writeLines(c('Comparacion POST-TEST, fijada antes de ejecutar este modulo, no antes de observar BATADAL test.',
 'Ambos brazos: 36 x 24, escala funcional original comun, medias propias solo train, K=29, orden 106/110.',
 'No equipara porcentaje de varianza retenida: K fijo para aislar representacion; PCA cruda usa informacion horaria sin suavizar.',
 'La PCA sobre las mismas coordenadas suavizadas es algebraicamente equivalente a la MFPCA discreta.',
 'No seleccionar ganador. Una evaluacion independiente futura es necesaria.'),file.path(repd,'28_diseno_comparacion_controlada.txt'))
