source('Configuracion/Verificacion/funciones_revision.R',local=TRUE,encoding='UTF-8')
objetivo<-c('P_J317','P_J415','F_PU7');stopifnot(all(objetivo %in% vars))
V<-modelo$cargas; XT<-matrices('entrenamiento'); RT<-matrices('entrenamiento',FALSE)
X<-matrices('test'); raw<-matrices('test',FALSE); Y<-armar(X); Yhat<-Y%*%V%*%t(V); E<-Y-Yhat
stopifnot(identical(rownames(Y),as.character(pred$fecha)),max(abs(rowSums(E^2)-pred$SPE))<1e-8)
contr<-sapply(seq_along(vars),function(j)rowSums(E[,((j-1)*24+1):(j*24),drop=FALSE]^2));colnames(contr)<-vars
old<-leer('06_aportes_SPE_por_senal_test.csv');stopifnot(identical(as.character(old$fecha),as.character(pred$fecha)),max(abs(contr-as.matrix(old[,vars])))<1e-8)
clase<-ifelse(y==1,ifelse(alarma==1,'VP','FN'),ifelse(alarma==1,'FP','VN'));fn<-which(clase=='FN');stopifnot(length(fn)==3L)
long<-do.call(rbind,lapply(seq_along(vars),function(j)data.frame(fecha=pred$fecha,variable=vars[j],clase=clase,horas_ataque=etiq$horas_ataque,SPE_global=pred$SPE,aporte=contr[,j],fraccion=ifelse(pred$SPE>0,contr[,j]/pred$SPE,NA_real_))))
guardar(long,'31_aportes_SPE_todos_dias_senales.csv'); guardar(long[long$clase=='FN',],'31_aportes_SPE_falsos_negativos.csv')
guardar(do.call(rbind,lapply(unique(clase),function(c){ix<-which(clase==c);data.frame(clase=c,n=length(ix),variable=vars,aporte_medio=colMeans(contr[ix,,drop=FALSE]),fraccion_media=colMeans(contr[ix,,drop=FALSE]/pred$SPE[ix]))})), '31_resumen_aportes_por_clase.csv')
# Separar error de bases (crudo vs suavizado) del residual MFPCA (suavizado vs proyeccion).
YY<-armar(XT); HR<-YY%*%V%*%t(V)
local<-list(); curvas<-list(); i<-0L
for(v in objetivo){j<-match(v,vars);idx<-((j-1)*24+1):(j*24)
 for(g in c('entrenamiento','test')){
  A<-if(g=='entrenamiento')RT[[v]] else raw[[v]]; B<-if(g=='entrenamiento')XT[[v]] else X[[v]]
  hat<-sweep((if(g=='entrenamiento')HR else Yhat)[,idx,drop=FALSE]*escala[[v]],2,as.numeric(modelo$medias_horarias[[v]]),'+')
  ebase<-sqrt(rowMeans((A-B)^2)); eres<-sqrt(rowMeans((B-hat)^2));
  i<-i+1L;local[[i]]<-data.frame(grupo=g,variable=v,fecha=rownames(A),RMSE_base=ebase,RMSE_residual_MFPCA=eres,NRMSE_base_referencia=ebase/sqrt(modelo$varianza_funcional_integrada[[v]]),NRMSE_residual_referencia=eres/sqrt(modelo$varianza_funcional_integrada[[v]]))
  # Train: dia mediano por error de base y dia maximo; test: todos los FN.
  ix<-if(g=='entrenamiento')unique(c(order(ebase)[ceiling(length(ebase)/2)],which.max(ebase))) else fn
  for(d in ix)curvas[[length(curvas)+1L]]<-data.frame(grupo=g,variable=v,fecha=rownames(A)[d],hora=0:23,observado=as.numeric(A[d,]),representado=as.numeric(B[d,]),reconstruido_MFPCA=as.numeric(hat[d,]))
 }
}
guardar(do.call(rbind,local),'31_errores_diarios_tres_senales.csv'); Q<-do.call(rbind,curvas);guardar(Q,'31_curvas_tres_senales.csv')
for(v in objetivo){q<-Q[Q$variable==v,]; dates<-unique(q$fecha);grDevices::png(file.path(gra,paste0('31_curvas_',v,'.png')),width=1500,height=1100,res=130);par(mfrow=c(3,2),mar=c(3.6,4,3,1));for(d in dates){z<-q[q$fecha==d,];matplot(z$hora,z[,c('observado','representado','reconstruido_MFPCA')],type='l',lty=c(1,2,3),col=c('black','steelblue','darkorange'),lwd=2,xlab='Hora',ylab=v,main=paste(z$grupo[1],d));legend('topright',c('Cruda','Base','MFPCA'),lty=1:3,col=c('black','steelblue','darkorange'),bty='n',cex=.7)};dev.off()}
writeLines(c('NRMSE de Paso 03 (bases) no es el NRMSE residual del modelo. Aqui se exportan ambos por dia; denominador fijo: desviacion funcional de referencia.', 'Tres falsos negativos analizados descriptivamente. Las contribuciones suman SPE, pero no identifican causalmente el ataque ni justifican excluir sensores usando test.', 'No se modifican bases, pesos ni umbral.'),file.path(repd,'31_nota_reconstruccion.txt'))
