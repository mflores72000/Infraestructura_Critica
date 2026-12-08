source('Configuracion/Verificacion/funciones_revision.R',local=TRUE,encoding='UTF-8')
Yt<-armar(matrices('entrenamiento'));Yc<-armar(matrices('calibracion'))
centrar<-function(Z)sweep(Z,2,colMeans(Z),'-')
ks<-c(24L,25L,29L,33L,34L)
A<-svd(centrar(Yt[1:127,,drop=FALSE]),nu=0,nv=max(ks))$v
B<-svd(centrar(Yt[128:255,,drop=FALSE]),nu=0,nv=max(ks))$v
T<-svd(centrar(Yt),nu=0,nv=max(ks))$v;C<-svd(centrar(Yc),nu=0,nv=max(ks))$v
ang<-list();dist<-list();i<-0L
for(par in c('mitades_train','train_vs_cal_diagnostico'))for(k in ks){
 U<-if(par=='mitades_train')A else T;W<-if(par=='mitades_train')B else C
 U<-U[,seq_len(k),drop=FALSE];W<-W[,seq_len(k),drop=FALSE]
 co<-pmin(1,pmax(0,svd(crossprod(U,W),nu=0,nv=0)$d));th<-acos(co)
 df<-sqrt(2*sum(1-co^2)); direct<-sqrt(sum((tcrossprod(U)-tcrossprod(W))^2))
 stopifnot(abs(df-direct)<1e-7);i<-i+1L
 ang[[i]]<-data.frame(comparacion=par,K=k,angulo=seq_len(k),coseno=co,grados=th*180/pi)
 dist[[i]]<-data.frame(comparacion=par,K=k,coseno_medio=mean(co),coseno_minimo=min(co),angulo_maximo=max(th)*180/pi,distancia_F=df,distancia_F_normalizada=df/sqrt(2*k),distancia_operador=max(sin(th)))
}
D<-do.call(rbind,dist);old<-leer('21_estabilidad_angulos_K_24_34.csv'); d<-D[D$comparacion=='mitades_train',]
stopifnot(max(abs(d$coseno_minimo-old$coseno_minimo[match(d$K,old$K)]))<1e-7)
guardar(do.call(rbind,ang),'30_angulos_principales_completos.csv');guardar(D,'30_distancias_proyectores.csv')
# Comparar desplazamiento de medias en el espacio ponderado congelado. No modificar el detector.
V<-modelo$cargas; e<-function(Y)rowSums((Y-Y%*%V%*%t(V))^2)
sp<-list(entrenamiento=e(Yt),calibracion=e(Yc));stopifnot(max(abs(sp$entrenamiento-as.numeric(modelo$SPE_entrenamiento)))<1e-7)
# Frecuencias: recuperar alarmas congeladas del Paso 08; evitar recontar una igualdad
# de frontera al comparar scores recalculados con un umbral exportado a CSV.
rr<-do.call(rbind,lapply(names(sp),function(g){
 z<-sp[[g]]; ref<-readRDS(file.path(proc,paste0('08_alarmas_',g,'.rds')))
 stopifnot(identical(as.character(ref$fecha),rownames(if(g=='entrenamiento')Yt else Yc)),
           length(z)==nrow(ref),max(abs(z-as.numeric(ref$SPE)))<1e-8)
 a<-as.integer(ref$alarma_SPE_05);stopifnot(all(a %in% 0:1))
 data.frame(grupo=g,n=length(z),media=mean(z),mediana=median(z),IQR=IQR(z),q95=quantile(z,.95,names=FALSE),alarmas=sum(a),frecuencia=mean(a),ACF1=as.numeric(acf(z,plot=FALSE,lag.max=1)$acf[2]))
}))
ref_freq<-leer('08_frecuencias_referencia_255_110.csv')
ref_freq<-ref_freq[ref_freq$regla=='alarma_SPE_05',]
ix<-match(rr$grupo,ref_freq$grupo)
stopifnot(!anyNA(ix),all(rr$alarmas==ref_freq$dias_alarma[ix]),all(rr$n==ref_freq$n_dias[ix]),max(abs(rr$frecuencia-ref_freq$frecuencia_empirica[ix]))<1e-12)
guardar(rr,'30_deriva_y_frecuencias_normales.csv')
guardar(data.frame(variable=vars,desplazamiento_media_ponderada=vapply(seq_along(vars),function(j){idx<-((j-1)*24+1):(j*24);sqrt(sum((colMeans(Yc)[idx]-colMeans(Yt)[idx])^2))},numeric(1))), '30_deriva_media_por_senal.csv')
grDevices::png(file.path(gra,'30_angulos_principales_K29.png'),width=1300,height=750,res=130)
q<-do.call(rbind,ang);q<-q[q$K==29,];plot(1:29,q$grados[q$comparacion=='mitades_train'],type='b',pch=16,ylim=c(0,90),xlab='Indice del angulo principal',ylab='Grados',main='Estabilidad de subespacios K=29');lines(1:29,q$grados[q$comparacion=='train_vs_cal_diagnostico'],type='b',pch=17,col='steelblue');legend('topleft',c('Mitades train','Train vs calibracion (diagnostico)'),col=c('black','steelblue'),lty=1,pch=c(16,17),bty='n');dev.off()
writeLines(c('Pesos comunes del train completo; centrado interno de cada bloque solo para diagnostico.', 'Distancia Frobenius de proyectores y norma operador son invariantes a signos y rotaciones internas.', 'Calibracion no participa en ajuste original; su subespacio se calcula solo para diagnostico. No demuestra estacionariedad.'),file.path(repd,'30_interpretacion_estabilidad.txt'))
