# BATADAL | 25 - ESTABILIDAD DE CALIBRACION SPE (solo normales)
# No lee el conjunto test ni dataset04 y nunca reestima el modelo principal.
options(stringsAsFactors=FALSE)
raiz <- normalizePath(getwd(),winslash='/',mustWork=TRUE)
if(!file.exists(file.path(raiz,'Scripts','08_calibrar_umbrales_diarios.R')))
  stop('Abra BATADAL_Reproducible.Rproj en la raiz del proyecto.')
tab <- file.path(raiz,'Resultados','Tablas')
repd <- file.path(raiz,'Resultados','Reportes')
graf <- file.path(raiz,'Resultados','Graficos')
for(d in c(tab,repd,graf))dir.create(d,recursive=TRUE,showWarnings=FALSE)
fs <- file.path(tab,'08_scores_alarmas_calibracion.csv')
fu <- file.path(tab,'08_umbrales_calibrados.csv')
if(!all(file.exists(c(fs,fu))))stop('Paso 25 requiere el Paso 08 ya ejecutado.')
cal<-utils::read.csv(fs,stringsAsFactors=FALSE,check.names=FALSE)
lim<-utils::read.csv(fu,stringsAsFactors=FALSE,check.names=FALSE)
if(!all(c('grupo','fecha','SPE') %in% names(cal)) || nrow(cal)!=110L ||
   any(cal$grupo!='calibracion'))stop('Calibracion 08 no coincide con el protocolo.')
fechas<-as.Date(as.character(cal$fecha),format='%Y-%m-%d')
if(anyNA(fechas) || anyDuplicated(fechas) || any(as.integer(diff(fechas))!=1L))
 stop('Fechas de calibracion invalidas o discontinuas.')
x<-as.numeric(cal$SPE)
if(any(!is.finite(x)) || any(x<0))stop('SPE de calibracion no valido.')
ref<-lim[lim$indicador=='SPE' & lim$regla=='individual_05',,drop=FALSE]
if(nrow(ref)!=1L || ref$n_calibracion!=110L || ref$rango_k!=106L ||
   abs(ref$alpha_nominal-0.05)>1e-12)stop('Regla 08 distinta de la original.')
alpha<-0.05
indice<-function(n)as.integer(ceiling((n+1)*(1-alpha)))
limite<-function(v){ k<-indice(length(v)); if(k>length(v))return(Inf)
  unname(sort(v)[k]) }
u0<-limite(x)
if(!isTRUE(all.equal(u0,as.numeric(ref$umbral),tolerance=1e-10)))
 stop('El umbral SPE no reproduce exactamente la regla original.')
if(!identical(vapply(c(60L,80L,100L,110L),indice,integer(1)),
              c(58L,77L,96L,106L)))stop('Test unitario del estadistico de orden.')
# 94 ventanas cronologicas; NO son replicas independientes.
tamanos<-c(60L,80L,100L,110L)
ventanas<-do.call(rbind,lapply(tamanos,function(m){
 do.call(rbind,lapply(seq_len(111L-m),function(i){
  j<-i+m-1L;u<-limite(x[i:j])
  data.frame(n_dias=m,ventana=i,fecha_inicio=as.character(fechas[i]),
    fecha_fin=as.character(fechas[j]),indice_orden=indice(m),
    umbral_SPE=u,umbral_original=u0,diferencia_absoluta=u-u0,
    diferencia_relativa_pct=100*(u-u0)/u0)
 }))
}))
rownames(ventanas)<-NULL
if(nrow(ventanas)!=94L || any(!is.finite(ventanas$umbral_SPE)))
 stop('Numero de ventanas o umbrales invalido.')
resumen<-do.call(rbind,lapply(tamanos,function(m){
 q<-ventanas[ventanas$n_dias==m,,drop=FALSE]
 data.frame(n_dias=m,n_ventanas=nrow(q),k=indice(m),
   mediana_umbral=median(q$umbral_SPE),minimo_umbral=min(q$umbral_SPE),
   maximo_umbral=max(q$umbral_SPE),
   p05_umbral=unname(quantile(q$umbral_SPE,0.05,type=7)),
   p95_umbral=unname(quantile(q$umbral_SPE,0.95,type=7)),
   mediana_diferencia_pct=median(q$diferencia_relativa_pct),
   max_abs_diferencia_pct=max(abs(q$diferencia_relativa_pct)),
   umbral_referencia=u0)
}))
rownames(resumen)<-NULL
# Remuestreo por bloques moviles sin desplazamientos ni envoltura circular.
# PRNG Park-Miller independiente de version de R; usa numeros exactos bajo 2^53.
B<-2000L; longitudes<-c(7L,14L)
generar_bloques<-function(v,L,B){
 n<-length(v); nb<-as.integer(ceiling(n/L));nstart<-n-L+1L
 estado<-as.double(20261117L+L)
 proximo<-function(){
  estado<<-(estado*48271) %% 2147483647
  as.integer(floor((estado/2147483647)*nstart)+1L)
 }
 vapply(seq_len(B),function(b){
  inicios<-vapply(seq_len(nb),function(j)proximo(),integer(1))
  samplev<-unlist(lapply(inicios,function(i)v[i:(i+L-1L)]),use.names=FALSE)
  limite(samplev[seq_len(n)])
 },numeric(1))
}
boot<-do.call(rbind,lapply(longitudes,function(L){
 v<-generar_bloques(x,L,B)
 data.frame(longitud_bloque=L,replica=seq_len(B),umbral_SPE=v,
   diferencia_relativa_pct=100*(v-u0)/u0)
}))
rownames(boot)<-NULL
if(nrow(boot)!=4000L || any(!is.finite(boot$umbral_SPE)))
 stop('Bootstrap incompleto o no finito.')
resboot<-do.call(rbind,lapply(longitudes,function(L){
 v<-boot$umbral_SPE[boot$longitud_bloque==L]
 q<-unname(quantile(v,c(.025,.5,.975),type=7))
 data.frame(longitud_bloque=L,n_dias=110L,replicas=B,
  umbral_original=u0,mediana_boot=q[2],limite_inf_descriptivo=q[1],
  limite_sup_descriptivo=q[3],desviacion_boot=sd(v),
  amplitud_relativa_pct=100*(q[3]-q[1])/u0,
  tipo_intervalo='percentiles_descriptivos_sin_cobertura_garantizada')
}))
rownames(resboot)<-NULL
escribir<-function(x,n)utils::write.csv(x,file.path(tab,n),row.names=FALSE)
escribir(ventanas,'25_ventanas_cronologicas_SPE.csv')
escribir(resumen,'25_resumen_estabilidad_SPE.csv')
escribir(boot,'25_bootstrap_bloques_SPE.csv')
escribir(resboot,'25_resumen_bootstrap_SPE.csv')
escribir(data.frame(control=c('n_calibracion','k_original','umbral_original',
 'n_ventanas','n_bootstrap','MD5_scores_calibracion','MD5_umbrales_originales'),
 resultado=c('110','106',sprintf('%.12f',u0),'94','4000',
 unname(tools::md5sum(fs)),unname(tools::md5sum(fu)))),
 '25_controles_reproducibilidad_SPE.csv')
png(file.path(graf,'25_umbrales_SPE_ventanas_cronologicas.png'),width=1420,height=820,res=125)
plot(1,1,type='n',xlim=c(1,110),ylim=range(c(ventanas$umbral_SPE,u0)),
 xlab='Dia inicial de la ventana (calibracion normal)',ylab='Limite superior SPE',
 main='Estabilidad del umbral SPE: ventanas cronologicas')
cols<-c('#20769F','#B16D2B','#408A63','#925784')
for(j in seq_along(tamanos)){
 q<-ventanas[ventanas$n_dias==tamanos[j],]
 lines(q$ventana,q$umbral_SPE,type='b',pch=16,cex=.45,col=cols[j],lwd=1.6)
}
abline(h=u0,lty=2,lwd=2)
legend('topright',legend=c(paste(tamanos,'dias'),'Umbral original'),
 col=c(cols,'black'),lty=c(rep(1,4),2),bty='n',cex=.85)
dev.off()
png(file.path(graf,'25_bootstrap_bloques_umbral_SPE.png'),width=1400,height=800,res=125)
boxplot(split(boot$umbral_SPE,boot$longitud_bloque),
 col=c('#C6DDEA','#F1D8BC'),xlab='Longitud de bloque (dias)',
 ylab='Umbral SPE remuestreado',main='Incertidumbre descriptiva de calibracion SPE')
abline(h=u0,lty=2,lwd=2)
legend('topright',legend='Umbral original',lty=2,lwd=2,bty='n')
dev.off()
informe<-c('BATADAL | ESTABILIDAD DE CALIBRACION SPE EN DIAS NORMALES',
 paste('Ejecutado:',Sys.time()),'Sin test, dataset04 ni modificaciones del modelo.',
 paste('Umbral original:',format(u0,digits=12)),'Regla k=ceil((m+1)*0.95).',
 '94 ventanas solapadas. No hay independencia entre ventanas.',
 'Bootstrap movil: 7/14 dias; 2.000 replicas por longitud.',
 'Percentiles descriptivos, NO intervalos garantizados bajo dependencia.',
 '',capture.output(print(resumen,row.names=FALSE)),
 '',capture.output(print(resboot,row.names=FALSE)),
 'Resultados de sensibilidad descriptiva, no calibracion de un nuevo detector.')
writeLines(informe,file.path(repd,'25_informe_estabilidad_SPE.txt'),useBytes=TRUE)
cat('\nPASO 25 COMPLETADO: umbral principal = ',signif(u0,8),
 ' | 94 ventanas | 4000 replicas bootstrap.\n',sep='')
