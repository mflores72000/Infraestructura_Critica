# =============================================================================
# BATADAL V8 | PASO 20 - DEPENDENCIA TEMPORAL Y RESOLUCION DE CALIBRACION
# Solo usa scores normales del experimento principal y secundario; nunca test.
# Intervalos por bootstrap movil son DESCRIPTIVOS, no garantias frecuentistas
# bajo dependencia, cambios de regimen o seleccion retrospectiva.
# =============================================================================
options(stringsAsFactors=FALSE)
raiz<-normalizePath(getwd(),winslash='/',mustWork=TRUE)
tab<-file.path(raiz,'Resultados','Tablas')
repd<-file.path(raiz,'Resultados','Reportes')
gra<-file.path(raiz,'Resultados','Graficos')
requeridos<-file.path(tab,c('08_scores_alarmas_entrenamiento.csv',
 '08_scores_alarmas_calibracion.csv','19_scores_200_80_85.csv',
 '19_validacion_temporal_normales_200_80_85.csv'))
if(any(!file.exists(requeridos)))stop('PASO 20: ejecute 08 y 19 antes de continuar.')
leer<-function(p)utils::read.csv(p,stringsAsFactors=FALSE,check.names=FALSE)
principal_train<-leer(requeridos[1]);principal_cal<-leer(requeridos[2])
sec<-leer(requeridos[3]);secres<-leer(requeridos[4])
if(nrow(principal_train)!=255L || nrow(principal_cal)!=110L ||
 nrow(sec)!=365L || sum(sec$grupo=='verificacion_normal_no_utilizada')!=85L)
 stop('PASO 20: dimensiones inesperadas de los grupos normales.')
diagnosticar<-function(x,grupo,indicador){
  x<-as.numeric(x); n<-length(x)
  if(n<16 || any(!is.finite(x)))stop('PASO 20: scores invalidos.')
  ac<-stats::acf(x,plot=FALSE,lag.max=min(14L,n-1L))$acf
  get_ac<-function(k)if(length(ac)>k)as.numeric(ac[k+1L]) else NA_real_
  p<-tryCatch(stats::Box.test(x,lag=min(14L,n-1L),type='Ljung-Box')$p.value,
              error=function(e)NA_real_)
  data.frame(grupo=grupo,indicador=indicador,n=n,
   media=mean(x),mediana=stats::median(x),desviacion=stats::sd(x),
   IQR=stats::IQR(x),acf_1=get_ac(1L),acf_7=get_ac(7L),acf_14=get_ac(14L),
   p_Ljung_Box_14=p,
   interpretacion='exploratorio_serie_normal_dependencia_no_descartada',
   stringsAsFactors=FALSE)
}
res<-list()
for(ind in c('T2','SPE','FM','M')){
  res[[paste0('train_',ind)]]<-diagnosticar(principal_train[[ind]],'principal_entrenamiento_255',ind)
  res[[paste0('cal_',ind)]]<-diagnosticar(principal_cal[[ind]],'principal_calibracion_110',ind)
}
for(ind in c('T2','SPE'))for(g in unique(sec$grupo))
 res[[paste(g,ind,sep='_')]]<-diagnosticar(sec[[ind]][sec$grupo==g],g,ind)
temporal<-do.call(rbind,res);rownames(temporal)<-NULL
utils::write.csv(temporal,file.path(tab,'20_dependencia_temporal_3_particiones.csv'),row.names=FALSE)
# Media/mediana de scores normales sin convertir esas diferencias en
# pruebas parametricas que supongan independencia de los dias.
cambio<-do.call(rbind,lapply(c('T2','SPE','FM','M'),function(ind){
 a<-principal_train[[ind]];b<-principal_cal[[ind]]
 data.frame(indicador=ind,media_255=mean(a),media_110=mean(b),
 diferencia=mean(b)-mean(a),
 razon_cal_vs_train=mean(b)/mean(a),
 mediana_255=stats::median(a),mediana_110=stats::median(b),
 conclusion='cambio_descriptivo_sin_asumir_estacionariedad',stringsAsFactors=FALSE)
}))
utils::write.csv(cambio,file.path(tab,'20_cambios_regimen_normales.csv'),row.names=FALSE)
# Bootstrap movil de bloques sobre 85 dias NORMALES que no entraron en
# el reajuste de 200 ni en la calibracion de 80. Las alertas se congelaron.
set.seed(20261111L)
B<-1000L
bloques<-c(3L,7L,14L)
bootstrap_bloques<-function(x,L){
 n<-length(x)
 if(n<L)stop('PASO 20: bloque mayor que la serie.')
 starts<-seq_len(n-L+1L)
 vapply(seq_len(B),function(i){
  b<-unlist(lapply(sample(starts,ceiling(n/L),replace=TRUE),
                    function(s)seq.int(s,s+L-1L)),use.names=FALSE)
  mean(x[b[seq_len(n)]])
 },numeric(1))
}
val<-sec[sec$grupo=='verificacion_normal_no_utilizada',,drop=FALSE]
bs<-do.call(rbind,lapply(c('SPE','T2'),function(ind){
 al<-as.numeric(val[[paste0('alarma_',ind)]])
 do.call(rbind,lapply(bloques,function(L){
  bb<-bootstrap_bloques(al,L)
  data.frame(indicador=ind,longitud_bloque=L,replicas=B,
    dias_normales=length(al),alarmas_observadas=sum(al),
    tasa_observada=mean(al),
    p025_descriptivo=as.numeric(stats::quantile(bb,0.025,names=FALSE)),
    p975_descriptivo=as.numeric(stats::quantile(bb,0.975,names=FALSE)),
    lectura='variacion_remuestreo_no_intervalo_de_garantia',stringsAsFactors=FALSE)
 }))
}))
utils::write.csv(bs,file.path(tab,'20_bootstrap_bloques_falsas_alarmas_85_normales.csv'),
 row.names=FALSE)
# Resolucion empirica del orden: no depender de aproximacion continua.
resolucion<-data.frame(
 grupo=c('principal_110','secundario_80'),
 n_cal=c(110L,80L),
 alpha_individual=c(0.05,0.05),
 k=c(ceiling((110+1)*0.95),ceiling((80+1)*0.95)),
 k_bonferroni=c(ceiling((110+1)*(1-0.05/3)),
                ceiling((80+1)*(1-0.05/3))),
 muestreo='cola_empirica_de_scores_normales',
 advertencia='resolucion_finita_no_control_exacta_alfa_bajo_dependencia',
 stringsAsFactors=FALSE)
resolucion$bonferroni_mayor_que_n <- resolucion$k_bonferroni>resolucion$n_cal
utils::write.csv(resolucion,file.path(tab,'20_resolucion_empirica_umbrales.csv'),row.names=FALSE)
# AVISO: si k>n NO existe un estimador finito de ese orden; el proyecto principal
# aplica extremo 110/110 segun su regla Bonferroni operacional documentada.
reporte<-c('BATADAL V8 | PASO 20 - CALIBRACION Y DEPENDENCIA',
 'Se conservan los scores y umbrales de la evaluacion original sin reestimarlos.',
 'Los grupos 255/110 y 200/80/85 tienen funciones diferentes.',
 'La calibracion de 110 dias no es verificacion fuera de muestra.',
 'El bootstrap movil solo estudia variacion de la tasa observada en 85 normales.',
 'La dependencia serial invalida deducir garantias automaticas de 5% nominal.',
 'Una regla Bonferroni en el maximo de 110 no garantiza alfa/3 poblacional.',
 'NINGUNA prueba en este paso usa etiquetas del test ni afirma sensibilidad de ataques.',
 '',capture.output(print(cambio,row.names=FALSE)),
 '',capture.output(print(bs,row.names=FALSE)),
 '',capture.output(print(resolucion,row.names=FALSE)))
writeLines(reporte,file.path(repd,'20_informe_dependencia_y_calibracion.txt'))
grDevices::png(file.path(gra,'20_normales_entrenamiento_vs_calibracion_SPE.png'),
 width=1260,height=700,res=115)
x<-c(principal_train$SPE,principal_cal$SPE)
graphics::plot(seq_along(x),x,type='l',xlab='Dia normal dataset03, orden cronologico',
 ylab='SPE principal',main='SPE normal: ajuste 255 y calibracion 110')
graphics::abline(v=255.5,lty=3,col='grey40')
graphics::legend('topright',legend=c('SPE diario','Separacion entre ajuste y calibracion'),
 lty=c(1,3),col=c('black','grey40'),bty='n')
grDevices::dev.off()
cat('PASO 20 FINALIZADO: diagnósticos y bootstrap descriptivo sin test.\n')
