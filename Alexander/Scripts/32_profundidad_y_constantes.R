source('Configuracion/Verificacion/funciones_revision.R',local=TRUE,encoding='UTF-8')
fm<-leer('07_FM_por_tanque_test.csv');tanks<-paste0('FM_L_T',1:7);D<-as.matrix(fm[,tanks]);stopifnot(identical(as.character(fm$fecha),as.character(pred$fecha)),max(abs(1-rowMeans(D)-pred$score_1_menos_FM))<1e-8)
clase<-ifelse(y==1,ifelse(pred$alarma_FM_05==1,'VP','FN'),ifelse(pred$alarma_FM_05==1,'FP','VN'))
long<-do.call(rbind,lapply(1:7,function(j)data.frame(fecha=pred$fecha,tanque=sub('FM_','',tanks[j]),etiqueta=y,clase_FM=clase,profundidad=D[,j],aporte_score=(1-D[,j])/7)))
guardar(long,'32_aportes_FM_por_tanque_dia.csv')
guardar(do.call(rbind,lapply(unique(clase),function(c){ix<-which(clase==c);data.frame(clase_FM=c,n=length(ix),tanque=sub('FM_','',tanks),profundidad_media=colMeans(D[ix,,drop=FALSE]),aporte_medio=colMeans((1-D[ix,,drop=FALSE])/7))})), '32_resumen_FM_por_tanque_clase.csv')
guardar(data.frame(fecha=pred$fecha,etiqueta=y,alarma_FM=pred$alarma_FM_05,score_media=1-rowMeans(D),score_minimo=1-apply(D,1,min),score_mediana=1-apply(D,1,median),brecha_minimo_media=rowMeans(D)-apply(D,1,min)), '32_diagnostico_dilucion_FM.csv')
# Todas las siete constantes, incluso aquellas sin cambios. No emitir alarma.
const<-as.character(modelo$constantes_excluidas);stopifnot(length(const)==7L)
train<-matrices('entrenamiento',FALSE);ref<-vapply(const,function(v){z<-unique(as.vector(train[[v]]));stopifnot(length(z)==1L);z},numeric(1))
co<-list();di<-list();i<-0L
for(g in c('entrenamiento','calibracion','dataset04','test')){X<-matrices(g,FALSE)
 for(v in const){M<-X[[v]];cambio<-M!=ref[[v]];i<-i+1L;n<-rowSums(cambio);co[[i]]<-data.frame(grupo=g,variable=v,valor_referencia=ref[[v]],dias=nrow(M),horas=ncol(M)*nrow(M),celdas_distintas=sum(cambio),dias_con_cambio=sum(n>0),max_diferencia=max(abs(M-ref[[v]])))
 di[[i]]<-data.frame(grupo=g,fecha=rownames(M),variable=v,horas_con_cambio=n,etiqueta=if(g=='test')y else NA_integer_,clase_SPE=if(g=='test')ifelse(y==1,ifelse(alarma==1,'VP','FN'),ifelse(alarma==1,'FP','VN')) else NA_character_)
 }}
C<-do.call(rbind,co);guardar(C,'32_constantes_resumen_7_senales.csv');guardar(do.call(rbind,di),'32_constantes_detalle_diario.csv')
old<-leer('14_anexo_senales_constantes_cambios.csv'); actual<-C[C$grupo=='test' & C$celdas_distintas>0,];stopifnot(nrow(actual)==3L,all(actual$celdas_distintas==old$celdas_distintas_de_constante_entrenamiento[match(actual$variable,old$variable)]))
writeLines(c('FM principal: media de siete profundidades, contribuciones (1-D)/7. Minimo/mediana se describen sin elegir regla.', 'Constantes: conteos de cambios exactos respecto a referencia en los cuatro grupos, sin emitir alarma.', 'Extension futura: fijar tolerancia por precision del instrumento y persistencia usando solo normales nuevos; calibrar conjuntamente antes de evaluar en datos nuevos. No validada ni implementada como alarma.'),file.path(repd,'32_nota_tanques_y_constantes.txt'))
