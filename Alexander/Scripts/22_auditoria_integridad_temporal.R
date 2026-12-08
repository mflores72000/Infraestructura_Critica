# =============================================================================
# BATADAL V8 | PASO 22 - INTEGRIDAD DE TIMESTAMPS Y HUSO HORARIO
# Se conservan literalmente los DATETIME originales; UTC se usa solo para
# parsear sin desplazamiento horario. No se atribuye un huso OFICIAL al dataset.
# =============================================================================
options(stringsAsFactors=FALSE)
raiz<-normalizePath(getwd(),winslash='/',mustWork=TRUE)
tab<-file.path(raiz,'Resultados','Tablas')
repd<-file.path(raiz,'Resultados','Reportes')
fns<-c(dataset03='BATADAL_training_dataset03.csv',
 dataset04='BATADAL_training_dataset04.csv',test='BATADAL_test_dataset.csv')
files<-file.path(raiz,'Datos','Originales',unname(fns))
if(any(!file.exists(files)))stop('PASO 22: faltan CSV originales.')
reg<-list();dias<-list()
for(i in seq_along(fns)){
 nm<-names(fns)[i]
 x<-utils::read.csv(files[i],stringsAsFactors=FALSE,check.names=FALSE,
                    fileEncoding='UTF-8-BOM')
 t<-trimws(as.character(x$DATETIME))
 formato<-all(grepl('^[0-9]{2}/[0-9]{2}/[0-9]{2} [0-9]{2}$',t))
 if(!formato)stop('PASO 22: DATETIME inesperado en ',nm)
 d<-as.POSIXct(t,format='%d/%m/%y %H',tz='UTC')
 if(anyNA(d))stop('PASO 22: fecha ilegible en ',nm)
 ds<-format(d,'%Y-%m-%d',tz='UTC')
 hs<-as.integer(format(d,'%H',tz='UTC'))
 df<-do.call(rbind,lapply(unique(ds),function(f){
  ii<-which(ds==f)
  data.frame(conjunto=nm,fecha=f,n_registros=length(ii),
    n_horas_distintas=length(unique(hs[ii])),
    rango_00_23=identical(sort(hs[ii]),0:23),
    duplicados_horarios=length(ii)-length(unique(hs[ii])),
    stringsAsFactors=FALSE)
 }))
 df$dia_usable<-df$n_registros==24L & df$n_horas_distintas==24L & df$rango_00_23
 dias[[nm]]<-df
 reg[[nm]]<-data.frame(conjunto=nm,archivo=unname(fns[i]),
 filas=nrow(x),fechas_observadas=length(unique(ds)),
 dias_completos=sum(df$dia_usable),dias_incompletos=sum(!df$dia_usable),
 fechahora_duplicada=sum(duplicated(t)),
 cronologia_no_decreciente=all(diff(as.numeric(d))>=0),
 primera_marca=t[1L],ultima_marca=tail(t,1L),
 MD5=unname(tools::md5sum(files[i])),
 DATETIME_incluye_huso_en_texto=FALSE,
 huso_oficial_documentado_en_CSV=FALSE,
 convencion_parseo='UTC_sin_conversion_horaria',
 nota='El CSV no permite inferir el huso horario oficial.',
 stringsAsFactors=FALSE)
}
reg<-do.call(rbind,reg);row.names(reg)<-NULL
dias<-do.call(rbind,dias);row.names(dias)<-NULL
if(!identical(as.integer(reg$dias_completos),c(365L,174L,87L)) ||
   !identical(as.integer(reg$filas),c(8761L,4177L,2089L)))
 stop('PASO 22: discrepancia con el inventario BATADAL.')
utils::write.csv(reg,file.path(tab,'22_auditoria_huso_y_fechas_originales.csv'),row.names=FALSE)
utils::write.csv(dias,file.path(tab,'22_completitud_horaria_por_dia.csv'),row.names=FALSE)
# Verificacion documental de consistencia de la convención de ventanas.
ep<-file.path(tab,'09_auditoria_7_eventos.csv')
if(!file.exists(ep))stop('PASO 22: falta auditoria de episodios (09).')
window<-utils::read.csv(ep,stringsAsFactors=FALSE)
if(nrow(window)!=7L || sum(as.numeric(window$horas_reconstruidas))!=407L)
 stop('PASO 22: 7 episodios/407 horas documentadas no coinciden.')
writeLines(c('BATADAL V8 | PASO 22 - AUDITORIA TEMPORAL',
 'Se auditaron las marcas textuales originales sin desplazarlas.',
 'Cada dia de evaluacion utiliza horas 00:00 a 23:00.',
 'Los episodios documentales se cuentan con extremos horarios inclusivos.',
 'UTC es una convencion del parser en R, NO una afirmacion de zona del sistema C-Town.',
 'La zona oficial no se encuentra especificada dentro de los CSV:',
 'si se necesita una afirmacion geografica, se requiere una fuente externa verificable.',
 '',capture.output(print(reg,row.names=FALSE))),
 file.path(repd,'22_informe_calidad_temporal.txt'))
cat('PASO 22 FINALIZADO: fechas originales y convencion horaria auditadas.\n')
