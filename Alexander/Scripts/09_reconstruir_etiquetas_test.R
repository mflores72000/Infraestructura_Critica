# =============================================================================
# BATADAL | PASO 09 - ETIQUETAS DIARIAS OFICIALES Y AUDITORIA POR EPISODIO
# Continuidad: 00 -> 01 -> 02 -> 03 -> 04 -> 05 -> 06 -> 07 -> 08 -> 09
# =============================================================================
# SOLO EVALUACION: no modifica modelos, curvas, scores, umbrales ni alarmas.
# Fuente: Taormina et al. (2018), tabla 3 de ataques 8-14 en test:
# https://purehost.bath.ac.uk/ws/portalfiles/portal/184221771/BATADALmanuscript1.pdf
# Nota crucial: intervalos cerrados [inicio, fin] en lecturas HORARIAS.
# Ejemplo: ataque 9 termina 02/02/2017 00 (la hora 00 esta incluida).
# La variable binaria diaria es 1 si existe >=1 lectura horaria afectada.
# El algoritmo NO produce alarmas por hora: una etiqueta por dia completo.
# =============================================================================
options(stringsAsFactors = FALSE)
raiz <- normalizePath(getwd(), winslash = '/', mustWork = TRUE)
proc <- file.path(raiz,'Datos','Procesados')
tab <- file.path(raiz,'Resultados','Tablas')
rep_dir <- file.path(raiz,'Resultados','Reportes')
for(d in c(proc,tab,rep_dir)) dir.create(d,recursive=TRUE,showWarnings=FALSE)
paths <- c(
  meta02=file.path(proc,'02_metadatos_matrices.rds'),
  alarmas08=file.path(proc,'08_alarmas_test.rds'),
  reglas08=file.path(raiz,'Modelos','08_reglas_umbrales_diarios.rds'),
  manifest08=file.path(proc,'08_manifiesto_calibracion.rds'),
  auditoria01=file.path(tab,'01_auditoria_por_dia.csv'),
  testcsv=file.path(raiz,'Datos','Originales','BATADAL_test_dataset.csv')
)
if(any(!file.exists(paths))) stop('Archivos faltantes:\n',paste(paths[!file.exists(paths)],collapse='\n'))
meta <- readRDS(paths[['meta02']]); a08 <- readRDS(paths[['alarmas08']]);
reglas <- readRDS(paths[['reglas08']]); man08 <- readRDS(paths[['manifest08']]);
if(!isTRUE(reglas$sin_etiquetas) || !isTRUE(reglas$sin_reajuste) ||
   !isTRUE(man08$no_evalua_test) || !isTRUE(man08$sin_ajuste_nuevo))
  stop('No consta la congelacion previa de reglas del Paso 08.')
if(!identical(as.character(meta$fechas$test),as.character(a08$fecha)) ||
   nrow(a08)!=87L || anyDuplicated(a08$fecha) ||
   !identical(as.character(a08$grupo),rep('test',87L)))
  stop('Desalineacion de fechas o estructura entre Pasos 02 y 08.')
if(!identical(unname(as.character(tools::md5sum(paths[['reglas08']]))),
              as.character(man08$md5_reglas)))
  stop('Las reglas 08 se modificaron: no se permite etiquetar sobre otra version.')
# Comprobar que 08_alarmas_test.rds no cambio despues de guardar su manifiesto.
md5_08_test <- unname(as.character(tools::md5sum(paths[['alarmas08']])))
nombres_md5 <- basename(names(man08$md5_salidas))
ix_md5 <- which(nombres_md5 == '08_alarmas_test.rds')
if(length(ix_md5)!=1L) stop('Manifiesto del Paso 08 sin firma de test.')
md5_man_test <- unname(as.character(man08$md5_salidas[[ix_md5]]))
if(!identical(md5_08_test,md5_man_test))
  stop('El fichero de alarmas test del Paso 08 fue modificado.')

# Tabla 3 del articulo de BATADAL: horas de inicio y fin (formato UTC convencional,
# NO conversion de zonas horarias). Se preserva el tiempo tal como se publica.
ventanas <- data.frame(
  ID_ataque=8:14,
  inicio=c('16/01/2017 09','30/01/2017 08','09/02/2017 03',
           '12/02/2017 01','24/02/2017 05','10/03/2017 14','25/03/2017 20'),
  fin=c('19/01/2017 06','02/02/2017 00','10/02/2017 09',
        '13/02/2017 07','28/02/2017 08','13/03/2017 21','27/03/2017 01'),
  horas_oficiales=c(70L,65L,31L,31L,100L,80L,30L),
  stringsAsFactors=FALSE)
parseo <- function(x) {
  y <- as.POSIXct(x,format='%d/%m/%Y %H',tz='UTC')
  if(anyNA(y))stop('Fechas oficiales ilegibles.')
  y
}
ini <- parseo(ventanas$inicio); fin <- parseo(ventanas$fin)
if(any(fin<ini) || any(as.numeric(difftime(fin,ini,units='hours'))+1 != ventanas$horas_oficiales))
  stop('Las ventanas no concuerdan con las duraciones oficiales inclusivas.')

# Lecturas originales del test para establecer exactamente que horas quedaron
# observadas; la observacion terminal del 01/04/2017 se excluye por ser dia incompleto.
x <- utils::read.csv(paths[['testcsv']],check.names=FALSE,stringsAsFactors=FALSE,
                     fileEncoding='UTF-8-BOM')
names(x) <- trimws(names(x))
if(!'DATETIME' %in% names(x)) stop('DATETIME no encontrado en el test original.')
txt <- trimws(as.character(x$DATETIME))
if(any(!grepl('^[0-9]{2}/[0-9]{2}/[0-9]{2} [0-9]{2}$',txt)))
  stop('Formato DATETIME inesperado en test.')
fechas_h <- as.POSIXct(txt,format='%d/%m/%y %H',tz='UTC')
if(anyNA(fechas_h) || anyDuplicated(txt)) stop('DATETIME test invalido o duplicado.')
fechas_d <- format(fechas_h,'%Y-%m-%d',tz='UTC')
aud <- utils::read.csv(paths[['auditoria01']],stringsAsFactors=FALSE)
aud <- aud[aud$conjunto=='test',,drop=FALSE]
dias <- as.character(meta$fechas$test)
if(length(dias)!=87L || anyDuplicated(dias) ||
   !setequal(dias,as.character(aud$fecha[aud$util_sin_faltantes])) ||
   !identical(dias,as.character(a08$fecha)))
  stop('Las fechas del Paso 01, 02 y 08 no coinciden.')
idx <- which(fechas_d %in% dias)
if(length(idx)!=87L*24L)stop('Test no contiene 87 dias x 24 horas.')
fh <- fechas_h[idx]; dd <- fechas_d[idx]
if(!all(vapply(dias,function(d) {
  hs <- as.integer(format(fh[dd==d],'%H',tz='UTC'))
  length(hs)==24L && identical(sort(hs),0:23)
},logical(1)))) stop('Alguna fecha test no tiene las horas 00..23.')

# Comparacion cerrada en los timestamps horarios; no redondear extremos.
marcador <- vapply(seq_len(nrow(ventanas)),function(j)
  fh>=ini[j] & fh<=fin[j],logical(length(fh)))
colnames(marcador) <- paste0('ataque_',ventanas$ID_ataque)
if(any(rowSums(marcador)>1L))stop('Episodios oficiales superpuestos.')
horas_inc <- colSums(marcador)
if(!identical(as.integer(horas_inc),as.integer(ventanas$horas_oficiales)))
  stop('Horas marcadas no coinciden con las duraciones oficiales: revise la fuente.')

y <- data.frame(fecha=dias,ATT_FLAG_dia=integer(length(dias)),
                horas_ataque=integer(length(dias)),
                n_horas=rep(24L,length(dias)),
                dia_completo=rep(TRUE,length(dias)),
                IDs_ataque=rep('',length(dias)), stringsAsFactors=FALSE)
for(i in seq_along(dias)) {
  ii <- which(dd==dias[[i]])
  y$horas_ataque[i] <- sum(rowSums(marcador[ii,,drop=FALSE])>0L)
  y$ATT_FLAG_dia[i] <- as.integer(y$horas_ataque[i]>0L)
  ids <- ventanas$ID_ataque[colSums(marcador[ii,,drop=FALSE])>0L]
  y$IDs_ataque[i] <- paste(ids,collapse=';')
}
por_evento <- data.frame(
  ID_ataque=ventanas$ID_ataque, inicio=ventanas$inicio, fin=ventanas$fin,
  horas_documentadas=ventanas$horas_oficiales,
  horas_reconstruidas=as.integer(horas_inc),
  dias_afectados=vapply(seq_len(nrow(ventanas)), function(j)
    length(unique(dd[marcador[,j]])),integer(1)),
  stringsAsFactors=FALSE)
if(sum(y$ATT_FLAG_dia)!=24L || sum(y$ATT_FLAG_dia==0L)!=63L ||
   sum(y$horas_ataque)!=sum(ventanas$horas_oficiales) ||
   nrow(y)!=87L || anyNA(y))
  stop('Control de etiquetas fallo: se esperan 24 dias positivos y 63 negativos.')

# Las etiquetas estan aisladas: no se une con scores aqui ni se calcula rendimiento.
utils::write.csv(ventanas,file.path(tab,'09_ventanas_oficiales_test.csv'),row.names=FALSE)
utils::write.csv(y,file.path(tab,'09_etiquetas_diarias_test.csv'),row.names=FALSE)
utils::write.csv(por_evento,file.path(tab,'09_auditoria_7_eventos.csv'),row.names=FALSE)
saveRDS(y,file.path(proc,'09_etiquetas_diarias_test.rds'),compress='xz')
manifest09 <- list(paso=9L,n_test=87L,n_positivos=24L,n_negativos=63L,
  n_eventos=7L,intervalos='inicio_y_fin_inclusivos_en_timestamps_horarios',
  md5_entrada_08=md5_08_test,
  md5_reglas_08=unname(as.character(tools::md5sum(paths[['reglas08']]))),
  md5_etiquetas=unname(tools::md5sum(file.path(proc,'09_etiquetas_diarias_test.rds'))),
  no_modifica_modelo=TRUE,no_modifica_umbrales=TRUE,solo_evaluacion=TRUE)
saveRDS(manifest09,file.path(proc,'09_manifiesto_etiquetas.rds'),compress='xz')
writeLines(c('BATADAL | PASO 09 | ETIQUETAS OFICIALES TEST',
  'Fuente: Taormina et al. (2018), Tabla 3, episodios 8-14.',
  'https://purehost.bath.ac.uk/ws/portalfiles/portal/184221771/BATADALmanuscript1.pdf',
  'Regla: horas documentadas entre inicio y fin, ambos incluidos.',
  'Una etiqueta por dia; 24 horas observadas por dia.',
  'Test: 87 dias, 24 positivos, 63 negativos; siete episodios.',
  'Los intervalos horarios SOLO definen verdad de referencia; NO alarmas horarias.',
  'Test ya explorado historicamente: evaluacion retrospectiva no ciega.',
  'No se han recalculado scores, umbrales ni hiperparametros.',
  'Pendiente: sensibilidad de pesos Paso 05 respecto al articulo.'),
  file.path(rep_dir,'09_informe_reconstruccion_etiquetas.txt'))
cat('\n=== CONTINUIDAD PASO 08 -> 09 ===\n')
cat('Reglas 08 congeladas (MD5): ',md5_08_test,'\n',sep='')
cat('Días test: ',nrow(y),' | 24 h/día: TRUE\n',sep='')
cat('\n=== VENTANAS OFICIALES Y HORAS MARCADAS ===\n'); print(por_evento,row.names=FALSE)
cat('\n=== ETIQUETAS DIARIAS TEST ===\n')
cat('Positivos: ',sum(y$ATT_FLAG_dia),' | Negativos: ',sum(y$ATT_FLAG_dia==0L),
    ' | Total: ',nrow(y),'\n',sep='')
cat('Horas atacadas documentadas: ',sum(y$horas_ataque),'\n',sep='')
cat('PASO 09 FINALIZADO. Siguiente: Paso 10, evaluacion retrospectiva.\n')
