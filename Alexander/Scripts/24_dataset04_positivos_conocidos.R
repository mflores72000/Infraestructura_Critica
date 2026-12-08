# ==============================================================================
# BATADAL | PASO 24: EVALUACION PARCIAL DE POSITIVOS CONOCIDOS
# 
# - ATT_FLAG = 1 identifica registros positivos conocidos de dataset04.
# - ATT_FLAG = -999 es etiqueta desconocida, NUNCA negativo confirmado.
# - Una observacion/dia tiene 24 horas y una unica alarma por metodo.
# - Se utilizan EXCLUSIVAMENTE scores y alarmas CONGELADOS de pasos 08, 11 y 12.
# - Se comprueba que cada alarma coincide con su umbral preexistente.
# - No se ajustan modelos/umbrales ni se calculan FP, TN, F1, precision,
#   especificidad o AUC en dataset04.
# - Variantes del Paso 12 son exploratorias POST-TEST, no confirmatorias.
# ==============================================================================
options(stringsAsFactors=FALSE)
raiz <- normalizePath(getwd(), winslash='/', mustWork=TRUE)
if (!file.exists(file.path(raiz,'Scripts','08_calibrar_umbrales_diarios.R')))
  stop('PASO 24: abrir la carpeta raiz del proyecto BATADAL en RStudio.')
tab <- file.path(raiz,'Resultados','Tablas')
gra <- file.path(raiz,'Resultados','Graficos')
repd <- file.path(raiz,'Resultados','Reportes')
proc <- file.path(raiz,'Datos','Procesados')
for (p in c(tab,gra,repd,proc)) dir.create(p, recursive=TRUE,showWarnings=FALSE)

archivos <- c(
  original='Datos/Originales/BATADAL_training_dataset04.csv',
  funcional='Resultados/Tablas/08_scores_alarmas_dataset04.csv',
  umbrales_funcional='Resultados/Tablas/08_umbrales_calibrados.csv',
  pca='Resultados/Tablas/11_scores_PCA_dataset04.csv',
  umbrales_pca='Resultados/Tablas/11_umbrales_PCA.csv',
  funcional_v10='Resultados/Tablas/12_scores_MFPCA_V10_dataset04.csv',
  pca_sd10='Resultados/Tablas/12_scores_PCA_SD10_dataset04.csv',
  pca_2dec='Resultados/Tablas/12_scores_PCA_2DEC_dataset04.csv',
  umbrales_variantes='Resultados/Tablas/12_umbrales_escenarios.csv'
)
rutas <- setNames(file.path(raiz, unname(archivos)),names(archivos))
if (any(!file.exists(rutas)))
  stop('PASO 24: entradas no disponibles: ',
       paste(names(rutas)[!file.exists(rutas)],collapse=', '),
       '. Ejecute antes los pasos 08, 11 y 12.')

leer_csv <- function(f){
  x <- utils::read.csv(f,check.names=FALSE,stringsAsFactors=FALSE,
                       fileEncoding='UTF-8-BOM')
  names(x) <- trimws(names(x))
  if (anyDuplicated(names(x))) stop('PASO 24: encabezados repetidos en ',basename(f))
  x
}
x <- leer_csv(rutas[['original']])
if (!all(c('DATETIME','ATT_FLAG') %in% names(x)))
  stop('PASO 24: se requieren DATETIME y ATT_FLAG en dataset04.')
if (nrow(x)!=4177L) stop('PASO 24: se esperaban 4177 registros horarios.')
fechas <- as.POSIXct(trimws(as.character(x$DATETIME)),
                     format='%d/%m/%y %H',tz='UTC')
if (anyNA(fechas)) stop('PASO 24: marcas DATETIME ilegibles.')
fecha_txt <- format(fechas,'%Y-%m-%d',tz='UTC')
hora <- as.integer(format(fechas,'%H',tz='UTC'))
flag <- suppressWarnings(as.integer(trimws(as.character(x$ATT_FLAG))))
if (anyNA(flag) || any(!flag %in% c(-999L,0L,1L)))
  stop('PASO 24: valores ATT_FLAG distintos de -999, 0 y 1.')
if (anyDuplicated(as.character(fechas)))
  stop('PASO 24: existen marcas horarias duplicadas en dataset04.')
indices <- split(seq_along(fecha_txt),fecha_txt)
completo <- vapply(indices,function(i){
  length(i)==24L && !anyNA(hora[i]) && identical(sort(hora[i]),0:23)
},logical(1))
if (sum(completo)!=174L || sum(!completo)!=1L)
  stop('PASO 24: se esperaban 174 dias completos y 1 incompleto.')
indices <- indices[completo]
indice_dia <- names(indices)
# Dia positivo conocido: al menos una de sus horas presenta ATT_FLAG=1.
# Dia restante: sin positivo conocido, pero NO negativo verificado.
labels <- data.frame(
  fecha=indice_dia,
  horas_positivas_conocidas=vapply(indices,function(i)sum(flag[i]==1L),integer(1)),
  horas_de_etiqueta_desconocida=vapply(indices,function(i)sum(flag[i]==-999L),integer(1)),
  horas_con_etiqueta_cero=vapply(indices,function(i)sum(flag[i]==0L),integer(1)),
  stringsAsFactors=FALSE
)
labels$positivo_conocido <- as.integer(labels$horas_positivas_conocidas>0L)
labels$interpretacion <- ifelse(labels$positivo_conocido==1L,
                                'positivo_conocido','sin_positivo_conocido_no_es_negativo')
labels <- labels[order(labels$fecha),,drop=FALSE]
rownames(labels) <- NULL
if (nrow(labels)!=174L || sum(labels$positivo_conocido)!=13L ||
    sum(flag==1L)!=219L || sum(labels$horas_positivas_conocidas)!=219L)
  stop('PASO 24: no se reproducen 174 dias, 13 positivos o 219 horas etiquetadas 1.')

leer_scores <- function(nombre){
  z <- leer_csv(rutas[[nombre]])
  if (!('fecha' %in% names(z)) || nrow(z)!=174L)
    stop('PASO 24: fechas/dimensiones invalidas en ',nombre)
  if ('grupo' %in% names(z) && any(z$grupo!='dataset04'))
    stop('PASO 24: hay filas de otros conjuntos en ',nombre)
  z$fecha <- as.character(z$fecha)
  if (anyNA(as.Date(z$fecha)) || anyDuplicated(z$fecha) ||
      !setequal(z$fecha,labels$fecha))
    stop('PASO 24: las fechas del conjunto ',nombre,' no coinciden con dataset04.')
  z <- z[match(labels$fecha,z$fecha),,drop=FALSE]
  if (!identical(z$fecha,labels$fecha))stop('PASO 24: fallo al alinear fechas.')
  rownames(z)<-NULL
  z
}
fuentes <- c('funcional','pca','funcional_v10','pca_sd10','pca_2dec')
dat <- setNames(lapply(fuentes,leer_scores),fuentes)
umb08 <- leer_csv(rutas[['umbrales_funcional']])
umb11 <- leer_csv(rutas[['umbrales_pca']])
umb12 <- leer_csv(rutas[['umbrales_variantes']])

limite_unico <- function(d,criterio,contexto){
  k <- which(criterio)
  if(length(k)!=1L)stop('PASO 24: umbral ambiguo o faltante en ',contexto)
  u <- as.numeric(d$umbral[k])
  if(!is.finite(u))stop('PASO 24: umbral no finito en ',contexto)
  u
}
ver_binaria <- function(x,contexto){
  if(is.logical(x))return(as.integer(x))
  t<-suppressWarnings(as.integer(as.character(x)))
  if(anyNA(t) || any(!t %in% c(0L,1L)))
    stop('PASO 24: alarma no binaria para ',contexto)
  t
}
comparar_regla <- function(z,score,alarma,u,contexto){
  if(!all(c(score,alarma) %in% names(z)))
    stop('PASO 24: faltan columnas ',score,'/',alarma,' en ',contexto)
  s<-as.numeric(z[[score]])
  if(any(!is.finite(s)))stop('PASO 24: score no finito en ',contexto)
  a<-ver_binaria(z[[alarma]],contexto)
  calculada<-as.integer(s>u)
  if(!identical(a,calculada))
    stop('PASO 24: alarma incompatible con umbral congelado en ',contexto)
  a
}
principal<-dat[['funcional']]
# Verificar todas las reglas basicas y Bonferroni del experimento original.
for(ind in c('T2','SPE','FM')){
  um<-limite_unico(umb08,umb08$indicador==ind &
                   umb08$regla=='individual_05',paste0('08_',ind))
  comparar_regla(principal,ind,paste0('alarma_',ind,'_05'),um,paste0('MFPCA_',ind))
  ub<-limite_unico(umb08,umb08$indicador==ind &
                   umb08$regla=='bonferroni_05',paste0('08_Bonf_',ind))
  comparar_regla(principal,ind,paste0('alarma_',ind,'_Bonf'),ub,paste0('Bonf_',ind))
}
um_m<-limite_unico(umb08,umb08$indicador=='M' &
                     umb08$regla=='conjunto_05','08_M')
comparar_regla(principal,'M','alarma_M_conjunto',um_m,'MFPCA_M')
if(!identical(ver_binaria(principal$alarma_OR_exploratoria,'OR'),
              as.integer(rowSums(principal[,c('alarma_T2_05','alarma_SPE_05',
                                            'alarma_FM_05')])>0L)))
  stop('PASO 24: la regla OR no coincide con los componentes originales.')
if(!identical(ver_binaria(principal$alarma_Bonferroni,'Bonferroni'),
              as.integer(rowSums(principal[,c('alarma_T2_Bonf','alarma_SPE_Bonf',
                                            'alarma_FM_Bonf')])>0L)))
  stop('PASO 24: la regla Bonferroni no coincide con sus componentes.')
for(ind in c('T2','SPE','M')){
  u<-limite_unico(umb11,umb11$indicador==ind,paste0('PCA_',ind))
  comparar_regla(dat[['pca']],ind,paste0('alarma_',ind),u,paste0('PCA_',ind))
}
for(fuente in c('funcional_v10','pca_sd10','pca_2dec')){
  esc<-switch(fuente,funcional_v10='MFPCA_V10',pca_sd10='PCA_SD10',pca_2dec='PCA_2DEC')
  for(ind in c('T2','SPE')){
    u<-limite_unico(umb12,umb12$escenario==esc & umb12$indicador==ind,
                   paste(esc,ind))
    comparar_regla(dat[[fuente]],ind,paste0('alarma_',ind),u,paste(esc,ind))
  }
}
# Especificaciones inmutables: principal/comparador inicial/variantes POST-TEST.
metodos<-data.frame(
 metodo=c('MFPCA_T2','MFPCA_SPE','MFPCA_FM','MFPCA_OR_exploratoria',
          'MFPCA_Bonferroni','MFPCA_M_conjunto','PCA_T2','PCA_SPE',
          'PCA_M_conjunto','MFPCA_V10_T2','MFPCA_V10_SPE',
          'PCA_SD10_T2','PCA_SD10_SPE','PCA_2DEC_T2','PCA_2DEC_SPE'),
 fuente=c(rep('funcional',6),rep('pca',3),rep('funcional_v10',2),
          rep('pca_sd10',2),rep('pca_2dec',2)),
 columna_alarma=c('alarma_T2_05','alarma_SPE_05','alarma_FM_05',
                  'alarma_OR_exploratoria','alarma_Bonferroni','alarma_M_conjunto',
                  'alarma_T2','alarma_SPE','alarma_M',
                  rep(c('alarma_T2','alarma_SPE'),3)),
 estatus=c(rep('principal_original_retro_test',6),
           rep('comparador_original_retro_test',3),
           rep('sensibilidad_exploratoria_post_test',6)),
 stringsAsFactors=FALSE)
pos <- labels$positivo_conocido==1L
resultados <- vector('list',nrow(metodos))
predicciones <- labels
for(i in seq_len(nrow(metodos))){
  m<-metodos[i,]
  a<-ver_binaria(dat[[m$fuente]][[m$columna_alarma]],m$metodo)
  detectados<-sum(a[pos])
  desconocidos_con_alarma<-sum(a[!pos])
  resultados[[i]]<-data.frame(
   metodo=m$metodo,estatus=m$estatus,
   n_dias_completos=nrow(labels),
   n_dias_positivos_conocidos=sum(pos),
   positivos_detectados=detectados,
   positivos_sin_alarma=sum(pos)-detectados,
   porcentaje_deteccion_condicional=100*detectados/sum(pos),
   dias_sin_positivo_conocido=sum(!pos),
   alarmas_en_dias_sin_positivo_conocido=desconocidos_con_alarma,
   total_alarmas=sum(a),
   valida_negativos=FALSE,
   stringsAsFactors=FALSE)
  predicciones[[paste0('alarma_',m$metodo)]]<-a
}
resultados<-do.call(rbind,resultados);rownames(resultados)<-NULL
# Guardas explicitas para evitar cambios silenciosos de fuentes/margen de decisión.
ref <- resultados[resultados$metodo=='MFPCA_SPE',,drop=FALSE]
if(nrow(ref)!=1L || ref$positivos_detectados!=13L ||
   ref$alarmas_en_dias_sin_positivo_conocido!=27L)
  stop('PASO 24: no se reproducen las alarmas congeladas de MFPCA-SPE (13/13, 27).')

salida <- c(
 '24_etiquetas_diarias_dataset04.csv',
 '24_deteccion_positivos_dataset04.csv',
 '24_predicciones_diarias_dataset04.csv',
 '24_huellas_de_fuentes.csv'
)
utils::write.csv(labels,file.path(tab,salida[1]),row.names=FALSE)
utils::write.csv(resultados,file.path(tab,salida[2]),row.names=FALSE)
utils::write.csv(predicciones,file.path(tab,salida[3]),row.names=FALSE)
huellas <- data.frame(fuente=names(rutas),
 archivo_relativo=unname(archivos),
 MD5=unname(as.character(tools::md5sum(rutas))),stringsAsFactors=FALSE)
utils::write.csv(huellas,file.path(tab,salida[4]),row.names=FALSE)
saveRDS(list(etiquetas=labels,metodos=metodos,resultados=resultados,
             predicciones=predicciones,huellas=huellas,
             fecha_ejecucion=Sys.time(),
             interpretacion='positivos_conocidos_sin_negativos_verificados'),
        file.path(proc,'24_evaluacion_dataset04_positivos.rds'))
# Figura de desempeño condicional: NO incluye barras de falsos positivos.
grDevices::png(file.path(gra,'24_deteccion_positivos_conocidos_dataset04.png'),
 width=1300,height=760,res=120)
sel <- resultados[!grepl('T2|_M_conjunto|_Bonferroni|_OR_',resultados$metodo),,drop=FALSE]
orden<-order(sel$porcentaje_deteccion_condicional)
par(mar=c(5,14,3,2))
barplot(sel$porcentaje_deteccion_condicional[orden],horiz=TRUE,
 names.arg=sel$metodo[orden],las=1,xlim=c(0,110),
 xlab='Deteccion condicional de 13 dias positivos conocidos (%)',
 main='BATADAL dataset04: solo positivos conocidos (no negativos)',col='grey55')
grDevices::dev.off()

# Grafico del score original con limite fijado en calibracion previa.
u_spe<-limite_unico(umb08,umb08$indicador=='SPE' &
                     umb08$regla=='individual_05','08_SPE')
grDevices::png(file.path(gra,'24_SPE_umbral_y_positivos_dataset04.png'),
 width=1300,height=760,res=120)
plot(seq_len(nrow(labels)),principal$SPE,type='l',
 xlab='Indice de dia completo de dataset04 (orden cronologico)',
 ylab='SPE diario (modelo original)',
 main='SPE original, umbral congelado y positivos conocidos')
abline(h=u_spe,lty=2,col='red')
points(which(pos),principal$SPE[pos],pch=19,col='blue')
legend('topright',legend=c('SPE diario','Umbral de calibracion','Dia positivo conocido'),
 col=c('black','red','blue'),lty=c(1,2,NA),pch=c(NA,NA,19),bty='n')
grDevices::dev.off()

informe <- c(
 'BATADAL | PASO 24: EVALUACION DE POSITIVOS CONOCIDOS DATASET04',
 paste('Fecha de ejecucion:',Sys.time()),
 'Las reglas y umbrales de los pasos 08, 11 y 12 se verificaron sin cambios.',
 paste('Registros del CSV original:',nrow(x)),
 paste('Dias completos:',nrow(labels)),
 paste('Horas ATT_FLAG=1:',sum(flag==1L)),
 paste('Dias con algun ATT_FLAG=1:',sum(pos)),
 paste('Dias sin ATT_FLAG=1:',sum(!pos)),
 'ATT_FLAG=-999 es desconocido. Ninguno de los restantes dias se considera',
 'negativo confirmado. NO calcular FP, TN, especificidad, F1, precision, AUC.',
 'NO se calibro ni reentreno ningun modelo usando dataset04.',
 'Las variantes del Paso 12 son exploratorias posteriores al examen de test.',
 'La deteccion es global por dia y retrospectiva, no una alarma por hora.',
 '',capture.output(print(resultados,row.names=FALSE)))
writeLines(informe,file.path(repd,'24_informe_positivos_conocidos_dataset04.txt'))
cat('\n=== PASO 24 | DATASET04 POSITIVOS CONOCIDOS ===\n')
print(resultados[,c('metodo','positivos_detectados','n_dias_positivos_conocidos',
                   'porcentaje_deteccion_condicional',
                   'alarmas_en_dias_sin_positivo_conocido','estatus')],
      row.names=FALSE)
cat('PASO 24 FINALIZADO: no se modifico ningun modelo ni umbral.\n')
