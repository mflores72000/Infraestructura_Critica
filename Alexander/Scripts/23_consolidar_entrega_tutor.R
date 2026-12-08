# =============================================================================
# BATADAL | PASO 23 - CONSOLIDAR EVIDENCIAS Y EXPORTAR RESULTADOS COMPLETOS
# No entrena ni selecciona modelos. Documenta limitaciones restantes del tutor.
# Correccion exportacion: manifiesto excluido de su propio MD5 e incluido una vez.
# Genera ZIP integro con CSV, RDS, codigo, figuras y reportes de la NUEVA corrida.
# =============================================================================
options(stringsAsFactors=FALSE)
# Conversion literal de barras Windows sin expresiones regulares ambiguas.
normalizar_rutas <- function(x) chartr(intToUtf8(92L), '/', x)
raiz<-normalizePath(getwd(),winslash='/',mustWork=TRUE)
tab<-file.path(raiz,'Resultados','Tablas')
repd<-file.path(raiz,'Resultados','Reportes')
req<-c('16_lista_verificacion_final.csv','17_matriz_evidencia_tutor.csv',
 '19_validacion_temporal_normales_200_80_85.csv',
 '20_dependencia_temporal_3_particiones.csv',
 '20_bootstrap_bloques_falsas_alarmas_85_normales.csv',
 '21_estabilidad_angulos_K_24_34.csv',
 '21_reconstruccion_por_senal_normal_y_K.csv',
 '22_auditoria_huso_y_fechas_originales.csv',
 '24_etiquetas_diarias_dataset04.csv',
 '24_deteccion_positivos_dataset04.csv',
 '24_predicciones_diarias_dataset04.csv',
 '24_huellas_de_fuentes.csv',
 '25_ventanas_cronologicas_SPE.csv',
 '25_resumen_estabilidad_SPE.csv',
 '25_bootstrap_bloques_SPE.csv',
 '25_resumen_bootstrap_SPE.csv',
 '25_controles_reproducibilidad_SPE.csv')
paths<-file.path(tab,req)
if(any(!file.exists(paths)))stop('PASO 23: faltan diagnosticos: ',
 paste(req[!file.exists(paths)],collapse=', '))
leer<-function(n)utils::read.csv(file.path(tab,n),stringsAsFactors=FALSE)
checks<-leer('16_lista_verificacion_final.csv')
if(any(checks$estado!='OK'))stop('PASO 23: Paso 16 no supera integridad.')
sec<-leer('19_validacion_temporal_normales_200_80_85.csv')
est<-leer('21_estabilidad_angulos_K_24_34.csv')
fz<-leer('22_auditoria_huso_y_fechas_originales.csv')
if(nrow(sec)!=2L || any(sec$n_verificacion!=85L) ||
  nrow(est)!=5L || nrow(fz)!=3L)stop('PASO 23: salidas nuevas incompletas.')
positivos_04 <- leer('24_deteccion_positivos_dataset04.csv')
control04 <- positivos_04[positivos_04$metodo=='MFPCA_SPE',,drop=FALSE]
if(nrow(control04)!=1L || control04$n_dias_positivos_conocidos!=13L ||
   control04$positivos_detectados!=13L ||
   control04$alarmas_en_dias_sin_positivo_conocido!=27L)
  stop('PASO 23: los resultados del Paso 24 no reproducen dataset04.')
# Control requerido de resultados de sensibilidad de la calibracion.
v25<-leer('25_ventanas_cronologicas_SPE.csv')
r25<-leer('25_resumen_estabilidad_SPE.csv')
b25<-leer('25_bootstrap_bloques_SPE.csv')
rb25<-leer('25_resumen_bootstrap_SPE.csv')
u08<-leer('08_umbrales_calibrados.csv')
spe_ref<-u08$umbral[u08$indicador=='SPE' & u08$regla=='individual_05']
if(length(spe_ref)!=1L || nrow(v25)!=94L || nrow(r25)!=4L ||
   nrow(b25)!=4000L || nrow(rb25)!=2L ||
   !setequal(as.integer(unique(v25$n_dias)),c(60L,80L,100L,110L)) ||
   !setequal(as.integer(unique(b25$longitud_bloque)),c(7L,14L)) ||
   any(!is.finite(b25$umbral_SPE)) ||
   any(abs(v25$umbral_original-spe_ref)>1e-10))
 stop('PASO 23: resultados de estabilidad SPE incompletos o inconsistentes.')
# Evidencia y decisiones con vocabulario deliberadamente conservador.
mat<-data.frame(
 numero=1:12,
 observacion=c('Evidencia empirica y tablas','Calibracion con 110 dias',
 'Dependencia y cambios de regimen','Dimensionalidad y estabilidad MFPCA',
 'Etiquetas diarias y ataques que cruzan dias','Test retrospectivo no ciego',
 'Binarias y senales constantes','Seleccion B-spline/Fourier y GCV',
 'Profundidad FM en siete tanques','Comparador PCA y ablaciones',
 'Integridad, fechas, huso horario','Notacion, formulas y presentacion'),
 estado=c('evidencia_disponible','fortalecido_con_sensibilidad_de_cuantiles_limitacion_persistente',
 'fortalecido_limitacion_persistente','fortalecido_limitacion_persistente',
 'evidencia_disponible','declarado_no_ciego','evidencia_disponible_con_limites',
 'evidencia_disponible_con_limitaciones','evidencia_disponible',
 'evidencia_disponible_post_test_exploratorio',
 'auditoria_realizada_huso_oficial_no_confirmado',
 'redaccion_y_trazabilidad_documentadas'),
 evidencia=c('01-16, tablas 14, 17','08,17,19,20,25','08,17,19,20',
 '05,17,21','09,10,14,24','09-14,17,23,24','02,12B,14','03,19,21',
 '07,12B,14','10-14,24','01,09,22','Documentos_Cientificos, cuadros de trazabilidad y ecuaciones'),
 interpretacion=c(
 'La evidencia computacional permite describir el experimento.',
 'Ventanas y bootstrap por bloques sobre 110 normales; no se garantiza FPR=5%.',
 'ACF, Ljung-Box y cambios normales; falta demostrar estacionariedad.',
 'Angulos principales y error residual; algunas direcciones son inestables.',
 '407 horas y 24 dias positivos en test; Paso 24 evalua 13 positivos conocidos en dataset04. Alarmas solo diarias.',
 'Test ha sido consultado; no es ciego ni prospectivo.',
 'Constantes no participan en SPE principal; limitacion declarada.',
 'GCV reconstruye pobremente ciertas senales; analizar en discusion.',
 'FM agregado no localiza la causa ni proporciona alarmas horarias.',
 'PCA2DEC y MFPCA_V10 son exploratorios, tambien en la deteccion parcial de positivos de dataset04; nunca seleccion ciega.',
 'Convencion UTC de parseo NO certifica huso horario oficial.',
 'Manuscrito con ecuaciones editables, comparaciones y pipeline; requiere revision final.'),
 stringsAsFactors=FALSE)
utils::write.csv(mat,file.path(tab,'23_matriz_seguimiento_12_observaciones_tutor.csv'),
 row.names=FALSE)
info<-c('BATADAL | CONSOLIDACION FINAL DE RESULTADOS CIENTIFICOS',
 paste('Fecha:',Sys.time()),
 'EXPERIMENTO PRINCIPAL: 255 entrenamiento / 110 calibracion / 87 test.',
 'MFPCA original sin piso P10, K=29; las variantes post-test son exploratorias.',
 'VALIDACION NORMAL SECUNDARIA: 200/80/85, todas las bases y modelo reestimados',
 'solo en 200 dias, sin observacion ni etiquetas del conjunto de ataques.',
 'NO reemplaza el protocolo original ni es evaluacion ciega de ataques.',
 'No reoptimizar segun test. No afirmar control nominal 5% garantizado.',
 'Tampoco afirmar equivalencia entre la validacion retrospectiva normal y externa.',
 'Diferenciar limites de dependencia/estabilidad de errores de software.',
 'Resultados secundarios para el articulo despues de una nueva auditoria.',
 'DATASET04: 13 dias positivos conocidos; restantes 161 NO son negativos verificados.',
 'El Paso 24 NO calcula FP, TN, F1 ni AUC para dataset04.',
 'Paso 25: sensibilidad de SPE con 94 ventanas y 4000 replicas por bloques.',
 'Matriz de cumplimiento: Resultados/Tablas/23_matriz_seguimiento_12_observaciones_tutor.csv',
 '',capture.output(print(sec,row.names=FALSE)),
 '',capture.output(print(est,row.names=FALSE)),
 'La calificacion es competencia de la evaluacion academica; no se garantiza.')
writeLines(info,file.path(repd,'23_informe_consolidado_para_tutor.txt'))
if(!requireNamespace('zip',quietly=TRUE))
 stop('PASO 23: instale el paquete zip: install.packages("zip")')
carpetas<-c('Scripts','Datos/Originales','Datos/Procesados',
 'Configuracion','Modelos','Resultados','Documentos_Cientificos')
rel<-unlist(lapply(carpetas,function(carp){
 p<-file.path(raiz,carp)
 if(!dir.exists(p))stop('PASO 23: falta la carpeta ',carp)
 fs<-list.files(p,recursive=TRUE,full.names=FALSE,include.dirs=FALSE,all.files=FALSE)
 file.path(carp,fs)
}),use.names=FALSE)
archivos_raiz<-c('BATADAL_Reproducible.Rproj','LEEME_PRIMERO.txt',
 'EJECUTAR_BATADAL.R')
archivos_raiz<-archivos_raiz[file.exists(file.path(raiz,archivos_raiz))]
rel<-sort(unique(c(rel,archivos_raiz)))
rel<-normalizar_rutas(rel)
rel<-rel[!grepl('(^|/)[.]',rel)]
# Excluir el manifiesto antiguo ANTES de computar las huellas MD5.
# Es imposible fijar de forma estable el MD5 de un archivo dentro de si mismo.
manifest_rel<-'Resultados/Reportes/23_manifiesto_MD5_archivos_incluidos.csv'
rel<-rel[rel!=manifest_rel]
if(length(rel)<125L || anyDuplicated(rel) ||
   any(!file.exists(file.path(raiz,rel))))
 stop('PASO 23: faltan archivos, hay duplicados o la entrega es demasiado pequena.')
# Crear el manifiesto solo de archivos externos a el (sin autorreferencia).
md5<-unname(as.character(tools::md5sum(file.path(raiz,rel))))
if(anyNA(md5))stop('PASO 23: no se pudieron calcular todos los MD5.')
manif<-data.frame(archivo_relativo=rel,MD5=md5,
 tamano_bytes=as.numeric(file.info(file.path(raiz,rel))$size),
 stringsAsFactors=FALSE)
manifest<-file.path(repd,basename(manifest_rel))
utils::write.csv(manif,manifest,row.names=FALSE)
# Unica inclusion del manifiesto FINAL en el archivo ZIP.
rel<-sort(unique(c(rel,manifest_rel)))
if(anyDuplicated(rel) || any(!file.exists(file.path(raiz,rel))))
 stop('PASO 23: inventario final duplicado o incompleto.')
outdir<-file.path(raiz,'Entregas','Intermedios')
dir.create(outdir,recursive=TRUE,showWarnings=FALSE)
destino<-file.path(outdir,'BATADAL_RESULTADOS_INTERMEDIOS_PASO23.zip')
if(file.exists(destino))destino<-file.path(outdir,paste0(
 'BATADAL_RESULTADOS_INTERMEDIOS_PASO23_',format(Sys.time(),'%Y%m%d_%H%M%S'),'.zip'))
tmp<-tempfile('batadal_paso23_',tmpdir=outdir,fileext='.zip')
zip::zip(zipfile=tmp,files=rel,root=raiz,mode='mirror',include_directories=FALSE)
if(!file.exists(tmp))stop('PASO 23: ZIP no creado.')
contenido<-normalizar_rutas(utils::unzip(tmp,list=TRUE)$Name)
contenido<-sub('^([.]/)+','',contenido)
contenido<-contenido[!grepl('/$',contenido)]
faltan_zip<-setdiff(rel,contenido)
extras_zip<-setdiff(contenido,rel)
duplicados_zip<-unique(contenido[duplicated(contenido)])
if(length(faltan_zip)>0L || length(extras_zip)>0L ||
   length(duplicados_zip)>0L || length(contenido)!=length(rel)) {
 diagnostico<-c(
  'PASO 23: diagnostico de rutas del ZIP',
  paste('Esperados:',length(rel),'Encontrados:',length(contenido)),
  paste('Faltan:',paste(utils::head(faltan_zip,20L),collapse=' | ')),
  paste('Sobran:',paste(utils::head(extras_zip,20L),collapse=' | ')),
  paste('Duplicados:',paste(utils::head(duplicados_zip,20L),collapse=' | ')),
  paste('Primeras rutas ZIP:',paste(utils::head(contenido,10L),collapse=' | ')))
 writeLines(diagnostico,file.path(repd,'23_diagnostico_zip_rutas.txt'))
 stop('PASO 23: ZIP con rutas inconsistentes; ver ',
      'Resultados/Reportes/23_diagnostico_zip_rutas.txt')
}
# Probar la copia exportada con R, CSV, RDS y TXT extraidos del ZIP.
probables<-rel[grepl('[.](R|rds|csv|txt)$',rel,ignore.case=TRUE)]
td<-tempfile('batadal_verificar_');dir.create(td)
utils::unzip(tmp,files=probables,exdir=td)
orig<-file.path(raiz,probables);copy<-file.path(td,probables)
if(!all(file.exists(copy)) ||
   !identical(unname(as.character(tools::md5sum(orig))),
              unname(as.character(tools::md5sum(copy)))))
 stop('PASO 23: verificacion MD5 tras descomprimir fallida.')
unlink(td,recursive=TRUE,force=TRUE)
if(!isTRUE(file.rename(tmp,destino)))
  stop('PASO 23: no se pudo mover el ZIP temporal verificado.')
writeLines(c('BATADAL - PAQUETE CON ESTABILIDAD SPE',
 paste('ZIP:',destino),paste('Archivos:',length(rel)),
 'Rutas y MD5 despues de descompresion verificados.',
 'ZIP intermedio: no enviar. Usar solo BATADAL_CORRIDA_FINAL del lanzador.'),
 file.path(outdir,'23_ENVIAR_ESTE_ZIP.txt'))
cat('PASO 23 FINALIZADO: ZIP INTERMEDIO VERIFICADO\n',destino,'\n',sep='')
