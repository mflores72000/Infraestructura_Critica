# =============================================================================
# BATADAL | PASO 18 - EMPAQUETAR RESULTADOS COMPLETOS PARA REVISION EXPERTA
# Se ejecuta DESPUES de 17. NO lee etiquetas para aprender parametros.
# Incluye datos, codigo, modelo, RDS, tablas, figuras e informes de la corrida.
# Excluye carpetas ocultas, historial de RStudio y archivos temporales.
# =============================================================================
options(stringsAsFactors=FALSE)
raiz <- normalizePath(getwd(), winslash='/', mustWork=TRUE)
required <- c('Resultados/Reportes/16_auditoria_final.txt',
              'Resultados/Reportes/17_auditoria_cientifica.txt',
              'Resultados/Tablas/17_matriz_evidencia_tutor.csv',
              'Modelos/05_modelo_MFPCA_global.rds')
if(any(!file.exists(file.path(raiz,required))))
  stop('PASO 18: cadena incompleta. Faltan: ',
       paste(required[!file.exists(file.path(raiz,required))],collapse=', '))
if(!requireNamespace('zip',quietly=TRUE))
  stop('PASO 18: instale el paquete zip: install.packages("zip")')
carpetas <- c('Scripts','Datos/Originales','Datos/Procesados',
              'Configuracion','Modelos','Resultados')
rutas_rel <- unlist(lapply(carpetas,function(d){
  fs <- list.files(file.path(raiz,d),recursive=TRUE,full.names=FALSE,
                   include.dirs=FALSE,all.files=FALSE)
  file.path(d,fs)
}),use.names=FALSE)
archivos_raiz <- c('BATADAL_Reproducible.Rproj','LEEME_PRIMERO.txt',
                  'EJECUTAR_BATADAL.R')
archivos_raiz <- archivos_raiz[file.exists(file.path(raiz,archivos_raiz))]
rutas_rel <- sort(unique(c(rutas_rel,archivos_raiz)))
rutas_rel <- rutas_rel[!grepl('(^|/)[.]',rutas_rel)]
stopifnot(length(rutas_rel)>85L,all(file.exists(file.path(raiz,rutas_rel))))
out_dir <- file.path(raiz,'Entregas','Intermedios')
dir.create(out_dir,showWarnings=FALSE,recursive=TRUE)
destino <- file.path(out_dir,'BATADAL_RESULTADOS_INTERMEDIOS_PASO18.zip')
if(file.exists(destino))
  destino <- file.path(out_dir,paste0('BATADAL_RESULTADOS_INTERMEDIOS_PASO18_',
                                     format(Sys.time(),'%Y%m%d_%H%M%S'),'.zip'))
temporal <- tempfile('batadal_resultados_',tmpdir=out_dir,fileext='.zip')
zip::zip(zipfile=temporal,files=rutas_rel,root=raiz,
         mode='mirror',include_directories=FALSE)
if(!file.exists(temporal))stop('PASO 18: ZIP no creado.')
registro <- gsub('\\\\','/',utils::unzip(temporal,list=TRUE)$Name)
registro <- sub('^([.]/)+','',registro)
registro <- registro[!grepl('/$',registro)]
if(!setequal(registro,rutas_rel) || anyDuplicated(registro) ||
   length(registro)!=length(rutas_rel))
  stop('PASO 18: nombres/rutas ZIP no coinciden con carpeta.')
# Validar extrayendo y comparando MD5 de archivos R, CSV y algunos RDS.
td <- tempfile('batadal_zip_audit_'); dir.create(td)
utils::unzip(temporal,files=rutas_rel[grepl('[.](R|rds|csv|txt)$',rutas_rel,
                                         ignore.case=TRUE)],exdir=td)
comprobables <- rutas_rel[grepl('[.](R|rds|csv|txt)$',rutas_rel,
                             ignore.case=TRUE)]
a <- file.path(raiz,comprobables); b <- file.path(td,comprobables)
if(!all(file.exists(b)) || !identical(unname(as.character(tools::md5sum(a))),
                                      unname(as.character(tools::md5sum(b)))))
  stop('PASO 18: MD5 del ZIP no coincide con archivos originales.')
unlink(td,recursive=TRUE,force=TRUE)
if(!isTRUE(file.rename(temporal,destino)))
  if(!isTRUE(file.copy(temporal,destino,overwrite=FALSE)))
    stop('PASO 18: error al publicar el ZIP.')
writeLines(c('BATADAL | ZIP INTERMEDIO PASO 18',
             paste('Fecha: ',Sys.time()),
             paste('Archivo: ',destino),
             paste('Archivos comprobados:',length(rutas_rel)),
             'Verificado: rutas completas + comprobacion MD5 de R, RDS, CSV y TXT.',
             'ZIP intermedio: no enviar. Usar solo BATADAL_CORRIDA_FINAL del lanzador.',
             'No representa validacion ciega de ataques.'),
           file.path(out_dir,'18_INDICACIONES_ENVIO.txt'))
cat('PASO 18 FINALIZADO: ZIP NUEVO VERIFICADO\n',destino,'\n',sep='')
