# BATADAL | PASO 16 - CIERRE REPRODUCIBLE SIN REAJUSTE
# Verificacion automatizada de cadena 00-15, CSV, ponderaciones y bootstrap.
options(stringsAsFactors=FALSE)
raiz <- normalizePath(getwd(),winslash='/',mustWork=TRUE)
tab <- file.path(raiz,'Resultados','Tablas')
proc <- file.path(raiz,'Datos','Procesados')
mod <- file.path(raiz,'Modelos')
repd <- file.path(raiz,'Resultados','Reportes')
dir.create(repd,recursive=TRUE,showWarnings=FALSE)
stop_si <- function(cond,texto)if(!isTRUE(cond))stop('PASO 16: ',texto)
leer <- function(name){p<-file.path(tab,name);if(!file.exists(p))stop('Falta ',p)
  utils::read.csv(p,stringsAsFactors=FALSE)}
md5 <- function(p)unname(as.character(tools::md5sum(p)))
files <- c('BATADAL_training_dataset03.csv','BATADAL_training_dataset04.csv',
           'BATADAL_test_dataset.csv')
originales <- file.path(raiz,'Datos','Originales',files)
stop_si(all(file.exists(originales)),'Faltan CSV originales.')
res01 <- leer('01_resumen_archivos.csv')
stop_si(nrow(res01)==3L && identical(as.integer(res01$filas_csv),
 c(8761L,4177L,2089L)),'Cambios de filas originales.')
stop_si(identical(as.integer(res01$dias_completos_sin_na),c(365L,174L,87L)),
 'Particion de dias distinta de 365/174/87.')
stop_si(all(res01$senales==43L),'Senales observadas distintas de 43.')
stop_si(identical(unname(as.character(res01$md5)),
           unname(vapply(originales,md5,character(1)))),
 'Las bases originales cambiaron respecto al Paso 01.')
meta <- readRDS(file.path(proc,'02_metadatos_matrices.rds'))
stop_si(length(meta$fechas$entrenamiento)==255L &&
 length(meta$fechas$calibracion)==110L &&
 length(meta$fechas$dataset04)==174L &&
 length(meta$fechas$test)==87L,'Calendarios incorrectos.')
bases <- leer('03_bases_seleccionadas.csv')
fam <- table(factor(bases$familia,levels=c('Bspline','Fourier',
 'Escalonada_0_1','Constante_excluida_MFPCA')))
stop_si(identical(as.integer(fam),c(18L,10L,8L,7L)),
 'Bases seleccionadas diferentes de los 43 sensores.')
m05 <- readRDS(file.path(mod,'05_modelo_MFPCA_global.rds'))
m11 <- readRDS(file.path(mod,'11_modelo_PCA_convencional.rds'))
stop_si(m05$K==29L && m11$K==25L && length(m05$variables)==36L,
 'Cambian la dimensionalidad o K original.')
stop_si(identical(m05$politica_pesos,'ORIGINAL_SIN_TRUNCAR') &&
 identical(m05$truncamiento_aplicado_al_modelo,FALSE),
 'Modelo original no declara que no se truncaron los pesos.')
c05 <- leer('05_contraste_ponderaciones_p10.csv')
v <- unname(as.numeric(m05$varianza_funcional_integrada))
piso <- as.numeric(stats::quantile(v,.10,names=FALSE,type=7))
stop_si(nrow(c05)==36L && sum(c05$truncada_por_piso)==4L &&
 max(abs(c05$varianza_efectiva_p10-pmax(v,piso)))<1e-9,
 'Contraste de pesos del Paso 05 no reproducible.')
mod12 <- readRDS(file.path(mod,'12_modelos_sensibilidad_post_test.rds'))
stop_si(mod12$MFPCA_V10$K==30L &&
 max(abs(unname(mod12$MFPCA_V10$varianzas_efectivas)-
          c05$varianza_efectiva_p10))<1e-9,
 'El truncamiento del Paso 12 no coincide con el Paso 05.')
y <- leer('09_etiquetas_diarias_test.csv')
stop_si(nrow(y)==87L && sum(y$ATT_FLAG_dia)==24L &&
 sum(y$horas_ataque)==407L,'Etiquetas de test incoherentes.')
metricas13 <- leer('13_comparacion_pareada_SPE.csv')
b <- leer('13_bootstrap_bloques_diferencias.csv')
stop_si(nrow(metricas13)==5L && nrow(b)==75L &&
 length(unique(paste(b$variante,b$referencia)))==5L,
 'Bootstrap de Paso 13 incompleto (esperado 75 filas).')
met <- c('sensibilidad','especificidad','F1','ROC_AUC','Average_Precision')
pares <- unique(b[,c('variante','referencia')])
claves_esperadas <- unlist(lapply(c(3L,7L,14L),function(L)
 unlist(lapply(seq_len(nrow(pares)),function(j)
 paste(L,pares$variante[[j]],pares$referencia[[j]],met,sep='|')),
 use.names=FALSE)),use.names=FALSE)
claves_reales <- paste(b$longitud_bloque,b$variante,b$referencia,
 b$metrica,sep='|')
stop_si(length(claves_esperadas)==75L &&
 setequal(claves_reales,claves_esperadas) &&
 !anyDuplicated(claves_reales) && all(b$replicas_validas>=1350L),
 'Faltan o se duplican combinaciones de bootstrap.')
stop_si(all(metricas13$TP+metricas13$FP+metricas13$TN+metricas13$FN==87L) &&
 all(abs(metricas13$F1-2*metricas13$TP/
     (2*metricas13$TP+metricas13$FP+metricas13$FN))<1e-8),
 'Metricas de clasificacion no reproducibles.')
dur <- leer('10_sensibilidad_por_horas_ataque_en_dia.csv')
sp <- dur[dur$metodo=='SPE',,drop=FALSE]
stop_si(nrow(sp)==3L &&
 identical(as.integer(sp$dias_positivos),c(8L,6L,10L)) &&
 identical(as.integer(sp$dias_detectados),c(5L,6L,10L)),
 'Sensibilidad por horas documentadas no coincide con test.')
abla <- leer('12B_ablacion_binarias_agregacion_FM.csv')
stop_si(nrow(abla)==5L &&
 all(abla$TP+abla$FP+abla$TN+abla$FN==87L),
 'Resultados exploratorios 12B incompletos.')
res <- data.frame(
 control=c('CSV e integridad','Dias y bases funcionales',
 'Ponderaciones p10 05->12','Test y duracion',
 'Bootstrap 75 filas','Metricas retrospectivas','Ablacion y profundidad FM'),
 estado='OK',stringsAsFactors=FALSE)
utils::write.csv(res,file.path(tab,'16_lista_verificacion_final.csv'),row.names=FALSE)
writeLines(c('BATADAL - AUDITORIA PASO 16',
 paste('Fecha: ',Sys.time()),
 'Todos los controles automaticos descritos se ejecutaron sin error.',
 'Evaluacion retrospectiva, NO ciega. No demuestra generalizacion prospectiva.',
 'Los resultados exploratorios post-test NO seleccionan un ganador predefinido.',
 capture.output(print(res,row.names=FALSE))),
 file.path(repd,'16_auditoria_final.txt'))
print(res,row.names=FALSE)
cat('PASO 16 FINALIZADO. Auditoria de archivos OK.\n')
