# =============================================================================
# BATADAL | PASO 14 - CONSOLIDACION AUDITABLE DE RESULTADOS Y DISCUSION
# Secuencia: 00 -> ... -> 11 -> 11A -> 12 -> 13 -> 14
# Version: 2026-11-10
# =============================================================================
# LEE exclusivamente productos de los Pasos 01-13.
# NO entrena, NO recalibra, NO modifica alarmas, NO elige ganador con test.
# Entrega tablas para el manuscrito, figuras de cargas MFPCA en espacio
# ponderado, indice de figuras existentes y borrador cientifico en Markdown.
# La evaluacion test NO es ciega; las variantes 12/13 son POST-TEST.
# =============================================================================
options(stringsAsFactors = FALSE)
raiz <- normalizePath(getwd(), winslash = '/', mustWork = TRUE)
proc <- file.path(raiz, 'Datos', 'Procesados')
mods <- file.path(raiz, 'Modelos')
tab  <- file.path(raiz, 'Resultados', 'Tablas')
graf <- file.path(raiz, 'Resultados', 'Graficos')
repd <- file.path(raiz, 'Resultados', 'Reportes')
for (p in c(tab, graf, repd, proc)) dir.create(p, recursive = TRUE, showWarnings = FALSE)

entradas <- c(
  cfg=file.path(raiz, 'Configuracion', '00_configuracion.rds'),
  resumen01=file.path(tab, '01_resumen_archivos.csv'),
  tipos02=file.path(tab, '02_tipos_senales_entrenamiento.csv'),
  bases03=file.path(tab, '03_bases_seleccionadas.csv'),
  diag04=file.path(tab, '04_diagnosticos_aplicacion.csv'),
  modelo05=file.path(mods, '05_modelo_MFPCA_global.rds'),
  var05=file.path(tab, '05_autovalores_varianza_acumulada.csv'),
  pesos05=file.path(tab,'05_contraste_ponderaciones_p10.csv'),
  estabilidad05=file.path(tab, '05_estabilidad_bloques_entrenamiento.csv'),
  umbrales08=file.path(tab, '08_umbrales_calibrados.csv'),
  frecuencia08=file.path(tab, '08_frecuencias_referencia_255_110.csv'),
  temporal08=file.path(tab, '08_diagnostico_temporal_referencia.csv'),
  etiquetas09=file.path(proc, '09_etiquetas_diarias_test.rds'),
  resultados10=file.path(tab, '10_metricas_diarias_test.csv'),
  cobertura10=file.path(tab, '10_resumen_episodios.csv'),
  resultados11=file.path(tab, '11_metricas_PCA_test.csv'),
  modelo11=file.path(mods, '11_modelo_PCA_convencional.rds'),
  resolucion11A=file.path(tab, '11A_diagnostico_P_J280_minimo.csv'),
  escenarios12=file.path(tab, '12_parametros_escenarios.csv'),
  resultados12=file.path(tab, '12_comparacion_sensibilidad.csv'),
  resultados13=file.path(tab, '13_comparacion_pareada_SPE.csv'),
  calibracion13=file.path(tab, '13_calibracion_SPE.csv'),
  episodios13=file.path(tab, '13_cobertura_episodios_SPE.csv'),
  bootstrap13=file.path(tab, '13_bootstrap_bloques_diferencias.csv'),
  manifiesto13=file.path(proc, '13_manifiesto_robustez.rds'))
if (any(!file.exists(entradas))) {
  stop('Faltan entradas necesarias del Paso 01-13:\n',
       paste(entradas[!file.exists(entradas)], collapse='\n'))
}
md5 <- function(x) unname(as.character(tools::md5sum(x)))
huellas_ini <- vapply(entradas, md5, character(1))
leer <- function(nombre) utils::read.csv(entradas[[nombre]], stringsAsFactors=FALSE,
                                         check.names=FALSE)
ver_cols <- function(x, columnas, nombre) {
  faltan <- setdiff(columnas, names(x))
  if (length(faltan)) stop(nombre, ': faltan columnas: ', paste(faltan,collapse=', '))
}

cfg <- readRDS(entradas[['cfg']])
m05 <- readRDS(entradas[['modelo05']]); m11 <- readRDS(entradas[['modelo11']])
m13 <- readRDS(entradas[['manifiesto13']]); y <- readRDS(entradas[['etiquetas09']])
if (!identical(normalizePath(cfg$raiz, winslash='/', mustWork=TRUE), raiz) ||
    as.integer(m05$K)!=29L || as.integer(m11$K)!=25L ||
    !isTRUE(m13$variantes_post_test) || isTRUE(m13$validacion_ciega) ||
    !isTRUE(m13$no_se_reentrenan_modelos) ||
    !isTRUE(m13$no_se_recalibran_umbrales) ||
    !isTRUE(m13$sin_alarmas_horarias))
  stop('El protocolo o el manifiesto del Paso 13 no coincide con este proyecto.')
if (nrow(y)!=87L || sum(y$ATT_FLAG_dia==1L)!=24L ||
    sum(y$ATT_FLAG_dia==0L)!=63L || sum(y$horas_ataque)!=407L)
  stop('El conteo de test del Paso 09 cambio.')
# Control criptografico de las seis tablas generadas por el Paso 13.
rutas13 <- file.path(tab,c('13_comparacion_pareada_SPE.csv',
  '13_calibracion_SPE.csv','13_predicciones_pareadas_test.csv',
  '13_errores_diarios_pareados.csv','13_cobertura_episodios_SPE.csv',
  '13_bootstrap_bloques_diferencias.csv'))
if (any(!file.exists(rutas13)) ||
    length(m13$salidas_md5)!=length(rutas13) ||
    !identical(unname(as.character(m13$salidas_md5)), md5(rutas13)))
  stop('Las salidas de Paso 13 no coinciden con las huellas registradas.')

r01 <- leer('resumen01'); t02 <- leer('tipos02'); b03 <- leer('bases03')
d04 <- leer('diag04'); v05 <- leer('var05'); e05 <- leer('estabilidad05')
u08 <- leer('umbrales08'); f08 <- leer('frecuencia08'); a08 <- leer('temporal08')
r10 <- leer('resultados10'); ev10 <- leer('cobertura10')
r11 <- leer('resultados11'); d11a <- leer('resolucion11A')
r12 <- leer('resultados12'); p12 <- leer('escenarios12')
r13 <- leer('resultados13'); c13 <- leer('calibracion13')
ev13 <- leer('episodios13'); boot <- leer('bootstrap13')
if(nrow(boot)!=75L || length(unique(paste(boot$variante,boot$referencia)))!=5L)
  stop('Paso 13 incompleto: faltan comparaciones bootstrap (esperadas 75 filas).')
ver_cols(b03,c('variable','familia','GCV','RMSE','nbase','lambda'), 'Paso 03')
ver_cols(d04,c('grupo','variable','celdas_distintas_de_constante_entrenamiento'),'Paso 04')
ver_cols(r13,c('metodo','TP','FP','TN','FN','sensibilidad','especificidad',
               'precision','F1','ROC_AUC','Average_Precision'),'Paso 13')
ver_cols(boot,c('longitud_bloque','variante','referencia','metrica',
                'diferencia_observada','percentil_2_5','percentil_97_5',
                'replicas_validas'),'Bootstrap Paso 13')
ver_cols(r10,c('metodo','TP','FP','TN','FN','F1'),'Paso 10')
ver_cols(r11,c('metodo','TP','FP','TN','FN','F1'),'Paso 11')
ver_cols(v05,c('componente','varianza_acumulada'),'Paso 05')
ver_cols(u08,c('indicador','regla','rango_k','umbral'),'Paso 08')

fam <- table(factor(b03$familia,levels=c('Bspline','Fourier','Escalonada_0_1',
                                           'Constante_excluida_MFPCA')))
if (nrow(b03)!=43L || !identical(as.integer(fam),c(18L,10L,8L,7L)) ||
    length(m05$variables)!=36L || length(m05$constantes_excluidas)!=7L ||
    any(r13$TP+r13$FP+r13$TN+r13$FN!=87L) ||
    any(r13$TP+r13$FN!=24L) || any(r13$FP+r13$TN!=63L))
  stop('Dimension de datos o conteos de representacion/evaluacion inconsistentes.')
if (nrow(r13)!=5L || !identical(sort(as.character(r13$metodo)),
      sort(c('MFPCA_ORIGINAL_SPE','MFPCA_V10_SPE','PCA_SPE',
             'PCA_SD10_SPE','PCA_2DEC_SPE'))))
  stop('Se esperaban cinco versiones SPE de Paso 13.')
if (any(abs(r13$F1 - 2*r13$TP/(2*r13$TP+r13$FP+r13$FN))>1e-8))
  stop('Error aritmetico en F1.')
if (abs(v05$varianza_acumulada[which(v05$componente==m05$K)] -
        m05$varianza_acumulada[m05$K])>1e-8)
  stop('La varianza de Paso 05 no coincide con el modelo guardado.')

# 14.1. Tablas con fuentes explicitas y sin seleccion por test.
tablas <- list()
tablas[['14_tabla_1_diseno_muestra.csv']] <- r01
b03$incluida_MFPCA <- b03$familia != 'Constante_excluida_MFPCA'
tablas[['14_tabla_2_bases_por_senal.csv']] <- b03
tablas[['14_anexo_pesos_original_vs_p10.csv']] <- leer('pesos05')
ruta12B <- file.path(tab,'12B_ablacion_binarias_agregacion_FM.csv')
if (file.exists(ruta12B)) {
  z12b <- utils::read.csv(ruta12B,stringsAsFactors=FALSE)
  if(nrow(z12b)!=5L || any(z12b$TP+z12b$FP+z12b$TN+z12b$FN!=87L))
    stop('Ablacion y agregaciones FM del Paso 12B incompletas.')
  tablas[['14_anexo_ablacion_y_agregaciones_FM_POST_TEST.csv']] <- z12b
}

ruta_sens <- file.path(tab,'10_sensibilidad_por_horas_ataque_en_dia.csv')
if (file.exists(ruta_sens))
  tablas[['14_anexo_sensibilidad_por_horas_documentadas_en_dia.csv']] <-
    utils::read.csv(ruta_sens,stringsAsFactors=FALSE)

tablas[['14_tabla_3_MFPCA_diagnostico.csv']] <- data.frame(
  modelo=c('MFPCA_original','PCA_convencional'),
  n_entrenamiento=c(255L,255L),n_calibracion=c(110L,110L),
  K=c(as.integer(m05$K),as.integer(m11$K)),
  varianza_acumulada=c(as.numeric(m05$varianza_acumulada[m05$K]),
                       as.numeric(m11$varianza_acumulada[m11$K])),
  unidades_de_entrada=c('36 senales x 24 horas (ponderadas)',
                       '121 caracteristicas diarias estandarizadas'),
  observacion=c('Sin truncar pesos: original Paso 05',
                'Version convencional original Paso 11'),
  stringsAsFactors=FALSE)
metcols <- c('metodo','TP','FP','TN','FN','sensibilidad','especificidad',
             'precision','F1','ROC_AUC','Average_Precision')
tablas[['14_tabla_4_metodos_funcionales_originales.csv']] <- r10[,metcols,drop=FALSE]
tablas[['14_tabla_5_PCA_convencional_original.csv']] <- r11[,metcols,drop=FALSE]
t14 <- r13[,metcols,drop=FALSE]
t14$estatus <- ifelse(t14$metodo %in% c('MFPCA_ORIGINAL_SPE','PCA_SPE'),
                     'analisis_original_retro_test','sensibilidad_exploratoria_post_test')
tablas[['14_tabla_6_sensibilidad_POST_TEST.csv']] <- t14
b14 <- boot[boot$metrica=='F1',c('longitud_bloque','variante','referencia',
                 'diferencia_observada','percentil_2_5','percentil_97_5',
                 'replicas_validas','contiene_cero'),drop=FALSE]
b14 <- b14[order(b14$longitud_bloque,b14$variante,b14$referencia),,drop=FALSE]
tablas[['14_tabla_7_bootstrap_F1_POST_TEST.csv']] <- b14
tablas[['14_tabla_8_calibracion_indicadores.csv']] <- u08
tablas[['14_tabla_9_dependencia_temporal.csv']] <- a08
const_cambio <- d04[!is.na(d04$celdas_distintas_de_constante_entrenamiento) &
              d04$celdas_distintas_de_constante_entrenamiento>0,
              c('grupo','variable','celdas_distintas_de_constante_entrenamiento'),
              drop=FALSE]
tablas[['14_anexo_senales_constantes_cambios.csv']] <- const_cambio
# Auditoria de correspondencia de los siete episodios de todos los metodos.
tablas[['14_anexo_cobertura_episodios_SPE.csv']] <- ev13

salidas_tab <- file.path(tab, names(tablas))
for (i in seq_along(tablas)) utils::write.csv(tablas[[i]],salidas_tab[i],row.names=FALSE,na='')

# 14.2. Mapas de cargas de las tres primeras PCs en espacio PONDERADO,
# no identificacion causal ni representacion de magnitudes fisicas originales.
V <- m05$cargas
if (!is.matrix(V) || nrow(V)!=36L*24L || ncol(V)<3L ||
    !identical(rownames(V),as.character(m05$orden_columnas)) ||
    any(!is.finite(V))) stop('Cargas MFPCA incompatibles con Paso 05.')
mat_cargas <- do.call(rbind, lapply(1:3,function(k) {
  bloques <- matrix(V[,k],nrow=24L,ncol=36L)
  data.frame(componente=k,senal=rep(m05$variables,each=24L),
             hora=rep(0:23,36L),carga_ponderada=as.numeric(bloques),
             stringsAsFactors=FALSE)
}))
ruta_cargas <- file.path(tab,'14_anexo_cargas_MFPCA_3_componentes.csv')
utils::write.csv(mat_cargas,ruta_cargas,row.names=FALSE)
fig_cargas <- character(3L)
for (k in 1:3) {
  mat <- matrix(V[,k],nrow=24L,ncol=36L)
  zmax <- max(abs(mat))
  ruta <- file.path(graf,sprintf('14_MFPCA_cargas_ponderadas_CP%02d.png',k))
  grDevices::png(ruta,width=1500,height=1330,res=135)
  op <- graphics::par(mar=c(5,12,4,4))
  graphics::image(x=0:23,y=seq_len(36),z=mat,
      col=grDevices::colorRampPalette(c('#174c7e','#f7fafc','#b91c1c'))(101),
      zlim=c(-zmax,zmax),xlab='Hora del dia',ylab='',axes=FALSE,
      main=paste0('CP',k,': cargas en espacio MFPCA ponderado (entrenamiento)'))
  graphics::axis(1,at=seq(0,23,3))
  graphics::axis(2,at=seq_len(36),labels=m05$variables,las=2,cex.axis=.56)
  graphics::box(); graphics::par(op); grDevices::dev.off()
  fig_cargas[[k]] <- ruta
}

# Indice editorial de figuras; NO se sobreescriben graficos de otros pasos.
figs <- data.frame(
  orden=seq_len(12),
  archivo=c('03_L_T1_curva_y_reconstruccion_entrenamiento.png',
    '03_familias_seleccionadas.png','05_MFPCA_varianza_acumulada.png',
    '14_MFPCA_cargas_ponderadas_CP01.png','14_MFPCA_cargas_ponderadas_CP02.png',
    '07_curvas_L_T1_central_periferica_entrenamiento.png',
    '08_calibracion_SPE_umbral.png','10_Serie_SPE_test.png',
    '10_ROC_test.png','10_Precision_Recall_test.png',
    '11_ROC_SPE_funcional_vs_convencional.png',
    '13_bootstrap_pareado_F1_bloques_7_dias.png'),
  interpretacion=c(
    'Calidad descriptiva de la representacion L_T1 en entrenamiento',
    'Distribucion de familias de representacion de 43 senales',
    'Varianza acumulada de la MFPCA y K seleccionado',
    'Cargas de CP1 en el espacio ponderado; no localizacion causal',
    'Cargas de CP2 en el espacio ponderado; no localizacion causal',
    'Curvas del tanque L_T1, solo referencia normal',
    'Calibracion de SPE con 110 dias normales y limite fijo',
    'SPE diario en test: evaluacion retrospectiva no ciega',
    'Comparacion ROC exploratoria de metodos del Paso 10',
    'Precision-recall retrospectiva de metodos del Paso 10',
    'ROC original MFPCA-SPE contra PCA-SPE',
    'Diferencias pareadas bootstrap exploratorias de F1, bloques 7 dias'),
  stringsAsFactors=FALSE)
figs$existe <- file.exists(file.path(graf,figs$archivo))
utils::write.csv(figs,file.path(tab,'14_indice_figuras_articulo.csv'),row.names=FALSE)

# 14.3. Borrador en MODO ARTICULO: resultados observados; nunca argumentos
# editoriales o instrucciones internas. Se genera con valores leidos, no
# numeros supuestos y evita afirmar superioridad general/validacion ciega.
dato <- function(m,nom) {
  x <- r13[r13$metodo==m,nom]
  if (length(x)!=1L) stop('Valor no unico para: ',m,'/',nom)
  as.numeric(x)
}
num <- function(x,n=4L) formatC(as.numeric(x),format='f',digits=n,decimal.mark=',')
tp <- function(m) as.integer(dato(m,'TP'))
fp <- function(m) as.integer(dato(m,'FP'))
fn <- function(m) as.integer(dato(m,'FN'))
mc <- function(m,metric) num(dato(m,metric))
base <- 'MFPCA_ORIGINAL_SPE'; adapt <- 'MFPCA_V10_SPE'
pca <- 'PCA_SPE'; redondeo <- 'PCA_2DEC_SPE'; sd10 <- 'PCA_SD10_SPE'
b7 <- boot[boot$metrica=='F1' & boot$longitud_bloque==7L,,drop=FALSE]
ob <- b7[b7$variante==sd10 & b7$referencia==adapt,,drop=FALSE]
if (nrow(ob)!=1L) stop('Falta comparacion PCA_SD10 contra MFPCA_V10, L=7.')

borrador <- c(
  '# 3. Resultados',
  '',
  '## 3.1. Auditoria de conjuntos y representacion funcional',
  '',
  paste0('Se evaluaron 43 senales operativas de BATADAL registradas cada hora. ',
         'La unidad de analisis fue el dia completo de 24 observaciones. ',
         'El conjunto dataset03 proporciono 365 dias normales, divididos ',
         'cronologicamente en 255 de entrenamiento y 110 de calibracion. ',
         'El conjunto dataset04 aporto 174 dias completos para aplicacion ',
         'descriptiva, sin interpretar los indicadores desconocidos como casos ',
         'normales. El conjunto test comprendio 87 dias completos.'),
  '',
  paste0('Sobre entrenamiento se identificaron 28 senales continuas variables, ',
         '8 binarias variables y 7 constantes. Entre las continuas se ',
         'seleccionaron 18 representaciones B-spline y 10 Fourier mediante ',
         'criterios de error y GCV; las binarias se conservaron sin suavizar. ',
         'Las constantes quedaron fuera de la MFPCA, sin generar una cuarta ',
         'regla de alarma.'),
  '',
  '## 3.2. Componentes funcionales, estadisticos y calibracion',
  '',
  paste0('La MFPCA global se ajusto sobre 36 senales y 24 horas por dia ',
         '(864 coordenadas ponderadas). Se conservaron ',m05$K,' componentes, ',
         'que explicaron el ',num(100*m05$varianza_acumulada[m05$K]),
         ' % de la variabilidad total de entrenamiento. ',
         'La PCA convencional, basada en caracteristicas diarias, retuvo ',
         m11$K,' componentes. Las reglas de alarma se fijaron usando ',
         'exclusivamente 110 dias normales de calibracion.'),
  '',
  paste0('En calibracion, las tres reglas individuales T2, SPE y 1-FM ',
         'registraron cuatro excedencias cada una; la combinacion OR ',
         'produjo ocho y Bonferroni ninguna. Estas frecuencias son ',
         'descriptivas y no deben confundirse con garantias formales ',
         'de tasa de falsa alarma frente a dependencia temporal.'),
  '',
  '## 3.3. Evaluacion retrospectiva diaria',
  '',
  paste0('Los siete intervalos oficiales de test representaron 407 horas ',
         'documentadas, distribuidas en 24 dias positivos y 63 negativos. ',
         'La MFPCA-SPE original obtuvo ',tp(base),' verdaderos positivos, ',
         fp(base),' falsos positivos, ',24L-tp(base),' falsos negativos ',
         'y ',63L-fp(base),' verdaderos negativos. La sensibilidad fue ',
         num(100*dato(base,'sensibilidad'),2),' %, la especificidad ',
         num(100*dato(base,'especificidad'),2),' %, el F1 ',mc(base,'F1'),
         ', la ROC-AUC ',mc(base,'ROC_AUC'),' y la Average Precision ',
         mc(base,'Average_Precision'),'.'),
  '',
  paste0('La alarma SPE detecto al menos un dia de cada uno de los siete ',
         'episodios. Esto representa cobertura de episodios, no deteccion ',
         'horaria ni identificacion del instante de inicio de un ataque. ',
         'T2 y la profundidad FM resultaron menos sensibles en el conjunto ',
         'retrospectivo, y el score conjunto M no mejoro la matriz de ',
         'confusion de SPE.'),
  '',
  '## 3.4. Referencia convencional y sensibilidad exploratoria',
  '',
  paste0('La PCA-SPE original genero ',fp(pca),' falsas alarmas entre los ',
         '63 dias negativos del test (especificidad 0 %), pese a detectar ',
         'los 24 dias positivos. La auditoria de resolucion revelo que ',
         'P_J280 aparece con entre seis y nueve decimales en dataset03, ',
         'frente a dos decimales en test; la baja variabilidad de ',
         'P_J280__minimo contribuyo al desplazamiento residual observado.'),
  '',
  paste0('Las variantes de sensibilidad se definieron despues de examinar ',
         'los resultados de test y, por ello, son exploratorias. La ',
         'MFPCA con truncamiento de varianza al percentil 10 obtuvo F1 ',
         mc(adapt,'F1'),' (',tp(adapt),' positivos detectados y ',fp(adapt),
         ' falsas alarmas). La PCA con desviaciones tipicas truncadas ',
         'obtuvo F1 ',mc(sd10,'F1'),', mientras que la PCA con ',
         'armonizacion de precision a dos decimales alcanzo F1 ',
         mc(redondeo,'F1'),'. Ninguna de estas comparaciones constituye ',
         'una validacion independiente.'),
  '',
  '## 3.5. Robustez temporal exploratoria',
  '',
  paste0('El remuestreo circular pareado por bloques de 3, 7 y 14 dias ',
         'se empleo para describir la variacion de diferencias de metricas, ',
         'sin reajustar los modelos. Para bloques de siete dias, la ',
         'diferencia observada de F1 entre PCA_SD10 y MFPCA_V10 fue ',
         num(ob$diferencia_observada,5),', con percentiles bootstrap ',
         '[',num(ob$percentil_2_5,5),'; ',num(ob$percentil_97_5,5),']. ',
         'El intervalo incluye cero; no se obtiene evidencia concluyente ',
         'de superioridad entre estas dos variantes mediante este diagnostico.'),
  '',
  '# 4. Discusion',
  '',
  paste0('La representacion funcional retuvo informacion de la trayectoria ',
         'intradiaria que no queda representada directamente por resúmenes ',
         'convencionales. El mejor equilibrio entre deteccion y falsas ',
         'alarmas de la MFPCA-SPE original, frente a la PCA-SPE original, ',
         'debe interpretarse junto con la marcada sensibilidad de la PCA ',
         'a la escala y la precision de ciertas variables.'),
  '',
  paste0('El analisis de sensibilidad mostro que el comportamiento de la ',
         'PCA convencional mejora sustancialmente al limitar escalas ',
         'pequenas o armonizar la precision numerica. En consecuencia, ',
         'los datos no respaldan una superioridad universal de la ',
         'representacion funcional. La ponderacion elevada de P_J280, ',
         'la estabilidad parcial de subespacios, los cambios de regimen ',
         'entre periodos y el pequeno numero de episodios constituyen ',
         'limitaciones relevantes.'),
  '',
  paste0('Las etiquetas de ataque no se usaron para entrenar la MFPCA ni ',
         'para calibrar umbrales; sin embargo, el conjunto test se habia ',
         'consultado previamente y motivo experimentos posteriores. Por ',
         'ello, los resultados deben presentarse como evaluacion ',
         'retrospectiva no ciega. Los intervalos bootstrap son ',
         'exploratorios y no garantizan cobertura nominal. Tampoco ',
         'puede deducirse a partir de estos datos capacidad de deteccion ',
         'en tiempo real, localizacion causal o generalizacion a ',
         'otras redes hidraulicas.'),
  '',
  '## Nota sobre interpretacion',
  '',
  'Las figuras de cargas muestran direcciones principales en el espacio ',
  'normalizado y ponderado. No son atribuciones causales por sensor. ',
  'Las siete señales constantes quedan auditadas y excluidas del detector ',
  'principal. Las tablas y figuras deben cotejarse con los archivos CSV/RDS ',
  'antes de presentar el manuscrito.'
)
# Unificar una linea de la nota para evitar parrafos artificialmente separados.
idx <- which(borrador=='Las figuras de cargas muestran direcciones principales en el espacio ')
if (length(idx)==1L) {
  borrador[idx] <- paste0(borrador[idx],borrador[idx+1L],borrador[idx+2L],borrador[idx+3L])
  borrador <- borrador[-(idx+1:3)]
}
archivo_md <- file.path(repd,'14_borrador_resultados_discusion_ARTICULO.md')
writeLines(borrador, archivo_md, useBytes=TRUE)

# Registros reproducibles: no se reescriben entradas, todo nuevo lleva 14_.
if (!identical(huellas_ini,vapply(entradas,md5,character(1))))
  stop('Se modifico una entrada original mientras se consolidaban resultados.')
salidas14 <- c(salidas_tab,ruta_cargas,fig_cargas,
               file.path(tab,'14_indice_figuras_articulo.csv'),archivo_md)
manifest14 <- list(paso=14L, tipo='CONSOLIDACION_NO_AJUSTE',
  fuentes_md5=huellas_ini, salidas_md5=tools::md5sum(salidas14),
  n_entrenamiento=255L,n_calibracion=110L,n_test=87L,
  validacion_ciega=FALSE,variantes_post_test=TRUE,
  no_se_entrenan_modelos=TRUE,no_se_recalibran_umbrales=TRUE,
  evidencia_de_superioridad_general=FALSE,
  scripts_anteriores_intactos=TRUE,
  huellas_13_verificadas=TRUE)
saveRDS(manifest14,file.path(proc,'14_manifiesto_consolidacion.rds'),compress='xz')

cat('\n=== CONTINUIDAD PASO 13 -> 14 ===\n')
cat('Huellas Paso 13: OK | todas las entradas anteriores intactas: TRUE\n')
cat('Train=255 | Cal=110 | Test=87 | Ataques=24 dias / 7 episodios\n')
cat('\n=== ESTADO DE REPRESENTACION Y MODELOS ===\n')
print(data.frame(familia=names(fam),senales=as.integer(fam)),row.names=FALSE)
cat('MFPCA K=',m05$K,' varianza=',round(100*m05$varianza_acumulada[m05$K],4),'%\n',sep='')
cat('PCA K=',m11$K,'\n',sep='')
cat('\n=== COMPARACION ORIGINAL Y SENSIBILIDAD POST-TEST ===\n')
print(t14[,c('metodo','TP','FP','TN','FN','F1','ROC_AUC','Average_Precision','estatus')],
      row.names=FALSE,digits=5)
cat('\n=== BOOTSTRAP: RESUMEN F1 BLOQUES 7 DIAS ===\n')
print(b14[b14$longitud_bloque==7L,
          c('variante','referencia','diferencia_observada',
            'percentil_2_5','percentil_97_5','contiene_cero')],
      row.names=FALSE,digits=5)
cat('\n=== FIGURAS DEL ARTICULO ===\n')
cat('Disponibles: ',sum(figs$existe),' / ',nrow(figs),'\n',sep='')
if (any(!figs$existe)) cat('No encontradas: ',paste(figs$archivo[!figs$existe],collapse=', '),'\n')
cat('Cambios en constantes excluidas (combinaciones grupo-senal): ',nrow(const_cambio),'\n',sep='')
cat('\nPASO 14 FINALIZADO. Tablas 14_*, figuras 14_* y borrador modo articulo guardados.\n')
