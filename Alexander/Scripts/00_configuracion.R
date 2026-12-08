# BATADAL | PASO 00: configuracion portable y reproducible
# Este script se ejecuta desde la carpeta raiz del proyecto.
options(stringsAsFactors=FALSE)
raiz <- normalizePath(getwd(),winslash='/',mustWork=TRUE)
if (!file.exists(file.path(raiz,'Scripts','01_auditoria_datos.R')))
  stop('Abra BATADAL_PROYECTO_REPRODUCIBLE como proyecto RStudio antes de comenzar.')
for (p in c('Scripts','Datos/Originales','Datos/Procesados','Configuracion',
            'Modelos','Resultados/Tablas','Resultados/Graficos',
            'Resultados/Reportes','Resultados/Diagnosticos','Entregas'))
  dir.create(file.path(raiz,p),showWarnings=FALSE,recursive=TRUE)
cfg <- list(
  estudio='BATADAL_MFPCA_global_diaria',version='BATADAL_protocolo_diario',
  raiz=raiz,semilla=20261109L,
  datos=list(archivo_dataset03='BATADAL_training_dataset03.csv',
    archivo_dataset04='BATADAL_training_dataset04.csv',
    archivo_test='BATADAL_test_dataset.csv',
    fecha_columna='DATETIME',etiqueta_columna='ATT_FLAG',
    formato_fecha='%d/%m/%y %H',horas=0:23,horas_por_dia=24L,
    senales_esperadas=43L,
    dias_completos_esperados=c(dataset03=365L,dataset04=174L,test=87L),
    excluir_dias_incompletos=TRUE,interpolar_fechas_ausentes=FALSE,
    valores_etiqueta_desconocidos=-999L),
  separacion=list(metodo='cronologico_sin_aleatorizar',n_ajuste=255L,
    n_calibracion=110L,fuentes_ajuste_y_calibracion='dataset03',
    ajustar_con_etiquetas_ataque=FALSE,calibrar_con_dataset04=FALSE,
    seleccionar_con_test=FALSE),
  representacion=list(clase_funcional='fdata',n_columnas_por_curva=24L,
    bspline_nbase=c(5L,7L,9L,11L),bspline_orden=4L,
    bspline_lambda=c(1e-5,1e-4,1e-3,1e-2,1e-1,1,10),
    fourier_nbase=c(3L,5L,7L,9L,11L),
    razon_maxima_periodicidad=1.5,tolerancia_empate_gcv=0.01,
    binarias='escalonadas_sin_suavizado',
    constantes='excluir_de_MFPCA_y_documentar',
    criterio_ajuste='GCV_y_diagnosticos_solo_entrenamiento'),
  mfpca=list(alcance='global_diario',
    ponderacion_principal='inversa_variabilidad_funcional_integrada',
    estudiar_sensibilidad_pesos=TRUE,varianza_objetivo=.90,
    max_componentes=50L,seleccionar_componentes_con_test=FALSE),
  anomalia=list(estadisticos=c('T2','SPE','FM_7_tanques'),
    fm_tanques_agregacion_principal='media',
    fm_tanques_agregacion_sensibilidad='minimo',
    sentido_scores='alto_igual_mas_anomalo'),
  calibracion=list(alpha_individual=.05,
    cuantiles='estadistico_orden_ceil_n_mas_1',
    bonferroni_num_estadisticos=3L,
    or_individual_es_exploratoria=TRUE,
    comparar_calibracion_conjunta=TRUE,
    diagnosticar_autocorrelacion=TRUE,
    bootstrap_bloques_principal=FALSE),
  comparador=list(metodo='PCA_convencional',
    continuas=c('media','desviacion','minimo','maximo'),
    binarias=c('proporcion_unos','numero_transiciones'),
    varianza_objetivo=.90,max_componentes=50L,
    misma_separacion_y_calibracion=TRUE),
  evaluacion=list(unidad='dia',etiquetas_test='ventanas_oficiales_episodios',
    generar_alarmas_horarias=FALSE,
    metrica_clasificacion=c('precision','sensibilidad','especificidad',
      'F1','ROC_AUC','Average_Precision'),tipo='retrospectiva_no_ciega')
)
stopifnot(cfg$datos$horas_por_dia==24L,
          cfg$separacion$n_ajuste+cfg$separacion$n_calibracion==365L)
set.seed(cfg$semilla)
archivos <- c(dataset03=cfg$datos$archivo_dataset03,
              dataset04=cfg$datos$archivo_dataset04,
              test=cfg$datos$archivo_test)
rutas <- file.path(raiz,'Datos','Originales',unname(archivos))
inventario <- data.frame(conjunto=names(archivos),archivo=unname(archivos),
    existe=file.exists(rutas),ruta=rutas,
    md5=ifelse(file.exists(rutas),as.character(tools::md5sum(rutas)),NA_character_))
paquetes <- c('fda.usc','fda','ggplot2','pROC')
versiones <- vapply(paquetes,function(p) if (requireNamespace(p,quietly=TRUE))
    as.character(utils::packageVersion(p)) else 'NO_INSTALADO',character(1))
registro <- data.frame(paquete=paquetes,version=unname(versiones))
saveRDS(cfg,file.path(raiz,'Configuracion','00_configuracion.rds'))
utils::write.csv(inventario,file.path(raiz,'Configuracion','00_inventario_datos.csv'),row.names=FALSE)
utils::write.csv(registro,file.path(raiz,'Configuracion','00_versiones_paquetes.csv'),row.names=FALSE)
writeLines(capture.output(utils::sessionInfo()),
  file.path(raiz,'Resultados','Reportes','00_sessionInfo.txt'))
writeLines(c('BATADAL | Configuracion reproducible diaria',
  '255 entrenamiento + 110 calibracion solo dataset03',
  'Dataset04 referencia descriptiva; test retrospectivo no ciego',
  'Una curva/observacion por DIA; 24 horas por senal',
  'Modelo original de MFPCA sin truncar; variante p10 exploratoria posterior a test',
  'No se generan alarmas horarias'),
  file.path(raiz,'Resultados','Reportes','00_resumen_configuracion.txt'))
cat('PASO 00 OK | raiz: ',raiz,' | CSV encontrados: ',sum(inventario$existe),'/3\n',sep='')
print(registro,row.names=FALSE)
