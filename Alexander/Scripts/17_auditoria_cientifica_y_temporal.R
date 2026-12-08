# =============================================================================
# BATADAL | PASO 17 - AUDITORIA CIENTIFICA COMPLEMENTARIA
# CONTROL EXCLUSIVAMENTE DESCRIPTIVO: NO REENTRENA NI RECALIBRA.
# No utiliza etiquetas del test para seleccionar parametros.
# El experimento de test sigue siendo RETROSPECTIVO y NO CIEGO.
# Unidad de analisis: un dia, 24 horas de observacion por senal.
# =============================================================================
options(stringsAsFactors = FALSE)
raiz <- normalizePath(getwd(), winslash = '/', mustWork = TRUE)
tab <- file.path(raiz, 'Resultados', 'Tablas')
repd <- file.path(raiz, 'Resultados', 'Reportes')
proc <- file.path(raiz, 'Datos', 'Procesados')
mod <- file.path(raiz, 'Modelos')
dir.create(repd, recursive = TRUE, showWarnings = FALSE)
requeridos <- c(
  resumen = file.path(tab, '01_resumen_archivos.csv'),
  detalles = file.path(tab, '01_auditoria_por_dia.csv'),
  K = file.path(tab, '05_sensibilidad_K_entrenamiento.csv'),
  estabilidad = file.path(tab, '05_estabilidad_bloques_entrenamiento.csv'),
  peso = file.path(tab, '05_contraste_ponderaciones_p10.csv'),
  temporal = file.path(tab, '08_diagnostico_temporal_referencia.csv'),
  frecuencias = file.path(tab, '08_frecuencias_referencia_255_110.csv'),
  etiquetas = file.path(tab, '09_etiquetas_diarias_test.csv'),
  episodios = file.path(tab, '09_auditoria_7_eventos.csv'),
  bootstrap = file.path(tab, '13_bootstrap_bloques_diferencias.csv'),
  resumen16 = file.path(tab, '16_lista_verificacion_final.csv'),
  modelo05 = file.path(mod, '05_modelo_MFPCA_global.rds'),
  manifest09 = file.path(proc, '09_manifiesto_etiquetas.rds')
)
if (any(!file.exists(requeridos)))
  stop('PASO 17: faltan fuentes: ', paste(names(requeridos)[!file.exists(requeridos)], collapse = ', '))
leer <- function(x) utils::read.csv(requeridos[[x]], stringsAsFactors = FALSE,
                                    check.names = FALSE)
res <- leer('resumen'); dias <- leer('detalles'); Kt <- leer('K')
est <- leer('estabilidad'); pesos <- leer('peso'); tmp <- leer('temporal')
frec <- leer('frecuencias'); etiquetas <- leer('etiquetas')
epis <- leer('episodios'); bs <- leer('bootstrap'); controles <- leer('resumen16')
m05 <- readRDS(requeridos[['modelo05']]); m09 <- readRDS(requeridos[['manifest09']])
assert <- function(cond, msg) if (!isTRUE(cond)) stop('PASO 17: ', msg)
assert(nrow(res) == 3L && all(res$dias_completos_sin_na == c(365L, 174L, 87L)),
       'Integridad y dias originales alterados.')
assert(nrow(est) >= 3L && nrow(Kt) >= 7L, 'Faltan diagnosticos de estabilidad/K.')
assert(m05$K == 29L && identical(m05$politica_pesos, 'ORIGINAL_SIN_TRUNCAR') &&
       identical(m05$truncamiento_aplicado_al_modelo, FALSE),
       'El experimento principal no coincide con MFPCA original.')
assert(sum(pesos$truncada_por_piso) == 4L, 'El diagnostico exploratorio P10 no coincide.')
assert(identical(as.character(m09$intervalos),
                 'inicio_y_fin_inclusivos_en_timestamps_horarios'),
       'La referencia de ataques ya no usa extremos inclusivos.')
assert(nrow(etiquetas) == 87L && sum(etiquetas$ATT_FLAG_dia) == 24L &&
       sum(etiquetas$horas_ataque) == 407L &&
       sum(epis$horas_reconstruidas) == 407L,
       'Etiquetas diarias o duraciones documentadas cambiaron.')
assert(nrow(bs) == 75L && all(controles$estado == 'OK'),
       'Cadena 16 o bootstrap no supera los controles previos.')
assert(all(c('grupo', 'indicador', 'n', 'acf_1', 'acf_7', 'acf_14',
             'p_ljung_box_7', 'p_ljung_box_14') %in% names(tmp)),
       'La tabla de dependencia temporal esta incompleta.')
# Diagnostico de estabilidad temporal: los cosenos menores que 1 son evidencia
# descriptiva de rotacion de subespacios. No hay equivalencia prospectiva.
registro_est <- est
registro_est$lectura <- ifelse(est$coseno_minimo_angulos_principales < 0.5,
                             'subespacio_potencialmente_inestable',
                             'estabilidad_relativa_sin_garantia')
utils::write.csv(registro_est,
                 file.path(tab, '17_estabilidad_subespacios_entrenamiento.csv'),
                 row.names = FALSE)
# Estabilidad ampliada justamente alrededor de K=29, solicitada por el tutor.
# SOLO vuelve a calcular SVD sobre dos bloques internos de los 255 dias TRAIN.
# NO reestima el modelo principal, NO usa calibracion ni test, NO cambia pesos.
ruta_train <- file.path(proc, '04_matrices_representadas_entrenamiento.rds')
assert(file.exists(ruta_train), 'Falta matriz funcional del entrenamiento para K vecinos.')
Xtrain <- readRDS(ruta_train)
vars <- as.character(m05$variables)
assert(length(vars)==36L && all(vars %in% names(Xtrain)),
       'Variables activas de entrenamiento no coinciden con el modelo.')
Ylocal <- do.call(cbind,lapply(vars,function(v) {
  M <- Xtrain[[v]]
  assert(is.matrix(M) && identical(dim(M),c(255L,24L)),
         paste('Matriz de entrenamiento no 255x24:',v))
  mu <- as.numeric(m05$medias_horarias[[v]])
  vv <- unname(as.numeric(m05$varianza_funcional_integrada[[v]]))
  assert(length(mu)==24L && length(vv)==1L && vv>0,
         paste('Escala/media no definida:',v))
  A <- sweep(M,2L,mu,'-')/sqrt(24*vv)
  colnames(A) <- paste(v,sprintf('h%02d',0:23),sep='__')
  A
}))
assert(identical(colnames(Ylocal),as.character(m05$orden_columnas)) &&
       nrow(Ylocal)==255L && ncol(Ylocal)==864L,
       'Dimensiones o columnas no reproducen Y del modelo principal.')
vecinos <- c(24L,25L,29L,33L,34L)
subesp <- function(indices, kmax) {
  Q <- Ylocal[indices,,drop=FALSE]
  Q <- sweep(Q,2L,colMeans(Q),'-')
  svd(Q,nu=0L,nv=kmax)$v
}
vec1 <- subesp(seq_len(127L),max(vecinos))
vec2 <- subesp(128L:255L,max(vecinos))
est_vecinos <- do.call(rbind,lapply(vecinos,function(k){
  ss <- svd(crossprod(vec1[,seq_len(k),drop=FALSE],
                       vec2[,seq_len(k),drop=FALSE]),nu=0L,nv=0L)$d
  data.frame(K=k,coseno_medio=mean(ss),coseno_minimo=min(ss),
             numero_cosenos=length(ss),
             muestra_1='training_dias_1_127',muestra_2='training_dias_128_255',
             lectura='estabilidad_descriptiva_sin_seleccion_test',
             stringsAsFactors=FALSE)
}))
utils::write.csv(est_vecinos,
 file.path(tab,'17_estabilidad_K_vecinos_25_29_34.csv'),row.names=FALSE)
# Cambio de media/mediana descriptivo entre entrenamiento y calibracion.
normal_ent <- tmp[tmp$grupo=='entrenamiento',c('indicador','media','mediana')]
normal_cal <- tmp[tmp$grupo=='calibracion',c('indicador','media','mediana')]
cambio <- merge(normal_ent,normal_cal,by='indicador',suffixes=c('_train','_cal'))
cambio$razon_media_cal_vs_train <- cambio$media_cal/cambio$media_train
cambio$diferencia_mediana_cal_menos_train <- cambio$mediana_cal-cambio$mediana_train
cambio$nota <- 'diagnostico_normal_descriptivo_no_prueba_intercambiabilidad'
utils::write.csv(cambio,
 file.path(tab,'17_cambio_regimen_normal_train_vs_calibracion.csv'),row.names=FALSE)
# Diagnostico normal: los 110 dias calibran el umbral, por lo que NO son
# un conjunto de validacion ciega independiente. Tasa empirica descriptiva.
cal <- frec[frec$grupo == 'calibracion', , drop = FALSE]
assert(nrow(cal) >= 3L && all(cal$n_dias == 110L),
       'No se reconocieron los 110 dias de calibracion.')
cal$uso_para_umbral <- TRUE
cal$valida_alfa_nominal_bajo_dependencia <- FALSE
cal$es_validacion_ciega_independiente <- FALSE
utils::write.csv(cal, file.path(tab, '17_resolucion_calibracion.csv'), row.names = FALSE)
# Estabilidad y dependencia: estadisticos ya calculados con los 255 + 110
# dias normales, sin alterar ningun score o regla del estudio principal.
tmp$advertencia <- ifelse(!is.na(tmp$p_ljung_box_14) &
                              tmp$p_ljung_box_14 < 0.05,
                            'senal_de_autocorrelacion_exploratoria',
                            'sin_evidencia_en_este_diagnostico_no_prueba_independencia')
utils::write.csv(tmp, file.path(tab, '17_dependencia_temporal_interpretada.csv'),
                 row.names = FALSE)
# Verificacion formal de lo descrito en el Word: no altera codigos ni modelos.
items <- data.frame(
  observacion = c('Ponderacion principal', 'Ponderacion V10',
                  'Convencion de etiquetas', 'Huso horario',
                  'Dependencia temporal', 'Estabilidad MFPCA',
                  'Umbral Bonferroni', 'Test ciego',
                  'Unidad de prediccion'),
  constatacion = c('Modelo original sin piso de varianza',
                   'Solo sensibilidad posterior a test; modelo y umbral independientes',
                   'Lecturas de inicio y fin ambas incluidas',
                   'UTC empleado para parseo; origen geografico no inferido',
                   'ACF y Ljung Box en referencia de entrenamiento/calibracion',
                   'Cosenos entre bloques cronologicos dentro de training',
                   'Orden 110 de 110 tiene resolucion extrema',
                   'Evaluacion retrospectiva: test ya consultado',
                   'Un indicador y una alarma por dia completo'),
  accion_en_manuscrito = c('Rectificar seccion 2.7 sin alterar el modelo',
                           'Etiquetar POST-TEST EXPLORATORIO',
                           'Sustituir notacion incompatible [inicio,fin)',
                           'Distinguir convencion numerica de huso oficial',
                           'Discutir limites inferenciales, no recalibrar con test',
                           'Informar estabilidad variable segun dimension',
                           'No prometer tasa falsa alarma exacta',
                           'No denominar el resultado validacion ciega',
                           'No afirmar sensibilidad horaria'),
  stringsAsFactors = FALSE)
utils::write.csv(items, file.path(tab, '17_concordancia_codigo_manuscrito.csv'),
                 row.names = FALSE)
# Recomendaciones del tutor: la evidencia computacional NO sustituye la
# escritura ni la revision de las ecuaciones editables del Word original.
obs <- data.frame(
  numero = 1:12,
  asunto = c('Evidencia empirica', 'Calibracion con 110 dias',
             'Dependencia temporal y regimenes', 'Dimensionalidad y estabilidad MFPCA',
             'Etiquetas diarias', 'No ceguera de test',
             'Binarias y constantes', 'B-splines vs Fourier',
             'Profundidad FM por tanques', 'Comparador PCA y ablaciones',
             'Integridad temporal', 'Notacion y redaccion cientifica'),
  estado = c('evidencia_disponible', 'parcial_con_limites',
             'parcial_con_limites', 'parcial_con_limites',
             'evidencia_disponible', 'evidencia_disponible',
             'evidencia_disponible', 'evidencia_disponible',
             'evidencia_disponible', 'evidencia_disponible',
             'parcial_documental', 'pendiente_integrar_en_word'),
  localizacion = c('Tablas 03,05,08,10,14', '08,13,17',
                   '08,14,17', '05,12,17', '09,10', '09,10,12,13',
                   '02,04,12B', '03,04', '07,12B', '10,11,12,13',
                   '01,09,17', 'Word original y matriz de respuesta'),
  stringsAsFactors = FALSE)
utils::write.csv(obs, file.path(tab, '17_matriz_evidencia_tutor.csv'),
                 row.names = FALSE)
# El registro indica resultados descriptivos: no es prueba de generalizacion.
reporte <- c(
  'BATADAL - DIAGNOSTICO CIENTIFICO COMPLEMENTARIO | PASO 17',
  paste('Fecha: ', Sys.time()),
  'Modelo principal: MFPCA-SPE ponderacion ORIGINAL_SIN_TRUNCAR, K=29.',
  'Alternativas V10/PCA con ajustes post-test son SOLO exploratorias.',
  'Comparacion del calendario oficial: intervalos [inicio,fin] INCLUSIVOS,',
  'de acuerdo con registros horarios y 407 horas de 7 episodios.',
  'UTC es exclusivamente la convencion computacional para parsear tiempos;',
  'NO se infiere que el registro de BATADAL tenga zona oficial UTC.',
  'La calibracion 110/110 NO se presenta como validacion independiente ciega.',
  'Test (87 dias): RETROSPECTIVO NO CIEGO: no modificar modelo segun sus etiquetas.',
  'Ni estas pruebas ni el bootstrap prueban generalizacion prospectiva.',
  'Evaluacion de ataques ciega requiere episodios NUEVOS no consultados.',
  'Tabla de resolucion/calibracion:',
  capture.output(print(cal[, c('regla','dias_alarma','n_dias','frecuencia_empirica')],
                       row.names = FALSE)),
  'Estabilidad por subespacios temporales de entrenamiento:',
  capture.output(print(registro_est, row.names = FALSE)),
  'Estabilidad ampliada para K vecinos del K=29:',
  capture.output(print(est_vecinos, row.names = FALSE)),
  'Cambios normales entrenamiento vs calibracion (descriptivos):',
  capture.output(print(cambio, row.names = FALSE)),
  'Tabla temporal (ACF y Ljung Box) disponible en Resultados/Tablas/17_dependencia_temporal_interpretada.csv',
  'El articulo debe conservar ecuaciones editables del Word original.',
  'PASO 17 FINALIZADO: NO altera Modelos/, scores, etiquetas ni umbrales.')
writeLines(reporte, file.path(repd, '17_auditoria_cientifica.txt'), useBytes = TRUE)
cat(paste(reporte[1:12], collapse='\n'), '\n')
