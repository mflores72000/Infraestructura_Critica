source('Configuracion/Verificacion/funciones_revision.R',local=TRUE,encoding='UTF-8')
# Huellas tomadas inmediatamente antes de ejecutar el Paso 28 en esta misma corrida.
h<-utils::read.csv(file.path(raiz,'Resultados','Reportes','33_huellas_precomplementarios.csv'),stringsAsFactors=FALSE)
stopifnot(nrow(h)>100L,all(file.exists(file.path(raiz,h$archivo))),all(unname(tools::md5sum(file.path(raiz,h$archivo)))==h$MD5))
I<-leer('29_incertidumbre_metricas_bloques.csv'); E<-leer('29_incertidumbre_episodios.csv'); P<-leer('28_comparacion_controlada_metricas.csv'); A<-leer('30_angulos_principales_completos.csv'); C<-leer('32_constantes_resumen_7_senales.csv'); S<-leer('31_aportes_SPE_falsos_negativos.csv'); F<-leer('32_aportes_FM_por_tanque_dia.csv')
checks<-c(originales_intactos=TRUE,comparacion_4_filas=nrow(P)==4L,incertidumbre_18_filas=nrow(I)==18L,replicas_bloques_12000=nrow(leer('29_bootstrap_bloques_metricas_replicas.csv'))==12000L,replicas_episodios_4000=nrow(leer('29_bootstrap_episodios_replicas.csv'))==4000L,diferencias_18_filas=nrow(leer('29_incertidumbre_diferencias_controladas.csv'))==18L,diferencias_12000=nrow(leer('29_bootstrap_diferencias_controladas_replicas.csv'))==12000L,episodios_7=nrow(E)==3L&&all(E$n_episodios==7L),
 angulos_completos=nrow(A)==2L*sum(c(24,25,29,33,34)),constantes_28=nrow(C)==28L,FN_108_aportes=nrow(S)==108L,FM_609_aportes=nrow(F)==609L,figuras_4=all(file.exists(file.path(gra,c('30_angulos_principales_K29.png','31_curvas_P_J317.png','31_curvas_P_J415.png','31_curvas_F_PU7.png')))),p10_original=all(leer('27_invariantes_cierre_reproducible.csv')$estado=='OK'),F1_SPE_original=abs(metricas(y,alarma)['F1']-0.823529411764706)<1e-10)
# Concordancia de frecuencia con las alarmas congeladas del Paso 08.
rr<-leer('30_deriva_y_frecuencias_normales.csv'); rf<-leer('08_frecuencias_referencia_255_110.csv'); rf<-rf[rf$regla=='alarma_SPE_05',]; ix<-match(rr$grupo,rf$grupo)
checks<-c(checks,frecuencias_SPE_congeladas=nrow(rr)==2L&&!anyNA(ix)&&all(rr$alarmas==rf$dias_alarma[ix])&&all(rr$n==rf$n_dias[ix])&&max(abs(rr$frecuencia-rf$frecuencia_empirica[ix]))<1e-12)
res<-data.frame(control=names(checks),estado=ifelse(checks,'OK','REVISAR'));guardar(res,'33_controles_cuarta_revision.csv')
if(any(!checks))stop('Controles complementarios fallidos: ',paste(names(checks)[!checks],collapse=', '))
writeLines(c('CUARTA REVISION: controles complementarios conformes en esta ejecucion.', 'Los analisis nuevos son retrospectivos, no evaluacion prospectiva.', 'La reejecucion local no sustituye verificacion independiente por el tutor.',capture.output(print(res,row.names=FALSE)),capture.output(sessionInfo())),file.path(repd,'33_informe_cuarta_revision.txt'))
cat('PASO 33 OK:',nrow(res),'controles complementarios.\n')
