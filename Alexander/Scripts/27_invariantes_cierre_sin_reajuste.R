# BATADAL | PASO 27: cierre de evidencia, solo lectura del pipeline.
# ADITIVO. No reentrena, no recalibra ni modifica matrices de confusion originales.
options(stringsAsFactors=FALSE)
raiz<-normalizePath(getwd(),winslash='/',mustWork=TRUE)
tab<-file.path(raiz,'Resultados','Tablas')
repd<-file.path(raiz,'Resultados','Reportes')
mods<-file.path(raiz,'Modelos')
proc<-file.path(raiz,'Datos','Procesados')
dir.create(repd,recursive=TRUE,showWarnings=FALSE)
leer<-function(n)utils::read.csv(file.path(tab,n),stringsAsFactors=FALSE,check.names=FALSE)
modelo<-readRDS(file.path(mods,'05_modelo_MFPCA_global.rds'))
reglas<-readRDS(file.path(mods,'08_reglas_umbrales_diarios.rds'))
part<-leer('01_particion_dataset03_255_110.csv')
bases<-leer('03_bases_seleccionadas.csv')
metricas<-leer('10_metricas_diarias_test.csv')
etiq<-leer('09_etiquetas_diarias_test.csv')
cal<-leer('08_scores_alarmas_calibracion.csv')
umb<-leer('08_umbrales_calibrados.csv')
win<-leer('25_ventanas_cronologicas_SPE.csv')
boot<-leer('25_bootstrap_bloques_SPE.csv')
aud26<-leer('26_auditoria_concordancia_confusion.csv')
res26<-leer('26_auditoria_concordancia_metricas.csv')
c04<-leer('24_deteccion_positivos_dataset04.csv')
verificaciones<-data.frame(control=character(),resultado=character(),estado=character())
check<-function(nombre,cond,valor){
 estado<-if(isTRUE(cond))'OK' else 'REVISAR'
 verificaciones <<- rbind(verificaciones, data.frame(control=nombre,
  resultado=paste(as.character(valor),collapse='; '),estado=estado,
  stringsAsFactors=FALSE))
}
check('modelo_K',identical(as.integer(modelo$K),29L),modelo$K)
check('senales_MFPCA',length(modelo$variables)==36L,length(modelo$variables))
check('pesos_originales',identical(modelo$politica_pesos,'ORIGINAL_SIN_TRUNCAR'),modelo$politica_pesos)
# Cierre verificable de la nota P10: nunca sustituye el detector primario.
check('P10_politica_documentada',
 !is.null(reglas$politica_ponderacion) &&
 any(grepl('SIN truncamiento P10', reglas$politica_ponderacion, fixed=TRUE)) &&
 is.null(reglas$diferencia_pendiente),
 if(is.null(reglas$politica_ponderacion)) 'FALTA politica_ponderacion'
 else reglas$politica_ponderacion)
contraste_p10<-leer('05_contraste_ponderaciones_p10.csv')
check('P10_diagnostico_pesos_training',
 nrow(contraste_p10)==36L && sum(contraste_p10$truncada_por_piso)==4L &&
 identical(modelo$truncamiento_aplicado_al_modelo,FALSE),
 paste(nrow(contraste_p10),'senales;',sum(contraste_p10$truncada_por_piso),'afectadas'))
sensibilidad_p10<-leer('12_comparacion_sensibilidad.csv')
variante_p10<-sensibilidad_p10[sensibilidad_p10$metodo=='MFPCA_V10_SPE',,drop=FALSE]
check('P10_variante_exploratoria_paso12',
 nrow(variante_p10)==1L && is.finite(variante_p10$F1) &&
 abs(variante_p10$F1-0.84)<1e-10,
 if(nrow(variante_p10)==1L)paste('F1',variante_p10$F1) else 'FALTA P10')
check('limites_congelados',reglas$K==29L && reglas$n_entrenamiento==255L && reglas$n_calibracion==110L,
 paste(reglas$n_entrenamiento,reglas$n_calibracion,reglas$K,sep='/'))
cuentas<-table(bases$familia)
check('bases_43',nrow(bases)==43L,nrow(bases))
for(n in c('Bspline','Fourier','Escalonada_0_1','Constante_excluida_MFPCA')){
 esperado<-switch(n,Bspline=18L,Fourier=10L,Escalonada_0_1=8L,Constante_excluida_MFPCA=7L)
 observado<-as.integer(cuentas[n]);if(is.na(observado))observado<-0L
 check(paste0('familia_',n),observado==esperado,observado)
}
check('calibracion_110',nrow(cal)==110L,nrow(cal))
check('test_87',nrow(etiq)==87L,nrow(etiq))
check('test_positivos_24',sum(etiq$ATT_FLAG_dia)==24L,sum(etiq$ATT_FLAG_dia))
check('test_horas_407',sum(etiq$horas_ataque)==407L,sum(etiq$horas_ataque))
spe<-umb[umb$indicador=='SPE' & umb$regla=='individual_05',,drop=FALSE]
check('SPE_indice_106',nrow(spe)==1L && spe$rango_k==106L,if(nrow(spe)==1L)spe$rango_k else NA)
check('SPE_orden_106',nrow(spe)==1L &&
 abs(spe$umbral-sort(cal$SPE)[106L])<1e-10,if(nrow(spe)==1L)spe$umbral else NA)
check('metodos_seis',nrow(metricas)==6L,nrow(metricas))
check('concordancia_confusion_26',nrow(aud26)==6L && all(aud26$coincide_tabla),
 sum(aud26$coincide_tabla))
check('ventanas_94',nrow(win)==94L,nrow(win))
check('bootstrap_4000',nrow(boot)==4000L,nrow(boot))
fp<-res26[res26$metodo=='FM',,drop=FALSE]
check('FM_RDS_disponible',nrow(fp)==1L && is.finite(fp$AUC_RDS) && is.finite(fp$AP_RDS),
 if(nrow(fp)==1L)paste(fp$AUC_RDS,fp$AP_RDS,sep='/') else NA)
check('dataset04_13_positivos',any(c04$metodo=='MFPCA_SPE' &
 c04$n_dias_positivos_conocidos==13L & c04$positivos_detectados==13L),
 'positivos conocidos; otros dias sin negativos verificados')
# Comparar resultados principales y exploratorios con la corrida ya validada.
# all.equal permite diferencias numericas minimas (tolerancia 1e-9), no nuevos ajustes.
referencia<-file.path(raiz,'Configuracion','Verificacion','Referencia_numerica_corrida_validada')
for(n in c('10_metricas_diarias_test.csv','11_metricas_PCA_test.csv',
           '12_comparacion_sensibilidad.csv','08_umbrales_calibrados.csv',
           '24_deteccion_positivos_dataset04.csv')){
 previo<-utils::read.csv(file.path(referencia,n),stringsAsFactors=FALSE,check.names=FALSE)
 actual<-leer(n)
 cmp<-all.equal(previo,actual,tolerance=1e-9,check.attributes=FALSE)
 check(paste0('concordancia_',sub('[.]csv$','',n)),isTRUE(cmp),
       if(isTRUE(cmp))'Coincide con corrida validada' else cmp)
}
# El cierre FM debe ser concordante, no solo disponer de valores RDS.
check('FM_RDS_concordancia', nrow(fp)==1L &&
      max(abs(c(fp$AUC_publicada-fp$AUC_RDS,fp$AP_publicada-fp$AP_RDS)))<1e-10,
      if(nrow(fp)==1L) max(abs(c(fp$AUC_publicada-fp$AUC_RDS,fp$AP_publicada-fp$AP_RDS))) else NA)
write.csv(verificaciones,file.path(tab,'27_invariantes_cierre_reproducible.csv'),row.names=FALSE)
if(any(verificaciones$estado!='OK')){
 writeLines(c('CIERRE NO CONFORME',capture.output(print(verificaciones,row.names=FALSE))),
 file.path(repd,'27_informe_cierre_no_conforme.txt'))
 stop('PASO 27: controles fallidos: ',paste(verificaciones$control[verificaciones$estado!='OK'],collapse=', '))
}
# FM: son dos niveles numericos, verificar equivalencia al RDS y NO maquillar CSV.
fm<-fp[1,,drop=FALSE]
difRds<-max(abs(c(fm$AUC_publicada-fm$AUC_RDS,fm$AP_publicada-fm$AP_RDS)))
nota<-if(is.finite(difRds) && difRds<1e-10)
 'FM desde RDS concuerda con cifras publicadas; diferencias CSV compatibles con precision de exportacion.' else
 'FM desde RDS NO coincide exactamente con publicacion: INVESTIGAR antes de editar Word.'
writeLines(c('BATADAL | CIERRE DE AUDITORIA SIN REAJUSTE',
 paste('Fecha:',Sys.time()),
 'Los controles estructurales fueron satisfactorios.',
 nota,
 paste('Diferencia maxima FM_RDS vs tabla:',format(difRds,digits=14)),
 'Las variantes posteriores a test son EXPLORATORIAS. No se ha probado validacion prospectiva.',
 'La cifra nominal de falsa alarma 5% NO es una garantia poblacional.',
 'Zona horaria oficial del dataset NO confirmada.',
 '',capture.output(print(verificaciones,row.names=FALSE))),
 file.path(repd,'27_informe_cierre_auditoria.txt'),useBytes=TRUE)
cat('PASO 27 OK: estructura coherente; ver nota FM en informe.\n')
