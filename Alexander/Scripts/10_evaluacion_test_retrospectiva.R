# =============================================================================
# BATADAL | PASO 10 - EVALUACION RETROSPECTIVA DIARIA EN TEST
# Continuidad: 00 -> 01 -> 02 -> 03 -> 04 -> 05 -> 06 -> 07 -> 08 -> 09 -> 10
# Version: 2026-11-10 | R base, sin nuevos paquetes
# =============================================================================
# OBJETIVO
# Comparar T2, SPE, 1-FM, OR exploratoria, Bonferroni y score conjunto M:
# matriz de confusion, sensibilidad, especificidad, precision, F1, ROC-AUC,
# Average Precision (AP), episodios detectados y graficos de test.
#
# RESTRICCIONES CIENTIFICAS
# - UNA prediccion/alarma POR DIA, nunca por hora.
# - SOLO se LEE el test previamente evaluado. NO se reentrena ni calibra.
# - Las 24 etiquetas diarias vienen exclusivamente del Paso 09.
# - Nunca se usa ATT_FLAG como predictor ni para modificar el umbral.
# - Los episodios 8-14 se describen, NO se mide latencia horaria.
# - Test NO CIEGO: hubo inspeccion historica previa del conjunto.
# - AUC/AP de OR y Bonferroni se calculan con MARGEN CONTINUO DERIVADO,
#   max(score/umbral), solamente como analisis EXPLORATORIO; sus alarmas
#   binarias siguen siendo exactamente las fijadas en Paso 08.
# - Este paso NO incluye todavia el comparador PCA convencional (paso siguiente).
# - PENDIENTE sensibilidad de ponderaciones del Paso 05 vs articulo.
# =============================================================================
options(stringsAsFactors = FALSE)

raiz <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
proc <- file.path(raiz, "Datos", "Procesados")
mod  <- file.path(raiz, "Modelos")
tab  <- file.path(raiz, "Resultados", "Tablas")
graf <- file.path(raiz, "Resultados", "Graficos")
repd <- file.path(raiz, "Resultados", "Reportes")
for (d in c(proc, tab, graf, repd)) dir.create(d, recursive=TRUE, showWarnings=FALSE)

rutas <- c(
  config   = file.path(raiz, "Configuracion", "00_configuracion.rds"),
  meta02   = file.path(proc, "02_metadatos_matrices.rds"),
  modelo05 = file.path(mod, "05_modelo_MFPCA_global.rds"),
  reglas08 = file.path(mod, "08_reglas_umbrales_diarios.rds"),
  alarmas08= file.path(proc, "08_alarmas_test.rds"),
  man08    = file.path(proc, "08_manifiesto_calibracion.rds"),
  etiquetas09 = file.path(proc, "09_etiquetas_diarias_test.rds"),
  man09    = file.path(proc, "09_manifiesto_etiquetas.rds"),
  eventos09= file.path(tab, "09_auditoria_7_eventos.csv")
)
falta <- rutas[!file.exists(rutas)]
if (length(falta)) stop("Faltan productos de los Pasos 00-09:\n", paste(falta, collapse="\n"))

cfg <- readRDS(rutas[["config"]])
meta <- readRDS(rutas[["meta02"]])
modelo <- readRDS(rutas[["modelo05"]])
reglas <- readRDS(rutas[["reglas08"]])
man08 <- readRDS(rutas[["man08"]])
y <- readRDS(rutas[["etiquetas09"]])
man09 <- readRDS(rutas[["man09"]])
a <- readRDS(rutas[["alarmas08"]])
eventos <- utils::read.csv(rutas[["eventos09"]], stringsAsFactors=FALSE,
                          check.names=FALSE)

md5 <- function(p) unname(as.character(tools::md5sum(p)))
# 10.1. Verificacion de trazabilidad: exactamente las reglas y datos de 08/09.
if (!identical(normalizePath(cfg$raiz, winslash="/", mustWork=TRUE), raiz) ||
    !identical(cfg$datos$horas, 0:23) ||
    cfg$separacion$n_ajuste != 255L ||
    cfg$separacion$n_calibracion != 110L ||
    isTRUE(cfg$separacion$seleccionar_con_test) ||
    isTRUE(cfg$evaluacion$generar_alarmas_horarias) ||
    modelo$K != 29L || modelo$n_entrenamiento != 255L ||
    !isTRUE(modelo$transformacion_fija) ||
    isTRUE(modelo$uso_test) || isTRUE(modelo$uso_etiquetas_ataque))
  stop("Protocolo o modelo de los Pasos 00/05 incompatible.")

if (!isTRUE(reglas$sin_etiquetas) || !isTRUE(reglas$sin_reajuste) ||
    !isTRUE(reglas$sin_uso_test_para_umbrales) ||
    !isTRUE(reglas$una_alarma_por_dia) ||
    !isTRUE(man08$no_evalua_test) || !isTRUE(man08$sin_ajuste_nuevo) ||
    !isTRUE(man09$solo_evaluacion) || !isTRUE(man09$no_modifica_modelo) ||
    !isTRUE(man09$no_modifica_umbrales) ||
    !identical(md5(rutas[["reglas08"]]), as.character(man08$md5_reglas)) ||
    !identical(md5(rutas[["reglas08"]]), as.character(man09$md5_reglas_08)) ||
    !identical(md5(rutas[["alarmas08"]]), as.character(man09$md5_entrada_08)) ||
    !identical(md5(rutas[["etiquetas09"]]), as.character(man09$md5_etiquetas)))
  stop("Huellas digitales o manifiestos de los Pasos 08/09 inconsistentes.")

ix_test <- which(basename(names(man08$md5_salidas)) == "08_alarmas_test.rds")
if (length(ix_test) != 1L ||
    !identical(md5(rutas[["alarmas08"]]),
               unname(as.character(man08$md5_salidas[[ix_test]]))))
  stop("El archivo de alarmas test no coincide con la firma del Paso 08.")

req_a <- c("grupo", "fecha", "T2", "SPE", "FM", "M",
           "alarma_T2_05", "alarma_SPE_05", "alarma_FM_05",
           "alarma_OR_exploratoria", "alarma_Bonferroni", "alarma_M_conjunto",
           "alarma_T2_Bonf", "alarma_SPE_Bonf", "alarma_FM_Bonf")
req_y <- c("fecha", "ATT_FLAG_dia", "horas_ataque", "IDs_ataque",
           "n_horas", "dia_completo")
if (!all(req_a %in% names(a)) || !all(req_y %in% names(y)))
  stop("Columnas requeridas de 08/09 ausentes. No se adivinan columnas.")
if (nrow(a) != 87L || nrow(y) != 87L ||
    !identical(as.character(a$fecha), as.character(y$fecha)) ||
    !identical(as.character(y$fecha), as.character(meta$fechas$test)) ||
    anyDuplicated(y$fecha) ||
    !identical(as.character(a$grupo), rep("test",87L)) ||
    anyNA(y) || anyNA(a) ||
    any(y$n_horas != 24L) || any(!y$dia_completo) ||
    !all(y$ATT_FLAG_dia %in% c(0L,1L)) ||
    sum(y$ATT_FLAG_dia) != 24L || sum(y$ATT_FLAG_dia==0L) != 63L ||
    sum(y$horas_ataque) != 407L ||
    length(unique(eventos$ID_ataque)) != 7L ||
    !setequal(as.integer(eventos$ID_ataque), 8:14) ||
    any(eventos$horas_documentadas != eventos$horas_reconstruidas))
  stop("Las etiquetas reconstruidas no coinciden con el Paso 09.")
if (any(!is.finite(as.matrix(a[c("T2","SPE","FM","M")]))) ||
    any(a$T2 < 0 | a$SPE < 0) ||
    any(a$FM < -1e-8 | a$FM > 1+1e-8))
  stop("Scores de test no finitos o fuera de rango.")

# Recuperar umbrales congelados, sin recalibracion.
umbrales <- reglas$umbrales
umbral <- function(indicador, regla) {
  z <- umbrales$umbral[umbrales$indicador == indicador &
                         umbrales$regla == regla]
  if (length(z) != 1L || !is.finite(z))
    stop("Umbral ausente, duplicado o no finito: ", indicador, "/", regla)
  as.numeric(z)
}
ind <- c("T2","SPE","FM")
lim_ind <- setNames(vapply(ind, umbral, numeric(1), regla="individual_05"),ind)
lim_bon <- setNames(vapply(ind, umbral, numeric(1), regla="bonferroni_05"),ind)
lim_M <- umbral("M", "conjunto_05")
if (any(c(lim_ind,lim_bon) <= 0) ||
    any(lim_bon < lim_ind) ||
    reglas$K != 29L || reglas$n_calibracion != 110L ||
    reglas$n_entrenamiento != 255L)
  stop("Reglas congeladas incompatibles con los Pasos 05/08.")

# Verificacion independiente de las seis alarmas BINARIAS de test.
calc <- list(
  alarma_T2_05 = as.integer(a$T2 > lim_ind[["T2"]]),
  alarma_SPE_05 = as.integer(a$SPE > lim_ind[["SPE"]]),
  alarma_FM_05 = as.integer(a$FM > lim_ind[["FM"]]),
  alarma_T2_Bonf = as.integer(a$T2 > lim_bon[["T2"]]),
  alarma_SPE_Bonf = as.integer(a$SPE > lim_bon[["SPE"]]),
  alarma_FM_Bonf = as.integer(a$FM > lim_bon[["FM"]]),
  alarma_M_conjunto = as.integer(a$M > lim_M)
)
calc$alarma_OR_exploratoria <- as.integer(calc$alarma_T2_05 +
                        calc$alarma_SPE_05 + calc$alarma_FM_05 > 0L)
calc$alarma_Bonferroni <- as.integer(calc$alarma_T2_Bonf +
                        calc$alarma_SPE_Bonf + calc$alarma_FM_Bonf > 0L)
for (nm in names(calc)) {
  if (!identical(as.integer(a[[nm]]), calc[[nm]]))
    stop("Alarma ",nm," no reproduce el umbral congelado del Paso 08.")
}
# Verificacion independiente del score robusto conjunto M.
esc <- reglas$escalas_M_entrenamiento
if (!identical(as.character(esc$indicador), ind) ||
    any(!is.finite(esc$mediana_entrenamiento)) ||
    any(!is.finite(esc$escala_entrenamiento)) ||
    any(esc$escala_entrenamiento <= 0))
  stop("Escalas M de entrenamiento no validas.")
M_check <- apply(sapply(seq_along(ind),function(j) {
  (a[[ind[j]]] - esc$mediana_entrenamiento[j]) / esc$escala_entrenamiento[j]
}), 1L, max)
if (max(abs(M_check - a$M)) > 1e-8)
  stop("M no reproduce las escalas congeladas de entrenamiento.")

# 10.2. Definiciones reproducibles de ROC-AUC y Average Precision (con empates).
# Agrupamos valores de score IGUALES: AP es suma de incrementos de recall
# multiplicados por precision al terminar cada nivel de score (no es PR-AUC
# trapezoidal). ROC-AUC es el estadistico Mann-Whitney con empates al 50%.
curvas <- function(score, verdad, metodo) {
  if (length(score) != length(verdad) || any(!is.finite(score)) ||
      !all(verdad %in% 0:1)) stop("Datos invalidos para ROC/PR: ",metodo)
  npos <- sum(verdad == 1L); nneg <- sum(verdad == 0L)
  if (npos == 0L || nneg == 0L) stop("ROC/AP requieren ambas clases.")
  auc <- (sum(rank(score, ties.method="average")[verdad==1L]) -
          npos*(npos+1)/2)/(npos*nneg)
  indices <- order(-score)
  s <- as.numeric(score[indices]); t <- as.integer(verdad[indices])
  ult <- which(!duplicated(s, fromLast=TRUE))
  tp <- cumsum(t)[ult]; fp <- cumsum(1L-t)[ult]
  recall <- tp/npos; precision <- tp/(tp+fp)
  fpr <- fp/nneg; tpr <- recall
  dr <- diff(c(0,recall))
  ap <- sum(dr*precision)
  if (length(ult)<1L || any(diff(recall)<0) ||
      abs(tail(recall,1L)-1)>1e-12 ||
      abs(tail(fpr,1L)-1)>1e-12 ||
      auc < -1e-10 || auc>1+1e-10 || ap < -1e-10 || ap>1+1e-10)
    stop("Error en las curvas ROC/PR de ",metodo)
  roc <- data.frame(metodo=metodo, umbral_score=c(Inf,s[ult]),
                    FPR=c(0,fpr), TPR=c(0,tpr))
  pr <- data.frame(metodo=metodo, umbral_score=c(Inf,s[ult]),
                   recall=c(0,recall), precision=c(1,precision))
  list(AUC=as.numeric(auc),AP=as.numeric(ap),ROC=roc,PR=pr)
}

verdad <- as.integer(y$ATT_FLAG_dia)
# MARGEN de OR/Bonf: >1 reproduce EXACTAMENTE la alarma original.
# Son scores derivados DESCRIPTIVOS, no modelos nuevos ni tuning con test.
mat <- as.matrix(a[ind])
margen_or <- apply(sweep(mat,2L,lim_ind,"/"),1L,max)
margen_bon <- apply(sweep(mat,2L,lim_bon,"/"),1L,max)
if (!identical(as.integer(margen_or > 1), calc$alarma_OR_exploratoria) ||
    !identical(as.integer(margen_bon > 1), calc$alarma_Bonferroni))
  stop("Los margenes exploratorios no reproducen las alarmas OR/Bonferroni.")

metodos <- data.frame(
  metodo=c("T2","SPE","FM","OR_exploratoria","Bonferroni","M_conjunto"),
  columna_alarma=c("alarma_T2_05","alarma_SPE_05","alarma_FM_05",
                  "alarma_OR_exploratoria","alarma_Bonferroni","alarma_M_conjunto"),
  tipo_score=c(rep("principal_predefinido",3),"margen_exploratorio",
               "margen_exploratorio","principal_predefinido"),
  stringsAsFactors=FALSE)
scores_continuos <- list(T2=as.numeric(a$T2), SPE=as.numeric(a$SPE),
  FM=as.numeric(a$FM), OR_exploratoria=as.numeric(margen_or),
  Bonferroni=as.numeric(margen_bon), M_conjunto=as.numeric(a$M))

# 10.3. Matrices de confusion y metricas por DIA.
seguro <- function(n,d) if (d>0) as.numeric(n/d) else 0
metricas <- vector("list",nrow(metodos)); matrices_conf <- vector("list",nrow(metodos))
curvas_por_metodo <- vector("list",nrow(metodos))
for (i in seq_len(nrow(metodos))) {
  m <- metodos$metodo[i]; col <- metodos$columna_alarma[i]
  pred <- as.integer(a[[col]])
  if (length(pred)!=87L || anyNA(pred) || !all(pred %in% 0:1))
    stop("Alarmas invalidas para ",m)
  TP <- sum(pred==1L & verdad==1L)
  FP <- sum(pred==1L & verdad==0L)
  TN <- sum(pred==0L & verdad==0L)
  FN <- sum(pred==0L & verdad==1L)
  if (TP+FN != 24L || TN+FP != 63L) stop("Matriz confusion mal calculada: ",m)
  sensibilidad <- seguro(TP,TP+FN)
  especificidad <- seguro(TN,TN+FP)
  precision <- seguro(TP,TP+FP)
  f1 <- seguro(2*TP,2*TP+FP+FN)
  cv <- curvas(scores_continuos[[m]], verdad,m)
  curvas_por_metodo[[i]] <- cv
  metricas[[i]] <- data.frame(metodo=m, n_dias=87L, positivos=24L,
    negativos=63L, TP=TP,FP=FP,TN=TN,FN=FN,
    sensibilidad=sensibilidad, especificidad=especificidad,
    precision=precision, F1=f1, exactitud=(TP+TN)/87,
    exactitud_equilibrada=(sensibilidad+especificidad)/2,
    FPR=seguro(FP,FP+TN), ROC_AUC=cv$AUC, Average_Precision=cv$AP,
    tipo_score_ROC_AP=metodos$tipo_score[i],
    stringsAsFactors=FALSE)
  matrices_conf[[i]] <- data.frame(metodo=m,
    verdad=c(1L,1L,0L,0L), prediccion=c(1L,0L,1L,0L),
    categoria=c("TP","FN","FP","TN"), n=c(TP,FN,FP,TN))
}
resumen <- do.call(rbind,metricas)
confusion <- do.call(rbind,matrices_conf)
roc_df <- do.call(rbind,lapply(curvas_por_metodo,`[[`,"ROC"))
pr_df <- do.call(rbind,lapply(curvas_por_metodo,`[[`,"PR"))
rownames(resumen)<-rownames(confusion)<-rownames(roc_df)<-rownames(pr_df)<-NULL

# 10.4. Una fila por dia: predicciones, referencia, scores y margen derivados.
por_dia <- data.frame(fecha=as.character(y$fecha),
  ataque_documentado=verdad, horas_ataque_documentadas=y$horas_ataque,
  episodio_IDs=y$IDs_ataque, T2=a$T2,SPE=a$SPE,score_1_menos_FM=a$FM,
  score_M=a$M,margen_OR_exploratorio=margen_or,
  margen_Bonferroni_exploratorio=margen_bon,
  a[metodos$columna_alarma],check.names=FALSE)

# Cobertura por episodio (NO tiempo de deteccion horario).
cobertura <- vector("list",nrow(eventos))
for (j in seq_len(nrow(eventos))) {
  id <- as.integer(eventos$ID_ataque[j])
  ids_por_dia <- strsplit(as.character(y$IDs_ataque),";",fixed=TRUE)
  ix <- which(vapply(ids_por_dia,function(v) as.character(id) %in% v,logical(1)))
  if (length(ix)!=as.integer(eventos$dias_afectados[j]))
    stop("Dias del episodio ",id," no coinciden con la auditoria del Paso 09.")
  for (i in seq_len(nrow(metodos))) {
    m <- metodos$metodo[i]
    dia_alarma <- ix[which(as.integer(a[[metodos$columna_alarma[i]]][ix])==1L)]
    dia_primero <- if(length(dia_alarma)) as.character(y$fecha[min(dia_alarma)]) else NA_character_
    demora_dias <- if(length(dia_alarma)) min(dia_alarma)-min(ix) else NA_integer_
    cobertura[[j]] <- rbind(cobertura[[j]],data.frame(
      ID_ataque=id,metodo=m,dias_afectados=length(ix),
      dias_afectados_con_alarma=length(dia_alarma),
      episodio_detectado=as.integer(length(dia_alarma)>0),
      primer_dia_con_alarma=dia_primero,
      diferencia_indices_dia=demora_dias,
      stringsAsFactors=FALSE))
  }
}
cobertura <- do.call(rbind,cobertura)
rownames(cobertura)<-NULL
resumen_eventos <- do.call(rbind,lapply(split(cobertura,cobertura$metodo),function(z) {
  data.frame(metodo=z$metodo[1],episodios_totales=nrow(z),
             episodios_detectados=sum(z$episodio_detectado),
             cobertura_episodios=mean(z$episodio_detectado))
}))
rownames(resumen_eventos)<-NULL
resumen_eventos <- resumen_eventos[match(metodos$metodo,resumen_eventos$metodo),,drop=FALSE]

# 10.4b. Sensibilidad por horas DOCUMENTADAS DENTRO del dia (no alarmas horarias).
pos <- which(y$ATT_FLAG_dia==1L)
if (length(pos)!=24L) stop('Hay que reconstruir las etiquetas primero.')
rangos <- cut(as.numeric(y$horas_ataque[pos]),breaks=c(0,11,23,24),
  labels=c('1-11_horas','12-23_horas','24_horas'),right=TRUE)
if (anyNA(rangos)) stop('Horas fuera de 1 a 24 en positivos.')
sens_horas <- do.call(rbind,lapply(seq_len(nrow(metodos)),function(j) {
  pred <- as.integer(a[[metodos$columna_alarma[[j]]]])
  do.call(rbind,lapply(levels(rangos),function(r) {
    ix <- pos[as.character(rangos)==r]
    data.frame(metodo=metodos$metodo[[j]],horas_documentadas_en_dia=r,
      dias_positivos=length(ix),dias_detectados=sum(pred[ix]),
      sensibilidad_diaria=mean(pred[ix]),
      observacion='NO_ES_ALARMA_HORARIA',stringsAsFactors=FALSE)
  }))
}))
rownames(sens_horas) <- NULL

# 10.5. Archivos tabulares (no cambian ninguna entrada previa).
outputs <- c(
  metricas=file.path(tab,"10_metricas_diarias_test.csv"),
  confusion=file.path(tab,"10_matrices_confusion_test.csv"),
  predicciones=file.path(tab,"10_predicciones_diarias_test.csv"),
  episodios=file.path(tab,"10_cobertura_por_episodio.csv"),
  resumen_episodios=file.path(tab,"10_resumen_episodios.csv"),
  ROC=file.path(tab,"10_puntos_ROC.csv"),
  PR=file.path(tab,"10_puntos_Precision_Recall.csv")
)
utils::write.csv(resumen,outputs[["metricas"]],row.names=FALSE,na="")
utils::write.csv(confusion,outputs[["confusion"]],row.names=FALSE)
utils::write.csv(sens_horas,file.path(tab,'10_sensibilidad_por_horas_ataque_en_dia.csv'),row.names=FALSE)
utils::write.csv(por_dia,outputs[["predicciones"]],row.names=FALSE,na="")
utils::write.csv(cobertura,outputs[["episodios"]],row.names=FALSE,na="")
utils::write.csv(resumen_eventos,outputs[["resumen_episodios"]],row.names=FALSE)
utils::write.csv(roc_df,outputs[["ROC"]],row.names=FALSE)
utils::write.csv(pr_df,outputs[["PR"]],row.names=FALSE)

# 10.6. Graficos. Solo se ejecutan DESPUES de congelacion y evaluacion.
colores <- c("#2A5B84","#C35F35","#258C83","#8A5BB4","#737373","#C59A23")
names(colores) <- metodos$metodo
figuras <- character()
crear_png <- function(nombre, accion, ancho=1300, alto=780) {
  ruta <- file.path(graf,paste0("10_",nombre,".png"))
  grDevices::png(ruta,width=ancho,height=alto,res=145)
  tryCatch(accion(),finally=grDevices::dev.off())
  figuras <<- c(figuras,ruta)
}

crear_png("ROC_test",function() {
  graphics::plot(c(0,1),c(0,1),type="n",xlab="Tasa de falsos positivos (1 - especificidad)",
                 ylab="Sensibilidad",main="BATADAL test (87 dias): curvas ROC")
  graphics::abline(0,1,lty=3,col="gray55")
  for (i in seq_len(nrow(metodos))) {
    m<-metodos$metodo[i]; z<-curvas_por_metodo[[i]]$ROC
    graphics::lines(z$FPR,z$TPR,type="s",lwd=2,col=colores[[m]])
  }
  labs<-paste0(metodos$metodo," (AUC=",sprintf("%.3f",resumen$ROC_AUC),")",
               ifelse(metodos$tipo_score=="margen_exploratorio"," *",""))
  graphics::legend("bottomright",legend=labs,col=colores,lty=1,lwd=2,
                   cex=.74,bty="n")
  graphics::mtext("* OR/Bonf: margen continuo derivado exploratorio, no regla optimizada",side=1,line=4,cex=.63)
})
crear_png("Precision_Recall_test",function() {
  graphics::plot(c(0,1),c(0,1),type="n",ylim=c(0,1),xlab="Sensibilidad (recall)",
                 ylab="Precision",main="BATADAL test: Precision-Recall (AP no trapezoidal)")
  graphics::abline(h=24/87,col="gray55",lty=3)
  for (i in seq_len(nrow(metodos))) {
    m<-metodos$metodo[i]; z<-curvas_por_metodo[[i]]$PR
    graphics::lines(z$recall,z$precision,type="s",lwd=2,col=colores[[m]])
  }
  labs<-paste0(metodos$metodo," (AP=",sprintf("%.3f",resumen$Average_Precision),")",
               ifelse(metodos$tipo_score=="margen_exploratorio"," *",""))
  graphics::legend("topright",legend=labs,col=colores,lty=1,lwd=2,cex=.75,bty="n")
  graphics::mtext("Base de positivos: 24/87; * margenes derivados exploratorios",side=1,line=4,cex=.7)
})
crear_png("Metodos_matriz_confusion",function() {
  op<-graphics::par(mfrow=c(2,3),mar=c(4,4,3,1),oma=c(0,0,3,0))
  on.exit(graphics::par(op),add=TRUE)
  for(i in seq_len(nrow(resumen))) {
    z<-resumen[i,]
    vals<-c(z$TP,z$FN,z$FP,z$TN)
    bp<-graphics::barplot(vals,names.arg=c("TP","FN","FP","TN"),
                          col=c("#258C83","#C76A60","#C59A23","#5C8CB4"),
                          ylim=c(0,68),ylab="Dias",main=z$metodo)
    graphics::text(bp,vals+2,labels=vals,cex=.85)
  }
  graphics::mtext("Matrices de confusion por DIA (24 positivos, 63 negativos)",
                  side=3,outer=TRUE,line=1,font=2)
},ancho=1450,alto=950)
crear_png("Comparacion_metricas",function() {
  mx<-t(as.matrix(resumen[c("sensibilidad","especificidad","precision","F1")]))
  bp<-graphics::barplot(mx,beside=TRUE,col=c("#258C83","#5C8CB4","#C59A23","#C76A60"),
    ylim=c(0,1.08),names.arg=resumen$metodo,las=2,
    ylab="Proporcion",main="BATADAL test: comparacion diaria de indicadores")
  graphics::legend("topright",legend=c("Sensibilidad","Especificidad","Precision","F1"),
                   fill=c("#258C83","#5C8CB4","#C59A23","#C76A60"),bty="n",cex=.78)
},ancho=1500,alto=850)
crear_png("Alarmas_y_ataques_test",function() {
  nt <- nrow(y); nr <- nrow(metodos)+1L
  graphics::plot(c(0.5,nt+.5),c(.5,nr+.5),type="n",axes=FALSE,
                 xlab="Dia consecutivo del test (87 dias)",ylab="",
                 main="BATADAL: ataques documentados y alarmas diarias")
  etiquetas <- c("Ataque documentado",metodos$metodo)
  for(j in seq_len(nr)) {
    datos <- if (j==1L) verdad else as.integer(a[[metodos$columna_alarma[j-1L]]])
    for (i in which(datos==1L))
      graphics::rect(i-.47,nr-j+1-.38,i+.47,nr-j+1+.38,
                     col=if (j==1L) "#C76A60" else colores[[metodos$metodo[j-1L]]],border=NA)
  }
  graphics::axis(1,at=seq(1,87,by=7))
  graphics::axis(2,at=nr:1,labels=etiquetas,las=1,tick=FALSE,cex.axis=.72)
  graphics::box()
  graphics::mtext("Una celda = una alarma/etiqueta por dia; no son alarmas horarias",side=1,line=3,cex=.78)
},ancho=1510,alto=720)
for (indicador in c("T2","SPE","FM","M")) {
  ind_copia<-indicador
  crear_png(paste0("Serie_",ind_copia,"_test"),function() {
    lim <- if (ind_copia=="M") lim_M else lim_ind[[ind_copia]]
    ss <- as.numeric(a[[ind_copia]])
    rango_y <- grDevices::extendrange(c(ss,lim), f=.07)
    graphics::plot(seq_along(ss),ss,type="n",ylim=rango_y,
                   xlab="Dia del test (orden cronologico)",
                   ylab=paste0("Score ",ind_copia),
                   main=paste0("Test: ",ind_copia," y umbral congelado de calibracion"))
    for (i in which(verdad==1L)) graphics::rect(i-.5,rango_y[1],
                       i+.5,rango_y[2],
                       col=grDevices::adjustcolor("#C76A60",alpha.f=.12),border=NA)
    graphics::lines(seq_along(ss),ss,type="b",pch=16,cex=.32,col="#2A5B84")
    graphics::abline(h=lim,col="#C76A60",lwd=2,lty=2)
    graphics::legend("topright",c("Score", "Umbral (solo calibracion)",
                       "Dia con ataque documentado"),lty=c(1,2,NA),
                       pch=c(16,NA,15),col=c("#2A5B84","#C76A60",
                        grDevices::adjustcolor("#C76A60",alpha.f=.25)),bty="n",cex=.72)
  })
}

# 10.7. Reporte y manifiesto de provenance.
reporte <- c(
  "BATADAL | PASO 10 | EVALUACION RETROSPECTIVA DIARIA",
  paste0("Fecha de ejecucion: ",Sys.time()),
  "Unidad de analisis: 1 dia = 24 lecturas por senal; N=87.",
  "Verdad de referencia: 24 dias positivos / 63 negativos de 7 episodios.",
  "Entrenamiento 255 dias; calibracion 110 dias; K=29; 36 senales globales.",
  "Se usaron sin modificacion las alarmas y umbrales guardados en Paso 08.",
  "Etiquetas de test reconstruidas en Paso 09 (extremos horarios inclusivos).",
  "TP, FP, TN, FN son DIAS (no horas ni observaciones individuales).",
  "ROC-AUC: Mann-Whitney con correccion de empates.",
  "Average Precision: suma de incrementos de sensibilidad x precision,",
  "agrupando empates; NO equivale a area PR trapezoidal.",
  "Para OR y Bonferroni, AUC/AP proceden de max(score/umbral),",
  "un margen CONTINUO DERIVADO SOLO para comparacion exploratoria;",
  "sus alarmas binarias y su F1 no se han modificado.",
  "Precision=0 si el metodo no predice ningun positivo (convencion explicita).",
  "La ausencia de una alarma horaria no se estudia en este articulo.",
  "Cobertura episodica: al menos un dia etiquetado positivo con alarma;",
  "la diferencia de indices diarios NO es tiempo de deteccion horario.",
  "Test historicamente consultado; evaluacion retrospectiva NO CIEGA;",
  "no es prueba externa prospectiva ni garantia de generalizacion.",
  "OR exploratoria NO garantiza FPR global de 5%.",
  "Bonferroni con n_cal=110 usa el maximo de calibracion y es conservadora.",
  "ACF/Ljung-Box no demuestran independencia de las observaciones.",
  "El Paso 05 aplica ponderacion original SIN piso P10.",
  "La sensibilidad de pesos P10 se ejecuta en el Paso 12 como analisis",
  "EXPLORATORIO post-test; no reemplaza esta evaluacion original.",
  "Pendiente implementacion comparador PCA convencional de resumenes diarios.",
  "Las 7 senales constantes de entrenamiento se auditan fuera de MFPCA.",
  "Este Paso 10 no reajusta modelo, umbrales, pesos, bases o componentes."
)
writeLines(reporte,file.path(repd,"10_informe_evaluacion_retrospectiva.txt"),useBytes=TRUE)
resultado10 <- list(metricas=resumen, matrices_confusion=confusion,
                    predicciones_diarias=por_dia, episodios=cobertura,
                    curvas_ROC=roc_df, curvas_PR=pr_df,
                    version="2026-11-10", sin_reajuste=TRUE,
                    solo_evaluacion_retrospectiva=TRUE)
salida_rds <- file.path(proc,"10_evaluacion_test_retrospectiva.rds")
saveRDS(resultado10,salida_rds,compress="xz")
manifest10 <- list(paso=10L,n_test=87L,n_positivos=24L,n_negativos=63L,
                   K=as.integer(modelo$K), n_reglas=nrow(resumen),
                   md5_entrada_reglas08=md5(rutas[["reglas08"]]),
                   md5_entrada_alarmas08=md5(rutas[["alarmas08"]]),
                   md5_entrada_etiquetas09=md5(rutas[["etiquetas09"]]),
                   md5_salidas=tools::md5sum(c(outputs,salida_rds,figuras)),
                   evaluacion_retrospectiva_no_ciega=TRUE,
                   no_reajuste=TRUE,
                   comparador_PCA_pendiente=TRUE)
saveRDS(manifest10,file.path(proc,"10_manifiesto_evaluacion.rds"),compress="xz")

cat("\n=== CONTROL DE CONTINUIDAD PASO 09 -> 10 ===\n")
cat("Test: ",nrow(y)," dias | positivos: ",sum(verdad),
    " | negativos: ",sum(verdad==0L)," | K: ",modelo$K,"\n",sep="")
cat("Huellas 08/09 verificadas. Umbrales/alarmas reproducidos sin cambios.\n")
cat("\n=== MATRICES DE CONFUSION Y METRICAS TEST (DIARIAS) ===\n")
print(resumen[,c("metodo","TP","FP","TN","FN","sensibilidad",
                "especificidad","precision","F1","ROC_AUC","Average_Precision")],
      row.names=FALSE,digits=5)
cat("\n=== COBERTURA DE LOS SIETE EPISODIOS (POR DIA) ===\n")
print(resumen_eventos,row.names=FALSE,digits=5)
cat("\n=== CONTROL FINAL Y LIMITACIONES ===\n")
cat("ROC/AP de OR y Bonf usan margen relativo EXPLORATORIO; etiquetas NO ajustan reglas.\n")
cat("Test retrospectivo NO ciego; modelo PCA de referencia aun pendiente.\n")
cat("P10: sensibilidad EXPLORATORIA prevista en Paso 12; modelo original intacto.\n")
cat("PASO 10 FINALIZADO. Siguiente: PCA convencional y comparacion final.\n")
