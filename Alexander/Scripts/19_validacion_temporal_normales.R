# =============================================================================
# BATADAL V8 | PASO 19 - VALIDACION CRONOLOGICA SECUNDARIA 200/80/85
# REAJUSTA bases, pesos y MFPCA exclusivamente en 200 dias de dataset03.
# CALIBRA en dias 201:280 y EVALUA falsas alarmas en dias 281:365.
# No accede a test, dataset04, ATT_FLAG ni al modelo MFPCA original para ajustar.
# Es una prueba temporal RETROSPECTIVA en dias normales, NO una validacion
# ciega de ataques, NO reemplaza el experimento primario 255/110/87.
# =============================================================================
options(stringsAsFactors=FALSE)
raiz <- normalizePath(getwd(),winslash='/',mustWork=TRUE)
proc <- file.path(raiz,'Datos','Procesados')
tab <- file.path(raiz,'Resultados','Tablas')
gra <- file.path(raiz,'Resultados','Graficos')
repd <- file.path(raiz,'Resultados','Reportes')
mods <- file.path(raiz,'Modelos')
for(p in c(tab,gra,repd,mods)) dir.create(p,recursive=TRUE,showWarnings=FALSE)
if(!requireNamespace('fda',quietly=TRUE))stop('PASO 19: instale fda: install.packages("fda")')
req <- c(file.path(proc,'02_matrices_entrenamiento.rds'),
         file.path(proc,'02_matrices_calibracion.rds'),
         file.path(raiz,'Configuracion','00_configuracion.rds'))
if(any(!file.exists(req)))stop('PASO 19: faltan matrices de Paso 02 y/o cfg.')
train255 <- readRDS(req[1]); cal110 <- readRDS(req[2]); cfg <- readRDS(req[3])
if(!identical(names(train255),names(cal110)) || length(train255)!=43L)
  stop('PASO 19: cambian variables o falta alguna de las 43.')
M365 <- lapply(names(train255),function(v)rbind(train255[[v]],cal110[[v]]))
names(M365) <- names(train255)
fechas <- rownames(M365[[1]])
if(length(fechas)!=365L || anyDuplicated(fechas) ||
   anyNA(as.Date(fechas)) || !identical(as.integer(diff(as.Date(fechas))),rep(1L,364L)))
  stop('PASO 19: dataset03 no tiene 365 dias cronologicos consecutivos.')
if(any(vapply(M365,function(x)!is.matrix(x) || !identical(dim(x),c(365L,24L)) ||
         any(!is.finite(x)) || !identical(rownames(x),fechas),logical(1))))
  stop('PASO 19: una matriz diaria no es valida.')
indice_train <- 1:200; indice_cal <- 201:280; indice_eval <- 281:365
stopifnot(!length(intersect(indice_train,indice_cal)),
          !length(intersect(indice_train,indice_eval)),
          !length(intersect(indice_cal,indice_eval)))
# Aplicacion EXACTA de familias/candidatos/penalizacion/regla GCV del Paso 03.
nb_B <- as.integer(cfg$representacion$bspline_nbase)
lam_B <- as.numeric(cfg$representacion$bspline_lambda)
nb_F <- as.integer(cfg$representacion$fourier_nbase)
max_per <- as.numeric(cfg$representacion$razon_maxima_periodicidad)
tol <- as.numeric(cfg$representacion$tolerancia_empate_gcv)
# La matriz lineal de suavizado depende del candidato, no del dia.
construir_suavizador <- function(fam,nb,lambda){
  tryCatch({
    if(fam=='Bspline'){
      base <- fda::create.bspline.basis(rangeval=c(0,24),nbasis=nb,norder=4)
      R <- fda::eval.penalty(base,Lfdobj=2)
    } else {
      base <- fda::create.fourier.basis(rangeval=c(0,24),nbasis=nb,period=24)
      R <- matrix(0,nb,nb)
    }
    B <- as.matrix(fda::eval.basis(0:23,base))
    S <- B %*% solve(crossprod(B)+lambda*R,t(B))
    df <- sum(diag(S))
    if(!all(is.finite(S)) || !is.finite(df) || df<=0 || df>=23.9)
      return(NULL)
    list(familia=fam,nbase=nb,lambda=lambda,S=S,df=df)
  },error=function(e)NULL)
}
candidatos <- list()
for(nb in nb_B) for(l in lam_B){
  ajuste <- construir_suavizador('Bspline',nb,l)
  if(!is.null(ajuste)) candidatos[[length(candidatos)+1L]] <- ajuste
}
for(nb in nb_F){
  ajuste <- construir_suavizador('Fourier',nb,0)
  if(!is.null(ajuste)) candidatos[[length(candidatos)+1L]] <- ajuste
}
if(length(candidatos)<length(nb_B)*length(lam_B))
  stop('PASO 19: no se pudieron construir los suavizadores B-spline.')
razon_periodicidad <- function(M){
  saltos <- abs(M[-1L,1L]-M[-nrow(M),24L])
  cambios <- abs(M[,2:24,drop=FALSE]-M[,1:23,drop=FALSE])
  piso <- max(1e-9,0.1*stats::IQR(as.vector(M)),0.1*mean(cambios))
  stats::median(saltos)/max(stats::median(as.vector(cambios)),piso)
}
seleccion <- list(); bloques <- list(); pesos <- c(); medias <- list()
for(v in names(M365)){
  M <- M365[[v]]; A <- M[indice_train,,drop=FALSE]
  valores <- unique(as.vector(A))
  if(length(valores)==1L){
    seleccion[[v]] <- data.frame(variable=v,tipo='constante_excluida',familia='Constante',
      nbase=NA_integer_,lambda=NA_real_,GCV=NA_real_,df=NA_real_,
      razon_periodicidad=NA_real_,stringsAsFactors=FALSE)
    next
  }
  binaria <- all(valores %in% c(0,1))
  if(binaria){
    representada <- M
    tipo <- 'binaria_escalonada'
    eleccion <- list(familia='Escalonada',nbase=NA_integer_,lambda=NA_real_,df=NA_real_)
    gcv <- NA_real_; razon <- NA_real_
  } else {
    razon <- razon_periodicidad(A)
    admiss <- is.finite(razon)&&razon<=max_per
    elegibles <- Filter(function(c)c$familia=='Bspline' || admiss,candidatos)
    punt <- vapply(elegibles,function(c){
      E <- A - A %*% t(c$S)
      mean(E^2)/(1-c$df/24)^2
    },numeric(1))
    validos <- which(is.finite(punt) & punt>=0)
    if(!length(validos))stop('PASO 19: sin suavizado admisible para ',v)
    min_gcv <- min(punt[validos])
    empatados <- validos[punt[validos] <= min_gcv*(1+tol)+1e-15]
    desempate <- order(vapply(elegibles[empatados],function(c)c$df,numeric(1)),
                       vapply(elegibles[empatados],function(c)c$nbase,integer(1)),
                       punt[empatados])
    ganador <- empatados[desempate[1L]]
    eleccion <- elegibles[[ganador]]
    gcv <- punt[[ganador]]
    representada <- M %*% t(eleccion$S)
    tipo <- 'continua'
  }
  # Varianza funcional integrada calculada SOLO con los 200 dias iniciales.
  Q <- representada[indice_train,,drop=FALSE]
  mu <- colMeans(Q)
  C <- sweep(Q,2,mu,'-')
  q <- sum(C^2)/((length(indice_train)-1L)*24)
  if(!is.finite(q) || q<=1e-14){
    seleccion[[v]] <- data.frame(variable=v,tipo='varianza_casi_nula_excluida',
      familia=eleccion$familia,nbase=eleccion$nbase,lambda=eleccion$lambda,
      GCV=gcv,df=eleccion$df,razon_periodicidad=razon,stringsAsFactors=FALSE)
    next
  }
  medias[[v]] <- mu; pesos[v] <- q
  bloques[[v]] <- sweep(representada,2,mu,'-')/sqrt(24*q)
  seleccion[[v]] <- data.frame(variable=v,tipo=tipo,
    familia=eleccion$familia,nbase=eleccion$nbase,lambda=eleccion$lambda,
    GCV=gcv,df=eleccion$df,razon_periodicidad=razon,stringsAsFactors=FALSE)
}
seleccion <- do.call(rbind,seleccion);rownames(seleccion)<-NULL
if(length(bloques)<10L)stop('PASO 19: muy pocas senales activas.')
Y <- do.call(cbind,bloques)
colnames(Y) <- unlist(lapply(names(bloques),function(v)paste(v,sprintf('h%02d',0:23),sep='__')))
if(nrow(Y)!=365L || any(!is.finite(Y)))stop('PASO 19: matriz ponderada no valida.')
T <- Y[indice_train,,drop=FALSE]
if(max(abs(colMeans(T)))>1e-8)stop('PASO 19: el entrenamiento no esta centrado.')
max_k <- min(as.integer(cfg$mfpca$max_componentes),nrow(T)-1L,ncol(T))
s <- svd(T,nu=0L,nv=max_k)
valores <- s$d^2/(nrow(T)-1L)
if(sum(valores)<=0)stop('PASO 19: traza invalida.')
prop <- cumsum(valores)/sum(valores)
K <- which(prop>=as.numeric(cfg$mfpca$varianza_objetivo))[1L]
logro <- !is.na(K) && K<=max_k
if(!logro)K <- max_k
V <- s$v[,seq_len(K),drop=FALSE]
sc <- Y %*% V
resid <- Y - sc %*% t(V)
SPE <- rowSums(resid^2)
T2 <- rowSums(sweep(sc^2,2,valores[seq_len(K)],'/'))
if(any(!is.finite(SPE)) || any(!is.finite(T2)))stop('PASO 19: scores invalidos.')
# Cuantil empirico con la MISMA regla del experimento principal.
q_cal <- function(v,alpha=0.05){
  n <- length(v); k <- ceiling((n+1)*(1-alpha))
  if(k>n)stop('PASO 19: indice fuera del rango de calibracion.')
  list(k=k,h=sort(v)[k])
}
uS <- q_cal(SPE[indice_cal]); uT <- q_cal(T2[indice_cal])
alarmaS <- as.integer(SPE > uS$h); alarmaT <- as.integer(T2 > uT$h)
indices <- c(rep('entrenamiento_secundario',200),rep('calibracion_secundaria',80),
             rep('verificacion_normal_no_utilizada',85))
scores <- data.frame(fecha=fechas,indice=seq_len(365),grupo=indices,
 SPE=SPE,T2=T2,alarma_SPE=alarmaS,alarma_T2=alarmaT,stringsAsFactors=FALSE)
res <- do.call(rbind,lapply(c('SPE','T2'),function(m){
 a <- if(m=='SPE')alarmaS else alarmaT
 h <- if(m=='SPE')uS else uT
 data.frame(indicador=m,n_ajuste=200L,n_calibracion=80L,n_verificacion=85L,
 K=K,umbral=h$h,indice_orden_umbral=h$k,
 alarmas_cal=sum(a[indice_cal]),
 alarmas_verificacion=sum(a[indice_eval]),
 tasa_falsas_alarmas_verificacion=mean(a[indice_eval]),
 especificidad_verificacion=1-mean(a[indice_eval]),
 K_objetivo_logrado=logro,varianza_acumulada=prop[K],
 validacion_ciega_ataques=FALSE,interpretacion='retrospectiva_normal_sin_ataques',
 stringsAsFactors=FALSE)
}))
utils::write.csv(seleccion,file.path(tab,'19_bases_y_senales_entrenamiento_200.csv'),row.names=FALSE)
utils::write.csv(scores,file.path(tab,'19_scores_200_80_85.csv'),row.names=FALSE)
utils::write.csv(res,file.path(tab,'19_validacion_temporal_normales_200_80_85.csv'),row.names=FALSE)
saveRDS(list(tipo='MFPCA_secundaria_reajustada_200',n=200L,K=K,
 variables=names(bloques),varianzas=pesos,medias=medias,base_seleccionada=seleccion,
 cargas=V,autovalores=valores,umbral_SPE=uS$h,umbral_T2=uT$h,
 fechas=fechas,hash_entrada=tools::md5sum(file.path(raiz,'Datos','Originales',
 'BATADAL_training_dataset03.csv')),sin_ataques=TRUE,
 sin_test=TRUE,secundario=TRUE),file.path(mods,'19_modelo_secundario_200.rds'),compress='xz')
grDevices::png(file.path(gra,'19_SPE_validacion_temporal_normales.png'),width=1280,height=710,res=120)
graphics::plot(seq_len(365),SPE,type='l',xlab='Indice cronologico de dia normal (dataset03)',
 ylab='SPE secundario',main='Validacion temporal secundaria 200 / 80 / 85')
graphics::abline(v=c(200.5,280.5),lty=3,col='grey40')
graphics::abline(h=uS$h,lty=2,col='red')
graphics::legend('topleft',legend=c('SPE diario','Umbral fijado en 80 dias','Particiones'),
 col=c('black','red','grey40'),lty=c(1,2,3),bty='n')
grDevices::dev.off()
reporte <- c('BATADAL V8 PASO 19: validacion temporal normal secundaria',
 'Los 200 dias iniciales reestiman bases, medias, escalas y MFPCA.',
 'Los dias 201-280 calibran; 281-365 verifican falsas alarmas normales.',
 'No se utilizaron ATT_FLAG, test ni dataset04 para seleccionar modelos.',
 'No se prueba sensibilidad de ataques ni validacion ciega prospectiva.',
 paste('K secundario:',K,'; varianza explicada:',round(prop[K],6)),
 capture.output(print(res,row.names=FALSE)))
writeLines(reporte,file.path(repd,'19_informe_validacion_temporal_normales.txt'))
cat('PASO 19 FINALIZADO: entrenamiento 200, calibracion 80, normales verificacion 85.\n')
print(res,row.names=FALSE)
