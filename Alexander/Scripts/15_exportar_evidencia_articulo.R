# =============================================================================
# BATADAL | PASO 15 - EXPORTACION DE EVIDENCIAS PARA REDACCION CIENTIFICA
# Continuidad: pasos 00 -> 14. NO ajusta modelos, NO recalibra umbrales,
# NO calcula nuevas alarmas ni utiliza etiquetas para seleccionar variantes.
# Reune las tablas y 12 figuras verificadas por el Paso 14, el borrador en
# modo articulo y la trazabilidad. No incluye los CSV originales de BATADAL.
# =============================================================================
options(stringsAsFactors = FALSE)
raiz <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
proc <- file.path(raiz, "Datos", "Procesados")
tab <- file.path(raiz, "Resultados", "Tablas")
gra <- file.path(raiz, "Resultados", "Graficos")
rep <- file.path(raiz, "Resultados", "Reportes")

ruta_manifest14 <- file.path(proc, "14_manifiesto_consolidacion.rds")
ruta_indice <- file.path(tab, "14_indice_figuras_articulo.csv")
ruta_borrador <- file.path(rep, "14_borrador_resultados_discusion_ARTICULO.md")
indispensables <- c(ruta_manifest14, ruta_indice, ruta_borrador)
if (any(!file.exists(indispensables))) {
  stop("Faltan archivos del Paso 14. Ejecuta y verifica primero 14_consolidar_resultados_articulo.R:\n",
       paste(indispensables[!file.exists(indispensables)], collapse = "\n"))
}

m14 <- readRDS(ruta_manifest14)
if (!identical(as.integer(m14$paso), 14L) ||
    !identical(m14$tipo, "CONSOLIDACION_NO_AJUSTE") ||
    !identical(m14$validacion_ciega, FALSE) ||
    !identical(m14$variantes_post_test, TRUE) ||
    !identical(m14$no_se_entrenan_modelos, TRUE) ||
    !identical(m14$no_se_recalibran_umbrales, TRUE)) {
  stop("El manifiesto del Paso 14 no corresponde al protocolo auditado.")
}

# Controlar que no haya cambios en productos 14 antes de construir el paquete.
h14 <- m14$salidas_md5
if (is.null(names(h14)) || !length(h14) || any(!file.exists(names(h14)))) {
  stop("Faltan productos del Paso 14 referidos en su manifiesto.")
}
hoy14 <- unname(as.character(tools::md5sum(names(h14))))
if (!identical(hoy14, unname(as.character(h14)))) {
  stop("Al menos un archivo del Paso 14 fue modificado tras consolidarse. No exportar.")
}

figuras <- utils::read.csv(ruta_indice, stringsAsFactors = FALSE,
                           check.names = FALSE, fileEncoding = "UTF-8-BOM")
if (!all(c("orden", "archivo", "existe", "interpretacion") %in% names(figuras)) ||
    nrow(figuras) != 12L || anyDuplicated(figuras$archivo) ||
    !all(figuras$existe) ||
    any(!file.exists(file.path(gra, figuras$archivo)))) {
  stop("No se encontraron exactamente las 12 figuras previstas por el Paso 14.")
}

# Crear una entrega nueva sin sobrescribir trabajo anterior.
carpeta_entregas <- file.path(raiz, "Entregas")
dir.create(carpeta_entregas, recursive = TRUE, showWarnings = FALSE)
nombre_entrega <- "BATADAL_15_Material_Articulo"
carpeta <- file.path(carpeta_entregas, nombre_entrega)
ruta_zip <- file.path(carpeta_entregas, paste0(nombre_entrega, ".zip"))
if (dir.exists(carpeta) || file.exists(ruta_zip)) {
  intento <- 2L
  repeat {
    candidato <- sprintf('%s_%02d',nombre_entrega,intento)
    cdir <- file.path(carpeta_entregas,candidato)
    zdir <- file.path(carpeta_entregas,paste0(candidato,'.zip'))
    if (!dir.exists(cdir) && !file.exists(zdir)) break
    intento <- intento + 1L
  }
  nombre_entrega <- candidato;carpeta <- cdir;ruta_zip <- zdir
}
dir.create(carpeta,recursive=TRUE,showWarnings=FALSE)

copiar <- function(origen, subcarpeta, nombre = basename(origen)) {
  if (!file.exists(origen)) stop("No existe entrada requerida: ", origen)
  destino_dir <- file.path(carpeta, subcarpeta)
  dir.create(destino_dir, recursive = TRUE, showWarnings = FALSE)
  destino <- file.path(destino_dir, nombre)
  if (file.exists(destino)) stop("Colision de nombres en paquete: ", destino)
  if (!isTRUE(file.copy(origen, destino, overwrite = FALSE, copy.mode = TRUE))) {
    stop("No fue posible copiar: ", origen)
  }
  if (!identical(unname(as.character(tools::md5sum(origen))),
                 unname(as.character(tools::md5sum(destino))))) {
    stop("La copia no coincide con el original: ", origen)
  }
  invisible(destino)
}

# 1. Tablas originales 14, sin modificar ni recalcular cifras.
tablas14 <- list.files(tab, pattern = "^14_.*[.]csv$", full.names = TRUE)
if (length(tablas14) < 10L) stop("No se localizaron todas las tablas del Paso 14.")
for (archivo in tablas14) copiar(archivo, "01_Tablas_articulo")

# 2. Figuras del índice editorial. Agregar CP3 como evidencia complementaria.
for (nombre in figuras$archivo) copiar(file.path(gra, nombre), "02_Figuras_articulo")
cp3 <- file.path(gra, "14_MFPCA_cargas_ponderadas_CP03.png")
if (file.exists(cp3)) copiar(cp3, "02_Figuras_articulo")

# 3. Borrador científico que efectivamente generó R.
copiar(ruta_borrador, "03_Borrador_Resultados_Discusion")

# 4. Tablas de soporte para revisar puntos del tutor, sin CSV crudos.
soportes <- c(
  "03_candidatos_GCV_RMSE.csv",
  "03_periodicidad_entrenamiento.csv",
  "03_errores_reconstruccion.csv",
  "04_diagnosticos_aplicacion.csv",
  "05_autovalores_varianza_acumulada.csv",
  "05_contraste_ponderaciones_p10.csv",
  "09_etiquetas_diarias_test.csv",
  "09_auditoria_7_eventos.csv",
  "10_sensibilidad_por_horas_ataque_en_dia.csv",
  "12B_ablacion_binarias_agregacion_FM.csv",
  "05_estabilidad_bloques_entrenamiento.csv",
  "08_umbrales_calibrados.csv",
  "08_diagnostico_temporal_referencia.csv",
  "10_metricas_diarias_test.csv",
  "10_resumen_episodios.csv",
  "11_metricas_PCA_test.csv",
  "11A_diagnostico_P_J280_minimo.csv",
  "12_parametros_escenarios.csv",
  "12_comparacion_sensibilidad.csv",
  "13_bootstrap_bloques_diferencias.csv"
)
soportes_disp <- file.path(tab, soportes)
if (any(!file.exists(soportes_disp))) {
  stop("Faltan tablas de soporte para la entrega:\n",
       paste(soportes[!file.exists(soportes_disp)], collapse = "\n"))
}
for (archivo in soportes_disp) copiar(archivo, "04_Tablas_soporte")

# 5. Exportacion DINAMICA de todos los codigos .R del proyecto.
archivos_codigos <- sort(list.files(file.path(raiz,'Scripts'),
   pattern='[.]R$',full.names=TRUE))
if (length(archivos_codigos)<17L)
  stop('Pocos scripts: revise Scripts/ antes de exportar.')
for (archivo in archivos_codigos) copiar(archivo,'05_Codigo_R')
if (file.exists(file.path(raiz,'EJECUTAR_00_A_16.R')))
  copiar(file.path(raiz,'EJECUTAR_00_A_16.R'),'05_Codigo_R')

# 6. Informe metodológico, versión y manifiesto de integridad de cada copia.
nota <- c(
  "BATADAL | PASO 15 | EVIDENCIA PARA EL ARTICULO CIENTIFICO",
  "Unidad estadistica: 1 alarma global por dia; curvas de 24 horas.",
  "Particiones: 255 entrenamiento, 110 calibracion, 174 dataset04, 87 test.",
  "Test: 24 dias positivos / 63 negativos; 7 episodios y 407 horas documentadas.",
  "Resultados de test RETROSPECTIVOS y NO CIEGOS.",
  "Las variantes MFPCA_V10, PCA_SD10 y PCA_2DEC son POST-TEST EXPLORATORIAS.",
  "Los umbrales no se cambiaron tras observar las etiquetas.",
  "No confundir 7/7 episodios detectados con sensibilidad horaria.",
  "Las cargas de MFPCA describen direcciones ponderadas; no causalidad.",
  "La PCA original fue sensible a diferencia de precision decimal de P_J280.",
  "Las estimaciones bootstrap son exploratorias; no prueban superioridad.",
  "Las siete senales constantes se excluyeron del detector primario.",
  "El articulo introductorio y metodologico aprobado debe preservarse.",
  "Ponderacion original SIN truncamiento; P10 es sensibilidad",
  "exploratoria del Paso 12, no un cambio del detector principal.",
  "La carpeta exportada NO contiene los CSV originales ni datos de identificacion.",
  "Usar la matriz de respuesta al tutor como documento separado del articulo."
)
writeLines(nota, file.path(carpeta, "NOTA_CIENTIFICA_Y_LIMITACIONES.txt"), useBytes = TRUE)
writeLines(capture.output(utils::sessionInfo()),
           file.path(carpeta, "SESION_R_REPRODUCIBILIDAD.txt"), useBytes = TRUE)

archivos_contenidos <- list.files(carpeta, recursive = TRUE, full.names = TRUE)
archivos_contenidos <- archivos_contenidos[file.exists(archivos_contenidos) &
                                           !dir.exists(archivos_contenidos)]
relativos <- substring(archivos_contenidos, nchar(carpeta) + 2L)
manifest15 <- data.frame(
  archivo_relativo = gsub("\\\\", "/", relativos),
  bytes = unname(file.info(archivos_contenidos)$size),
  md5 = unname(as.character(tools::md5sum(archivos_contenidos))),
  stringsAsFactors = FALSE
)
utils::write.csv(manifest15, file.path(carpeta, "MANIFIESTO_MD5_PASO_15.csv"),
                 row.names = FALSE, fileEncoding = "UTF-8")

# 7. Comprimir si existe implementación ZIP; si no, la carpeta queda lista.
crear_zip <- function() {
  nombres_rel <- sort(list.files(carpeta, recursive=TRUE, full.names=FALSE,
                          include.dirs=FALSE))
  if (!length(nombres_rel)) stop('La carpeta exportada esta vacia.')
  # Compresion ZIP preservando subcarpetas, no modo cherry-pick.
  temporal <- tempfile('batadal_export_',tmpdir=carpeta_entregas,fileext='.zip')
  if (requireNamespace('zip',quietly=TRUE)) {
    zip::zip(zipfile=temporal,files=nombres_rel,
             root=carpeta,mode='mirror',include_directories=FALSE)
  } else {
    zipbin <- Sys.which('zip')
    if (!nzchar(zipbin)) {
      message('Sin paquete zip: carpeta exportada lista, ZIP pendiente. Instale zip.')
      return(FALSE)
    }
    wd <- getwd();on.exit(setwd(wd),add=TRUE)
    setwd(carpeta)
    utils::zip(zipfile=temporal,files=nombres_rel,flags='-q')
  }
  if (!file.exists(temporal)) stop('No se creo ZIP temporal.')
  registro <- utils::unzip(temporal,list=TRUE)$Name
  registro <- gsub('\\\\','/',registro)
  registro <- sub('^([.]/)+','',registro)
  registro <- registro[!grepl('/$',registro)]
  if (!setequal(nombres_rel,registro) ||
      anyDuplicated(registro) || length(nombres_rel)!=length(registro)) {
    writeLines(c('Faltantes en ZIP:',setdiff(nombres_rel,registro),
         'Extras en ZIP:',setdiff(registro,nombres_rel)),
         file.path(carpeta,'15_diagnostico_zip.txt'))
    stop('La exportacion no conserva rutas: ver 15_diagnostico_zip.txt.')
  }
  td <- tempfile('batadal_validar_');dir.create(td)
  on.exit(unlink(td,recursive=TRUE,force=TRUE),add=TRUE)
  utils::unzip(temporal,exdir=td)
  a <- file.path(carpeta,nombres_rel)
  b <- file.path(td,nombres_rel)
  if (!all(file.exists(b)) ||
      !identical(unname(as.character(tools::md5sum(a))),
                 unname(as.character(tools::md5sum(b)))))
    stop('El ZIP extraido no coincide por MD5 con la carpeta.')
  if (!file.rename(temporal,ruta_zip)) {
    if (!file.copy(temporal,ruta_zip,overwrite=FALSE))
      stop('No se pudo publicar ZIP verificado.')
    unlink(temporal)
  }
  message('ZIP valido: ',length(nombres_rel),' archivos, rutas y MD5 verificados.')
  TRUE
}
zip_ok <- crear_zip()

cat("\n=== BATADAL | PASO 15: ENTREGA PARA REDACCION ===\n")
cat("Manifiesto Paso 14 e integridad: OK\n")
cat("Tablas Paso 14: ", length(tablas14), "\n", sep = "")
cat("Figuras oficiales: ", nrow(figuras), " / 12\n", sep = "")
cat("Codigos R disponibles: ", length(archivos_codigos), " / ",
    length(archivos_codigos), "\n", sep = "")
cat("Archivos copiados (sin manifiesto): ", nrow(manifest15), "\n", sep = "")
cat("Carpeta: ", carpeta, "\n", sep = "")
cat("ZIP disponible: ", zip_ok, "\n", sep = "")
if (zip_ok) cat("ZIP: ", ruta_zip, "\n", sep = "")
cat("PASO 15 FINALIZADO. Sin reentrenamiento ni cambios en resultados.\n")
