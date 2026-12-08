# ============================================================================
# BATADAL | PASO 00A - PREPARACION CONTROLADA DE LOS ARCHIVOS ORIGINALES
# Uso: source("Scripts/00A_preparar_archivos.R", encoding = "UTF-8")
# Ejecutar ANTES de repetir 00_configuracion.R y antes del Paso 01.
# Solo ubica/copias CSV; NO lee ni cambia su contenido y NO entrena modelos.
# ============================================================================

options(stringsAsFactors = FALSE)

# Portabilidad: trabajar con la raiz abierta en RStudio, no ruta de otro PC.
raiz <- normalizePath(getwd(), winslash = '/', mustWork = TRUE)
if (!file.exists(file.path(raiz,'Scripts','00_configuracion.R')))
  stop('Abra la carpeta raiz del proyecto, no la carpeta Scripts.')
destino <- file.path(raiz, "Datos", "Originales")
dir.create(destino, recursive = TRUE, showWarnings = FALSE)

esperados <- c("BATADAL_training_dataset03.csv",
               "BATADAL_training_dataset04.csv",
               "BATADAL_test_dataset.csv")

# No sobrescribir archivos existentes ni escoger entre copias diferentes.
instalar_seguro <- function(origen, nombre, procedencia) {
  objetivo <- file.path(destino, nombre)
  if (!file.exists(origen)) stop("Origen no encontrado: ", origen)
  if (file.exists(objetivo)) {
    h_origen <- unname(tools::md5sum(origen))
    h_destino <- unname(tools::md5sum(objetivo))
    if (!identical(h_origen, h_destino)) {
      stop("Hay dos versiones DISTINTAS de ", nombre,
           ". Revisa cuál es la correcta antes de continuar.")
    }
    message("Ya está presente: ", nombre, " (mismo contenido)")
    return(invisible(TRUE))
  }
  if (!isTRUE(file.copy(origen, objetivo, overwrite = FALSE))) {
    stop("No fue posible copiar ", nombre, " desde ", procedencia)
  }
  message("CSV preparado: ", nombre, "  [", procedencia, "]")
  invisible(TRUE)
}

# Ubicar un archivo por su nombre real aunque esté en una subcarpeta.
buscar_directos <- function(nombre) {
  archivos <- list.files(raiz, recursive = TRUE, full.names = TRUE,
                         all.files = FALSE, include.dirs = FALSE)
  archivos[basename(archivos) == nombre & file.exists(archivos)]
}

# Extraer solo los miembros identificados, sin alterar los ZIP del usuario.
extraer_miembro <- function(zip_path, miembro, carpeta_temp) {
  utils::unzip(zip_path, files = miembro, exdir = carpeta_temp,
               overwrite = FALSE)
  ruta <- file.path(carpeta_temp, miembro)
  if (!file.exists(ruta)) {
    stop("No fue posible extraer '" , miembro, "' desde el ZIP: ", zip_path)
  }
  ruta
}

# Buscar CSV dentro de los ZIP locales, incluso dentro del ZIP anidado de test.
buscar_en_archivos_zip <- function(nombre) {
  archivos_zip <- list.files(raiz, recursive = TRUE, full.names = TRUE,
                              pattern = "[.]zip$", ignore.case = TRUE)
  if (!length(archivos_zip)) return(NULL)
  for (archivo_zip in archivos_zip) {
    contenido <- tryCatch(utils::unzip(archivo_zip, list = TRUE),
                          error = function(e) NULL)
    if (is.null(contenido)) next
    entradas <- contenido$Name
    # Caso 1: CSV directamente dentro del ZIP, incluso en subcarpetas.
    entradas_csv <- entradas[basename(entradas) == nombre]
    if (length(entradas_csv) == 1L) {
      td <- tempfile("batadal_unzip_")
      dir.create(td)
      archivo <- extraer_miembro(archivo_zip, entradas_csv, td)
      return(list(ruta = archivo, procedencia = basename(archivo_zip)))
    }
    if (length(entradas_csv) > 1L) {
      stop("Varias copias de ", nombre, " en ", archivo_zip,
           ". Revisa el ZIP para evitar seleccionar una versión incorrecta.")
    }
    # Caso 2: el test viene en un ZIP dentro de '2. Data Sets.zip'.
    if (identical(nombre, "BATADAL_test_dataset.csv")) {
      entradas_internas <- entradas[basename(entradas) == "BATADAL_test_dataset.zip"]
      if (length(entradas_internas) == 1L) {
        td1 <- tempfile("batadal_exterior_")
        dir.create(td1)
        zip_interno <- extraer_miembro(archivo_zip, entradas_internas, td1)
        miembros_int <- utils::unzip(zip_interno, list = TRUE)$Name
        entrada_test <- miembros_int[basename(miembros_int) == nombre]
        if (length(entrada_test) != 1L) {
          stop("El ZIP interno no contiene exactamente un CSV de test.")
        }
        td2 <- tempfile("batadal_interior_")
        dir.create(td2)
        archivo <- extraer_miembro(zip_interno, entrada_test, td2)
        return(list(ruta = archivo,
                    procedencia = paste0(basename(archivo_zip), " > ZIP de test")))
      }
    }
  }
  NULL
}

cat("\n=== BATADAL | PASO 00A: UBICACION DE LOS DATOS ===\n")
cat("Raiz: ", raiz, "\n", sep = "")
for (nombre in esperados) {
  objetivo <- file.path(destino, nombre)
  if (file.exists(objetivo)) {
    cat("[YA EXISTE] ", nombre, "\n", sep = "")
    next
  }
  directos <- buscar_directos(nombre)
  if (length(directos) > 1L) {
    hashes <- unname(tools::md5sum(directos))
    if (length(unique(hashes)) > 1L) {
      stop("Se encontraron archivos distintos llamados ", nombre,
           ". No es seguro escoger automáticamente.\n",
           paste(directos, collapse = "\n"))
    }
    directos <- directos[1]
  }
  if (length(directos) == 1L) {
    instalar_seguro(directos, nombre, "subcarpeta del proyecto")
    next
  }
  comprimido <- buscar_en_archivos_zip(nombre)
  if (!is.null(comprimido)) {
    instalar_seguro(comprimido$ruta, nombre, comprimido$procedencia)
  } else {
    message("FALTA: ", nombre,
            "\nColócalo manualmente en: ", destino)
  }
}

ubicaciones <- file.path(destino, esperados)
inventario_preparado <- data.frame(
  archivo = esperados,
  existe = file.exists(ubicaciones),
  megabytes = ifelse(file.exists(ubicaciones),
                     round(file.info(ubicaciones)$size / 1024^2, 3), NA_real_)
)
print(inventario_preparado, row.names = FALSE)
if (all(inventario_preparado$existe)) {
  cat("\nTRES CSV DISPONIBLES. Reejecuta el Paso 00 y luego el Paso 01.\n")
} else {
  cat("\nATENCION: aun falta al menos un CSV. No ejecutes la auditoria completa.\n")
}
