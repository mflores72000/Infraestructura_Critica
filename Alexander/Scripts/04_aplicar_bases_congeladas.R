# =============================================================================
# BATADAL | PASO 04 - APLICACION DE BASES FUNCIONALES CONGELADAS
# Version: 2026-11-09
#
# ENTRADAS: Paso 00 (configuracion), Paso 02 (matrices por grupo),
#           Paso 03 (bases seleccionadas SOLO con 255 dias de entrenamiento).
#
# PROTOCOLO: filas = dias; columnas = horas 00:00..23:00; 43 senales.
# NO reentrena, NO cambia bases/lambda, NO utiliza ATT_FLAG, NO calcula alarmas.
# No utiliza calibracion, dataset04 ni test para seleccionar parametros.
#
# SALIDAS: matrices y objetos fdata con bases CONGELADAS para cada grupo,
#          coeficientes de las 28 senales continuas, auditoria y manifiesto.
# PREPARA: Paso 05 (normalizacion/ponderacion y MFPCA global).
# =============================================================================

options(stringsAsFactors = FALSE)

raiz <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
proc <- file.path(raiz, "Datos", "Procesados")
tab <- file.path(raiz, "Resultados", "Tablas")
rep <- file.path(raiz, "Resultados", "Reportes")
graf <- file.path(raiz, "Resultados", "Graficos")
for (d in c(proc, tab, rep, graf)) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}

arch_cfg <- file.path(raiz, "Configuracion", "00_configuracion.rds")
arch_meta <- file.path(proc, "02_metadatos_matrices.rds")
arch_mod <- file.path(proc, "03_modelos_bases_entrenamiento.rds")
arch_ent <- file.path(proc, "02_matrices_entrenamiento.rds")
arch_rep03 <- file.path(proc, "03_matrices_representadas_entrenamiento.rds")
grupos <- c("entrenamiento", "calibracion", "dataset04", "test")
arch_matrices <- setNames(
  file.path(proc, paste0("02_matrices_", grupos, ".rds")), grupos)
requeridos <- c(arch_cfg, arch_meta, arch_mod, arch_rep03, arch_matrices)
if (!all(file.exists(requeridos))) {
  stop("Faltan productos anteriores:\n",
       paste(requeridos[!file.exists(requeridos)], collapse = "\n"),
       "\nCompleta los pasos 00, 02 y 03 antes del Paso 04.")
}
if (!requireNamespace("fda.usc", quietly = TRUE) ||
    !requireNamespace("fda", quietly = TRUE)) {
  stop("Se necesitan las librerias 'fda.usc' y 'fda'.")
}

cfg <- readRDS(arch_cfg)
meta <- readRDS(arch_meta)
obj03 <- readRDS(arch_mod)
ref_recon03 <- readRDS(arch_rep03)

if (!identical(normalizePath(cfg$raiz, winslash = "/", mustWork = TRUE), raiz) ||
    !identical(cfg$datos$horas, 0:23) ||
    cfg$separacion$n_ajuste != 255L ||
    cfg$separacion$n_calibracion != 110L ||
    isTRUE(cfg$separacion$seleccionar_con_test)) {
  stop("Configuracion inconsistente con el protocolo del articulo.")
}
if (!all(c("modelos", "seleccion", "registro") %in% names(obj03))) {
  stop("El archivo de modelos del Paso 03 no tiene sus componentes esperados.")
}
mod <- obj03$modelos
sel <- obj03$seleccion
reg03 <- obj03$registro
variables <- as.character(meta$variables)
if (length(variables) != 43L || anyDuplicated(variables) ||
    "ATT_FLAG" %in% variables ||
    !identical(as.character(sel$variable), variables) ||
    !identical(as.character(reg03$variables), variables) ||
    !identical(as.character(reg03$fechas_entrenamiento),
               as.character(meta$fechas$entrenamiento)) ||
    !identical(names(ref_recon03), variables)) {
  stop("Orden de variables/fechas no coincide entre Pasos 02 y 03.")
}

# Detectar alteraciones desde la seleccion de bases.
comprobar_md5 <- function(archivo, esperado, descripcion) {
  actual <- unname(tools::md5sum(archivo))
  if (!identical(actual, as.character(esperado))) {
    stop("Cambio en ", descripcion, " desde el Paso 03.\n",
         "No reapliques modelos desactualizados; revisa la trazabilidad.")
  }
}
comprobar_md5(arch_cfg, reg03$md5_configuracion, "00_configuracion.rds")
comprobar_md5(arch_meta, reg03$md5_paso02_metadatos,
              "02_metadatos_matrices.rds")
comprobar_md5(arch_ent, reg03$md5_paso02_matrices,
              "02_matrices_entrenamiento.rds")

familias <- as.character(sel$familia)
continuas <- variables[familias %in% c("Bspline", "Fourier")]
binarias <- variables[familias == "Escalonada_0_1"]
constantes <- variables[familias == "Constante_excluida_MFPCA"]
admitidas <- variables[variables %in% c(continuas, binarias)]
if (length(continuas) != 28L || length(binarias) != 8L ||
    length(constantes) != 7L || length(admitidas) != 36L ||
    length(mod) != 28L ||
    !setequal(names(mod), continuas) ||
    anyNA(familias) || !all(variables %in% names(ref_recon03))) {
  stop("Los tipos de senales no coinciden con el resultado validado del Paso 03.")
}

# Verificaciones de entradas SIN leer etiquetas ni archivos CSV originales.
validar_grupo <- function(Mgrupo, nombre) {
  nd <- c(entrenamiento = 255L, calibracion = 110L,
          dataset04 = 174L, test = 87L)[[nombre]]
  fechas <- as.character(meta$fechas[[nombre]])
  if (length(fechas) != nd || anyDuplicated(fechas) ||
      !identical(names(Mgrupo), variables)) {
    stop("Fechas o variables inconsistentes en ", nombre)
  }
  for (v in variables) {
    M <- Mgrupo[[v]]
    if (!is.matrix(M) || !is.numeric(M) ||
        !identical(dim(M), c(as.integer(nd), 24L)) ||
        !identical(rownames(M), fechas) ||
        !identical(colnames(M), sprintf("h%02d", 0:23)) ||
        any(!is.finite(M))) {
      stop("Matriz cruda invalida en ", nombre, ": ", v)
    }
  }
  invisible(TRUE)
}

# Todas las fuentes se mantienen separadas por grupo.
crudos <- lapply(grupos, function(g) {
  x <- readRDS(arch_matrices[[g]])
  validar_grupo(x, g)
  x
})
names(crudos) <- grupos

# Referencia de constantes y escala de error: SOLO 255 dias de entrenamiento.
referencia_constante <- vapply(constantes, function(v) {
  x <- as.vector(crudos$entrenamiento[[v]])
  if (length(unique(x)) != 1L) stop("No es constante en entrenamiento: ", v)
  as.numeric(x[1])
}, numeric(1))

escala_entrenamiento <- vapply(variables, function(v) {
  stats::sd(as.vector(crudos$entrenamiento[[v]]))
}, numeric(1))

# Revisar dimensiones matematicas y finitud de operadores congelados.
for (v in continuas) {
  m <- mod[[v]]
  if (!is.list(m) || !identical(m$familia, familias[match(v, variables)]) ||
      !is.matrix(m$S) || !identical(dim(m$S), c(24L, 24L)) ||
      !is.matrix(m$H) || ncol(m$H) != 24L ||
      nrow(m$H) != m$nbase ||
      any(!is.finite(m$S)) || any(!is.finite(m$H))) {
    stop("Modelo funcional congelado invalido para ", v)
  }
  B <- as.matrix(fda::eval.basis(0:23, m$base))
  if (!identical(dim(B), c(24L, as.integer(m$nbase))) ||
      max(abs(B %*% m$H - m$S)) > 1e-8) {
    stop("Incoherencia entre base, coeficientes y operador S para ", v)
  }
}

# Transformacion determinista: no se reestiman bases, lambda ni suavizadores.
representadas <- list()
coeficientes <- list()
registro_filas <- list()
for (g in grupos) {
  mats <- crudos[[g]]
  repg <- setNames(vector("list", length(variables)), variables)
  coeg <- setNames(vector("list", length(continuas)), continuas)
  diag_g <- vector("list", length(variables))
  names(diag_g) <- variables

  for (v in variables) {
    M <- mats[[v]]
    fam <- familias[match(v, variables)]
    tipo <- as.character(sel$clase[match(v, variables)])

    if (v %in% continuas) {
      m <- mod[[v]]
      # M: n_dias x 24; S: 24 x 24; H: nbase x 24.
      R <- M %*% t(m$S)
      C <- M %*% t(m$H)
      B <- as.matrix(fda::eval.basis(0:23, m$base))
      if (max(abs(C %*% t(B) - R)) > 1e-8) {
        stop("Los coeficientes no reconstruyen la curva: ", g, ", ", v)
      }
      dimnames(R) <- dimnames(M)
      rownames(C) <- rownames(M)
      colnames(C) <- paste0("coef_", seq_len(ncol(C)))
      coeg[[v]] <- C
    } else {
      R <- M  # Binaria: escalonada; constante: sin transformar.
    }

    if (any(!is.finite(R)) || !identical(dim(R), dim(M))) {
      stop("Resultado no finito o con dimensiones alteradas: ", g, ", ", v)
    }
    repg[[v]] <- R
    rmse <- sqrt(mean((M - R)^2))
    esc <- escala_entrenamiento[[v]]
    nrmse <- if (is.finite(esc) && esc > 0) rmse / esc else NA_real_
    n_no_binarios <- if (v %in% binarias) sum(!(M %in% c(0, 1))) else NA_integer_
    n_cambios_constante <- if (v %in% constantes) {
      sum(M != referencia_constante[[v]])
    } else NA_integer_
    diag_g[[v]] <- data.frame(
      grupo = g, variable = v, clase = tipo, familia = fam,
      dias = nrow(M), horas = 24L,
      RMSE_representacion = rmse,
      NRMSE_sobre_sd_entrenamiento = nrmse,
      valores_fuera_0_1 = n_no_binarios,
      celdas_distintas_de_constante_entrenamiento = n_cambios_constante,
      stringsAsFactors = FALSE
    )
  }

  # Validacion crucial: entrenar y aplicar el MISMO operador debe dar
  # exactamente las representaciones almacenadas en el Paso 03.
  if (g == "entrenamiento") {
    for (v in variables) {
      error <- max(abs(repg[[v]] - ref_recon03[[v]]))
      if (!is.finite(error) || error > 1e-8) {
        stop("El Paso 04 no reproduce el Paso 03 para ", v,
             "; error maximo = ", error)
      }
      if (v %in% continuas &&
          max(abs(coeg[[v]] - mod[[v]]$coefs_entrenamiento)) > 1e-8) {
        stop("Coeficientes de entrenamiento no coinciden para ", v)
      }
    }
  }

  # Mantener los nombres y el orden IDENTICOS a los del Paso 02.
  stopifnot(identical(names(repg), variables),
            all(vapply(repg, ncol, integer(1)) == 24L))
  representadas[[g]] <- repg
  coeficientes[[g]] <- coeg
  registro_filas[[g]] <- do.call(rbind, diag_g)
  cat(sprintf("[%s] %d dias | 43 senales | 28 bases fijas | 8 binarias | 7 constantes\n",
              g, nrow(mats[[1]])))
}

control <- do.call(rbind, registro_filas)
rownames(control) <- NULL
if (nrow(control) != 43L * 4L || any(!is.finite(control$RMSE_representacion))) {
  stop("Diagnosticos de aplicacion incompletos o no finitos.")
}

# Comprobar que no se haya elegido una base que cambie entre grupos.
identidades <- data.frame(
  variable = variables, clase_entrenamiento = as.character(sel$clase),
  familia_congelada = familias,
  incluida_en_MFPCA = variables %in% admitidas,
  stringsAsFactors = FALSE
)
stopifnot(sum(identidades$incluida_en_MFPCA) == 36L)

# Todos los fdata conservan filas=dias, columnas=horas, sin transponer.
objetos_fdata <- lapply(representadas, function(grupo) {
  lapply(grupo, function(M) {
    x <- fda.usc::fdata(mdata = M, argvals = 0:23,
                       rangeval = c(0, 23))
    if (!identical(dim(x$data), dim(M))) {
      stop("El objeto fdata altero la orientacion de las curvas.")
    }
    x
  })
})

# Identificar cambios de estado o niveles en holdouts sin crear alarmas.
fuera_binarios <- control[!is.na(control$valores_fuera_0_1) &
                           control$valores_fuera_0_1 > 0, , drop = FALSE]
cambios_constantes <- control[!is.na(control$celdas_distintas_de_constante_entrenamiento) &
                                control$celdas_distintas_de_constante_entrenamiento > 0 &
                                control$grupo != "entrenamiento", , drop = FALSE]
if (nrow(fuera_binarios)) {
  warning("Existen valores distintos de 0/1 en senales consideradas binarias. ",
          "Ver 04_diagnosticos_aplicacion.csv. No se recodificaron.")
}

# Registrar entradas y versiones antes de guardar resultados.
entradas <- c(arch_cfg, arch_meta, arch_mod, arch_rep03,
              unname(arch_matrices))
manifiesto <- list(
  version = "2026-11-09", fecha_ejecucion = as.character(Sys.time()),
  protocolo = "MFPCA global; un dia=una fila; 24 columnas por senal",
  md5_entradas = tools::md5sum(entradas),
  grupos = c(entrenamiento = 255L, calibracion = 110L,
             dataset04 = 174L, test = 87L),
  variables = variables,
  continuas = continuas, binarias = binarias,
  constantes = constantes, senales_MFPCA = admitidas,
  fuente_parametros = "03_modelos_bases_entrenamiento.rds",
  etiquetas_utilizadas = FALSE,
  modelos_reajustados = FALSE,
  umbrales_calculados = FALSE,
  formula = "representada = M %*% t(S_entrenamiento)",
  versiones = c(fda = as.character(utils::packageVersion("fda")),
                fda.usc = as.character(utils::packageVersion("fda.usc")))
)

# Guardar salidas, sin sobrescribir ningun archivo de pasos previos.
for (g in grupos) {
  saveRDS(representadas[[g]],
          file.path(proc, paste0("04_matrices_representadas_", g, ".rds")),
          compress = "xz")
  saveRDS(objetos_fdata[[g]],
          file.path(proc, paste0("04_fdata_representadas_", g, ".rds")),
          compress = "xz")
  saveRDS(coeficientes[[g]],
          file.path(proc, paste0("04_coeficientes_continuas_", g, ".rds")),
          compress = "xz")
}
saveRDS(manifiesto, file.path(proc, "04_manifiesto_representaciones.rds"),
        compress = "xz")
saveRDS(admitidas, file.path(proc, "04_senales_MFPCA.rds"))
utils::write.csv(control, file.path(tab, "04_diagnosticos_aplicacion.csv"),
                 row.names = FALSE)
utils::write.csv(identidades, file.path(tab, "04_senales_para_MFPCA.csv"),
                 row.names = FALSE)

# Grafico solamente de entrenamiento/calibracion: no inspeccion de test aqui.
if ("L_T1" %in% continuas) {
  M <- crudos$calibracion$L_T1
  R <- representadas$calibracion$L_T1
  grDevices::png(file.path(graf, "04_L_T1_calibracion_observada_reconstruida.png"),
                 width = 1150, height = 620, res = 130)
  graphics::plot(0:23, M[1, ], type = "b", pch = 16,
                 xlab = "Hora del dia", ylab = "Nivel del tanque L_T1",
                 main = "Calibracion: bases fijas del entrenamiento")
  graphics::lines(0:23, R[1, ], col = "blue", lwd = 2)
  graphics::legend("topleft", legend = c("Observada", "Representada"),
                   lty = 1, col = c("black", "blue"), bty = "n")
  grDevices::dev.off()
}

reporte <- c(
  "BATADAL | PASO 04: APLICACION CONGELADA DE BASES",
  paste0("Fecha: ", Sys.time()),
  "Todos los metodos y parametros se seleccionaron con 255 dias de entrenamiento.",
  "Calibracion, dataset04 y test recibieron la MISMA transformacion fija.",
  "Cada matriz: filas=dias, 24 columnas=horas; sin transposicion.",
  "28 continuas con B-splines/Fourier; 8 binarias sin suavizado; 7 constantes excluidas.",
  "36 variables elegibles para futura MFPCA global.",
  "RMSE de representacion != estadistico SPE de MFPCA.",
  "NO se eligieron nuevos hiperparametros, no se usaron etiquetas, no hay alarmas.",
  paste0("Filas con valores no binarios (en binarias): ", nrow(fuera_binarios)),
  paste0("Combinaciones grupo-senal con constantes cambiadas fuera de training: ",
         nrow(cambios_constantes)),
  "Tablas: Resultados/Tablas/04_*.csv",
  "Objetos: Datos/Procesados/04_*.rds",
  "SIGUIENTE: Paso 05, pesos y MFPCA utilizando exclusivamente entrenamiento."
)
writeLines(reporte, file.path(rep, "04_informe_aplicacion_bases.txt"),
           useBytes = TRUE)

cat("\n=== BATADAL | PASO 04: APLICACION CONGELADA ===\n")
cat("\n=== CONTROL DE CONTINUIDAD ===\n")
print(data.frame(
  grupo = grupos,
  dias = c(255L, 110L, 174L, 87L),
  horas = 24L, senales = 43L,
  incluidas_en_MFPCA = 36L,
  row.names = NULL
), row.names = FALSE)
cat("\n=== REPRESENTACIONES CONGELADAS ===\n")
print(table(sel$familia))
cat("\n=== DIAGNOSTICO L_T1 POR GRUPO ===\n")
print(control[control$variable == "L_T1",
              c("grupo", "familia", "RMSE_representacion",
                "NRMSE_sobre_sd_entrenamiento")], row.names = FALSE)
cat("\n=== CONTROLES DE TIPOS ===\n")
cat("Valores fuera de 0/1 en binarias (filas grupo-variable): ",
    nrow(fuera_binarios), "\n", sep = "")
cat("Constantes alteradas en grupos posteriores (combinaciones): ",
    nrow(cambios_constantes), "\n", sep = "")
cat("Entrenamiento reproduce EXACTAMENTE las curvas del Paso 03.\n")
cat("PASO 04 FINALIZADO. Siguiente: Paso 05, normalizacion y MFPCA global.\n")
