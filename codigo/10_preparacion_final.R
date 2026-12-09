# ============================================================
# ETAPA 10 - Preparacion final: indice de habilidades sin las tres afines
# ------------------------------------------------------------
# Complementa al script 01 (que se conserva sin tocar). Lee las bases que
# produjo el 01 y agrega dos variables:
#   hab_nsol    conteo de las 10 habilidades que NO son afines a software
#               (se excluyen instalar programas, programar y crear una pagina
#               web: habilidad_09, habilidad_10 y habilidad_13)
#   hab_nsol_g  ese conteo agrupado: 0-6, 7-8, 9 y 10
# Motivo: en la exploracion (script 05, seccion 6c) la asociacion del conteo
# de 13 habilidades con la finalidad de software se concentraba en esas tres.
# Guarda base_personas_final, base_internet_final y base_usuarios_ia_final
# (.rds y .csv) en la misma carpeta, sin tocar las bases originales.
# Archivo a elegir: cualquiera de las tres bases de datos_procesados/
# ============================================================

HAB_ITEMS     <- sprintf("habilidad_%02d", 1:13)   # 1 = lo hace
HAB_SOLAPADAS <- c("habilidad_09", "habilidad_10", "habilidad_13")
CORTES  <- c(-1, 6, 8, 9, 10)
ETIQ    <- c("0-6", "7-8", "9", "10")
MIN_N   <- 50

cat("Selecciona base_internet.rds (o base_personas.rds)\n")
ruta <- file.choose()
carpeta <- dirname(ruta)

agrega_indice <- function(x) {
  faltan <- setdiff(HAB_ITEMS, names(x))
  if (length(faltan)) stop("Faltan columnas de habilidades: ", paste(faltan, collapse = ", "))
  no_solap <- setdiff(HAB_ITEMS, HAB_SOLAPADAS)
  x$hab_nsol <- rowSums(sapply(no_solap, function(h)
    as.numeric(as.character(x[[h]])) == 1))
  x$hab_nsol_g <- cut(x$hab_nsol, CORTES, labels = ETIQ)
  x
}

for (nm in c("base_personas", "base_internet", "base_usuarios_ia")) {
  f <- file.path(carpeta, paste0(nm, ".rds"))
  if (!file.exists(f)) { cat("No encuentro", f, "(se omite)\n"); next }
  x <- agrega_indice(readRDS(f))
  cat("\n", nm, ": ", nrow(x), " filas. Casos por grupo del indice:\n", sep = "")
  print(table(x$hab_nsol_g, useNA = "ifany"))
  if (any(table(x$hab_nsol_g) < MIN_N))
    stop("Algun grupo tiene menos de ", MIN_N, " casos en ", nm, "; cambia CORTES.")
  saveRDS(x, file.path(carpeta, paste0(nm, "_final.rds")))
  write.csv2(x, file.path(carpeta, paste0(nm, "_final.csv")),
             row.names = FALSE, na = "")
  cat("Guardada:", file.path(carpeta, paste0(nm, "_final.rds")), "\n")
}
cat("\nListo. Usa las bases *_final en los scripts 08, 09 y 11.\n")
