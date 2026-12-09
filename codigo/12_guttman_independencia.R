# ============================================================
# ETAPA 12 - Guttman frente a independencia (hipotesis H1, parte a)
# ------------------------------------------------------------
# El coeficiente de reproducibilidad de Guttman observado (0,958; script 04/09)
# es facil de alcanzar cuando una finalidad la usa casi toda la poblacion
# (90 % consulta). Este script lo compara con el que resultaria si las cuatro
# finalidades fueran independientes con exactamente las mismas proporciones de
# uso: cada columna se permuta por separado entre las personas (lo que
# conserva las proporciones y rompe la dependencia) y se recalcula el
# coeficiente. Se informa el valor observado, la distribucion nula, el valor p
# de permutacion y la reduccion proporcional del error frente a la
# independencia. Es el mismo coeficiente que calculan los scripts 04 y 09.
# Archivo a elegir: base_usuarios_ia_final.rds (script 10; sirve tambien
# base_usuarios_ia.rds) o base_internet_final.rds.
# Salida: resultados/12_guttman_independencia/
# ============================================================

IND4 <- c("ia_consultas", "ia_academico_laboral",
          "ia_multimedia", "ia_software")     # orden de la escalera
B      <- 2000
SEMILLA <- 2024
out <- "resultados/12_guttman_independencia"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

cat("Selecciona base_usuarios_ia_final.rds\n")
ruta <- file.choose()
x <- if (grepl("\\.rds$", ruta, ignore.case = TRUE)) readRDS(ruta) else
  read.csv2(ruta, na.strings = c("", "NA"), check.names = FALSE)
if ("usa_ia" %in% names(x)) x <- x[x$usa_ia == 1, ]
stopifnot(!anyNA(x[IND4]))

X <- sapply(IND4, function(v) as.numeric(as.character(x[[v]])))
w <- x$factor_expansion
N <- nrow(X)
cat("Personas usuarias de IA:", N, "\n")
cat("Proporciones de uso (sin pesos):", round(colMeans(X), 3), "\n")

escalera <- rbind(c(0, 0, 0, 0), c(1, 0, 0, 0), c(1, 1, 0, 0),
                  c(1, 1, 1, 0), c(1, 1, 1, 1))

# error de cada persona = distancia al patron de escalera mas cercano
errores <- function(M) {
  d <- sapply(seq_len(nrow(escalera)), function(k)
    rowSums(abs(sweep(M, 2, escalera[k, ]))))
  apply(d, 1, min)
}
cr   <- function(M, peso) 1 - sum(peso * errores(M)) / (sum(peso) * ncol(M))

obs_n <- cr(X, rep(1, N))
obs_w <- cr(X, w)
cat(sprintf("\nCoeficiente observado: %.3f (sin pesos) | %.3f (ponderado)\n",
            obs_n, obs_w))

set.seed(SEMILLA)
nulo_n <- nulo_w <- numeric(B)
for (b in seq_len(B)) {
  Xp <- X
  for (j in seq_len(ncol(X))) Xp[, j] <- X[sample.int(N), j]
  nulo_n[b] <- cr(Xp, rep(1, N))
  nulo_w[b] <- cr(Xp, w)           # los pesos se quedan con cada fila
}

resumen <- function(nombre, obs, nulo) {
  data.frame(version = nombre, observado = round(obs, 3),
             nulo_media = round(mean(nulo), 3),
             nulo_p2.5 = round(quantile(nulo, 0.025), 3),
             nulo_p97.5 = round(quantile(nulo, 0.975), 3),
             p_permutacion = (sum(nulo >= obs) + 1) / (B + 1),
             reduccion_error = round(1 - (1 - obs) / (1 - mean(nulo)), 3),
             row.names = NULL)
}
tab <- rbind(resumen("Sin pesos", obs_n, nulo_n),
             resumen("Ponderado (pesos fijos por fila)", obs_w, nulo_w))
cat("\nComparacion con independencia (", B, " permutaciones):\n", sep = "")
print(tab, row.names = FALSE)
cat("\nLectura: 'reduccion_error' es la fraccion del error de escalera que se",
    "elimina respecto a lo esperable con finalidades independientes; 0 = nada,",
    "1 = escalera perfecta. Un coeficiente nulo alto indica que la referencia",
    "de 0,90 se alcanza solo por las proporciones de uso.\n")
write.csv2(tab, file.path(out, "01_guttman_vs_independencia.csv"),
           row.names = FALSE)
cat("\nResultados en:", normalizePath(out), "\n")
