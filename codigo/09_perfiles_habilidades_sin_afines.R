# ============================================================
# ETAPA 9 - Perfiles de uso de IA (ACM y LCA) con el indice de
#           habilidades SIN las tres afines a software
# ------------------------------------------------------------
# Es el script 04 sin cambios de metodo; solo cambia la variable de
# habilidades en la parte ilustrativa del ACM y en la caracterizacion de la
# clase: en lugar del conteo de 13 habilidades usa hab_nsol_g (10 habilidades,
# sin instalar programas, programar y crear una pagina web), porque la clase se
# define con las mismas finalidades (incluida software) y el conteo de 13 hace
# circular esa asociacion. El 04 se conserva sin tocar como evidencia.
# Salida: resultados/09_perfiles_habilidades_sin_afines/ y figuras/09_*
# ============================================================
# ============================================================
# ETAPA 4 - Perfiles de uso de IA: ACM y LCA (Objetivo 3)
# ------------------------------------------------------------
# Archivo a adjuntar (salida de la etapa 1; se elige en una
# ventana con file.choose()):
#   - base_internet.rds  (o base_internet.csv)
# Con .csv los factores se leen como texto; el .rds es mas seguro.
# Salida: resultados/04_perfiles/  y  figuras/ (para la presentacion)
# ------------------------------------------------------------
# Que hace:
#   1. Diagnostico de "escalera" entre las 4 finalidades
#   2. ACM ponderado (FactoMineR) con variables ilustrativas
#   3. LCA de 1 a 3 clases con poLCA (SIN pesos) + ajuste
#   4. LCA PONDERADA (EM propio) + estabilidad (pesos, adultos)
#   5. Perfiles del modelo elegido + primera mirada a covariables
#   6. Contraste ACM vs LCA
#   FIGURAS PARA LA PRESENTACION (carpeta figuras/):
#     fig_acm_activas.png  (seccion 2: plano del ACM, solo activas
#                           y los patrones observados)
#     fig_lca_clases.png   (seccion 5: perfiles de la LCA PONDERADA)
# ------------------------------------------------------------
# Notas:
#  - Las figuras de la presentacion salen de los mismos objetos que las
#    tablas (misma corrida): no hay valores escritos a mano.
#  - La inercia ajustada de Greenacre se calcula en la seccion 2.
#  - poLCA no admite pesos de expansion. Por eso la seccion 4
#    repite la LCA con un EM propio que si los usa. Con pesos
#    iguales, el EM debe dar el mismo logLik que poLCA (control).
#  - Con 4 indicadores dicotomicos el maximo identificable es K = 3.
#  - La seccion 3 (poLCA) es la mas lenta: trabaja fila por fila. Si tarda
#    demasiado, baja NREP; la seccion 4 (EM propio) es casi instantanea.
#  - El BIC se reporta con n y con n efectivo (por pesos de Kish).
# ============================================================

# Si falta algun paquete:
# install.packages(c("poLCA", "FactoMineR", "survey", "ggplot2"))
# (poLCA se carga primero a proposito: evita conflictos de nombres)
library(poLCA)
library(FactoMineR)
library(survey)
library(ggplot2)

IND4 <- c("ia_consultas", "ia_academico_laboral",
          "ia_multimedia", "ia_software")

# ---- PARAMETROS ----------------------------------------------
K_ELEGIDO <- 2      # clases a perfilar en las secciones 5 y 6 (2 o 3)
NREP      <- 20     # inicios aleatorios por modelo (subir a 50 si hay tiempo)
SEMILLA   <- 2024
USAR_POLCA <- TRUE  # FALSE = omitir la seccion 3 (poLCA, lenta); las
                    # secciones 5 y 6 usan entonces el EM propio sin pesos

out <- "resultados/09_perfiles_habilidades_sin_afines"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
if (!K_ELEGIDO %in% 2:3) stop("K_ELEGIDO debe ser 2 o 3")

# ---- FUNCIONES AUXILIARES ------------------------------------

# correlacion (phi si x e y son 0/1) con pesos
wcor <- function(x, y, w) {
  mx <- weighted.mean(x, w); my <- weighted.mean(y, w)
  sum(w * (x - mx) * (y - my)) /
    sqrt(sum(w * (x - mx)^2) * sum(w * (y - my)^2))
}

# V de Cramer (con pesos solo sirve como magnitud)
cramer_v <- function(x, y, wt = NULL) {
  ok <- !is.na(x) & !is.na(y)
  if (is.null(wt)) wt <- rep(1, length(x))
  tb <- xtabs(wt[ok] ~ x[ok] + y[ok])
  if (min(dim(tb)) < 2) return(NA_real_)
  chi <- suppressWarnings(chisq.test(tb, correct = FALSE)$statistic)
  as.numeric(sqrt(chi / (sum(tb) * (min(dim(tb)) - 1))))
}

# indice de Rand ajustado entre dos clasificaciones
ari <- function(a, b) {
  tb <- table(a, b); n <- sum(tb)
  c2 <- function(x) x * (x - 1) / 2
  s_ij <- sum(c2(tb)); s_a <- sum(c2(rowSums(tb))); s_b <- sum(c2(colSums(tb)))
  esp <- s_a * s_b / c2(n)
  (s_ij - esp) / (0.5 * (s_a + s_b) - esp)
}

# entropia relativa a partir de probabilidades posteriores (filas = casos)
entropia_rel <- function(post, K, cnt = rep(1, nrow(post))) {
  if (K == 1) return(NA_real_)
  H <- sum(cnt * rowSums(ifelse(post > 0, -post * log(post), 0)))
  1 - H / (sum(cnt) * log(K))
}

# LCA para indicadores binarios sobre la tabla de patrones, con pesos.
# P: matriz de patrones (0/1); cnt: peso (o conteo) de cada patron
lca_em <- function(P, cnt, K, nrep = 50, maxit = 5000, tol = 1e-10,
                   seed = 1) {
  set.seed(seed)
  J <- ncol(P); lls <- numeric(nrep); mejor <- NULL
  for (r in seq_len(nrep)) {
    g <- rgamma(K, 1); pi_k <- g / sum(g)
    theta <- matrix(runif(K * J, 0.1, 0.9), K, J)
    ll_old <- -Inf
    for (it in seq_len(maxit)) {
      lp <- matrix(log(pi_k), nrow(P), K, byrow = TRUE)
      for (k in seq_len(K))
        lp[, k] <- lp[, k] + as.vector(P %*% log(theta[k, ]) +
                                         (1 - P) %*% log(1 - theta[k, ]))
      m    <- apply(lp, 1, max)
      pp   <- exp(lp - m)
      s    <- rowSums(pp)
      post <- pp / s
      ll   <- sum(cnt * (log(s) + m))
      wp   <- post * cnt
      pi_k <- colSums(wp) / sum(wp)
      theta <- (t(wp) %*% P) / colSums(wp)
      theta <- pmin(pmax(theta, 1e-6), 1 - 1e-6)
      if (abs(ll - ll_old) < tol) break
      ll_old <- ll
    }
    lls[r] <- ll
    if (is.null(mejor) || ll > mejor$ll)
      mejor <- list(ll = ll, pi = pi_k, theta = theta, post = post)
  }
  mejor$prop_max <- mean(abs(lls - max(lls)) < 1e-6)
  mejor
}

estad_em <- function(r, cnt, K, n_ref) {
  k <- K * ncol(r$theta) + (K - 1)
  data.frame(clases = K, npar = k, logLik = round(r$ll, 1),
             AIC = round(-2 * r$ll + 2 * k, 1),
             BIC = round(-2 * r$ll + k * log(n_ref), 1),
             entropia = round(entropia_rel(r$post, K, cnt), 3),
             clase_min_pct = round(100 * min(r$pi), 1),
             pct_inicios_optimo = round(100 * r$prop_max))
}

perfil_em <- function(r) {
  K <- length(r$pi); ord <- order(-rowSums(r$theta))
  th <- r$theta[ord, , drop = FALSE]; colnames(th) <- IND4
  data.frame(clase = seq_len(K), tamano_pct = round(100 * r$pi[ord], 1),
             round(th, 2), check.names = FALSE)
}

perfil_polca <- function(m) {
  K <- length(m$P)
  pr <- sapply(m$probs, function(p) p[, 2])      # P(usa) por clase
  if (K == 1) pr <- matrix(pr, nrow = 1)
  colnames(pr) <- IND4
  ord <- order(-rowSums(pr))
  data.frame(clase = seq_len(K), tamano_pct = round(100 * m$P[ord], 1),
             round(pr[ord, , drop = FALSE], 2), check.names = FALSE)
}

orden_polca <- function(m) {
  pr <- sapply(m$probs, function(p) p[, 2])
  order(-rowSums(pr))                 # ord[1] = clase de mayor amplitud
}

preparar_patrones <- function(df, n_ef) {
  pat   <- do.call(paste0, df[IND4])
  n_pat <- tapply(rep(1, nrow(df)), pat, sum)
  w_pat <- tapply(df$factor_expansion, pat, sum)
  P <- t(sapply(strsplit(names(n_pat), ""), as.integer))
  colnames(P) <- IND4
  list(P = P, patrones = names(n_pat), cnt_n = as.numeric(n_pat),
       cnt_w = as.numeric(w_pat) / sum(w_pat) * n_ef)
}

n_efectivo <- function(df) {
  w <- df$factor_expansion
  round(nrow(df) / (nrow(df) * sum(w^2) / sum(w)^2))
}


# ---- ARCHIVO 1 DE 1 ------------------------------------------
# >>> SUBIR AQUI: base_internet.rds  (carpeta datos_procesados/,
#     generada por 01_preparacion_datos.R)
# Se abre una ventana: busca y elige ese archivo (mejor .rds que .csv).
cat("Selecciona base_internet.rds\n")
RUTA_INTERNET <- file.choose()
bi <- if (grepl("\\.rds$", RUTA_INTERNET, ignore.case = TRUE))
  readRDS(RUTA_INTERNET) else
  read.csv2(RUTA_INTERNET, na.strings = c("", "NA"), check.names = FALSE)

# Indice de habilidades sin las tres afines a software (igual que en el script 08)
HAB_ITEMS     <- sprintf("habilidad_%02d", 1:13)
HAB_SOLAPADAS <- c("habilidad_09", "habilidad_10", "habilidad_13")
if (!"hab_nsol_g" %in% names(bi)) {   # si viene de las bases *_final (script 10), se usa tal cual
  faltan_h0 <- setdiff(HAB_ITEMS, names(bi))
  if (length(faltan_h0)) stop("No encuentro estas habilidades en la base: ",
                              paste(faltan_h0, collapse = ", "))
  bi$hab_nsol <- rowSums(sapply(setdiff(HAB_ITEMS, HAB_SOLAPADAS), function(h)
    as.numeric(as.character(bi[[h]])) == 1))
  bi$hab_nsol_g <- cut(bi$hab_nsol, c(-1, 6, 8, 9, 10),
                       labels = c("0-6", "7-8", "9", "10"))
}
print(table(bi$hab_nsol_g[bi$usa_ia == 1], useNA = "ifany"))

bu <- bi[bi$usa_ia == 1, ]
stopifnot(!anyNA(bu[IND4]))
N     <- nrow(bu)
w     <- bu$factor_expansion
N_EFF <- n_efectivo(bu)
X     <- as.matrix(bu[, IND4])
cat("Usuarias de IA:", N, "| n efectivo (Kish):", N_EFF, "\n")


# 1. Diagnostico de escalera ---------------------------------

cat("\n==== 1. DIAGNOSTICO DE ESCALERA ====\n")

phi <- sapply(IND4, function(a) sapply(IND4, function(b)
  wcor(X[, a], X[, b], w)))
dimnames(phi) <- list(IND4, IND4)
cat("\nCorrelacion (phi) ponderada entre finalidades:\n")
print(round(phi, 2))

cond <- sapply(IND4, function(b) sapply(IND4, function(a)
  weighted.mean(X[X[, a] == 1, b], w[X[, a] == 1])))
dimnames(cond) <- list(IND4, IND4)
cat("\n% ponderado que tambien usa la columna, entre quienes usan la fila:\n")
print(round(100 * cond, 1))

# patrones de escalera perfecta (orden: consultas > academico >
# multimedia > software)
escalera <- rbind(c(0, 0, 0, 0), c(1, 0, 0, 0), c(1, 1, 0, 0),
                  c(1, 1, 1, 0), c(1, 1, 1, 1))
err <- apply(X, 1, function(r) min(rowSums(abs(sweep(escalera, 2, r)))))
pat_ind  <- do.call(paste0, bu[IND4])
en_esc   <- pat_ind %in% c("1000", "1100", "1110", "1111")
cat(sprintf("\nUsuarias en un patron de escalera perfecta: %.1f %% (muestra) | %.1f %% (ponderado)\n",
            100 * mean(en_esc), 100 * weighted.mean(en_esc, w)))
cat(sprintf("Coeficiente de reproducibilidad de Guttman: %.3f (ponderado: %.3f)\n",
            1 - sum(err) / (N * 4),
            1 - sum(w * err) / (sum(w) * 4)))
cat("(referencia habitual: >= 0,90 sugiere escala acumulativa)\n")
write.csv2(data.frame(finalidad = IND4, round(phi, 3)),
           file.path(out, "01_phi_finalidades.csv"), row.names = FALSE)


# 2. ACM ponderado -------------------------------------------

cat("\n==== 2. ACM PONDERADO ====\n")

niv <- function(v, nm)
  factor(ifelse(v == 1, paste0(nm, "_Si"), paste0(nm, "_No")),
         levels = c(paste0(nm, "_No"), paste0(nm, "_Si")))

acm_df <- data.frame(
  consultas   = niv(bu$ia_consultas, "consultas"),
  academico   = niv(bu$ia_academico_laboral, "academico"),
  multimedia  = niv(bu$ia_multimedia, "multimedia"),
  software    = niv(bu$ia_software, "software"),
  educ        = factor(paste0("educ_", bu$educ_f)),
  edad        = factor(paste0("edad_", bu$grupo_edad)),
  area        = factor(paste0("area_", bu$area2)),
  habilidades = factor(paste0("hab_", bu$hab_nsol_g)),
  razon       = factor(bu$razon_uso_ia, levels = 1:4,
                       labels = c("razon_ahorrar_tiempo",
                                  "razon_reducir_errores",
                                  "razon_decisiones",
                                  "razon_automatizar"))
)
# columnas 1-4 activas; 5-9 ilustrativas
acm <- MCA(acm_df, ncp = 4, quali.sup = 5:9, row.w = w / mean(w),
           graph = FALSE)

J   <- 4
lam <- acm$eig[, 1]
lam_b <- ifelse(lam > 1 / J, (J / (J - 1) * (lam - 1 / J))^2, 0)
tab_inercia <- data.frame(
  eje = seq_along(lam), autovalor = round(lam, 4),
  inercia_pct = round(100 * lam / sum(lam), 1),
  benzecri_pct = round(100 * lam_b / sum(lam_b), 1))
cat("\nInercia por eje (bruta y corregida por Benzecri):\n")
# Inercia ajustada de Greenacre (denominador = inercia media fuera de la
# diagonal de Burt); Q = 4 variables, Jc = 8 categorias activas
Q  <- J; Jc <- 2 * J
den_g <- Q / (Q - 1) * (sum(lam^2) - (Jc - Q) / Q^2)
tab_inercia$greenacre_pct <- round(100 * lam_b / den_g, 1)
cat("Suma de las inercias ajustadas de Greenacre (ejes con autovalor > 1/Q):",
    sum(tab_inercia$greenacre_pct), "%\n")
print(tab_inercia, row.names = FALSE)
write.csv2(tab_inercia, file.path(out, "02_acm_inercia.csv"),
           row.names = FALSE)

cat("\nCoordenadas (ejes 1 y 2) de las categorias activas:\n")
print(round(acm$var$coord[, 1:2], 2))
cat("\nCoordenadas (ejes 1 y 2) de las categorias ilustrativas:\n")
print(round(acm$quali.sup$coord[, 1:2], 2))

d1 <- acm$ind$coord[, 1]
cat("\nEje 1 medio segun numero de finalidades (ponderado):\n")
print(round(sapply(split(seq_along(d1), bu$numero_usos),
                   function(i) weighted.mean(d1[i], w[i])), 2))
cat("Correlacion ponderada eje 1 - numero de finalidades:",
    round(wcor(d1, bu$numero_usos, w), 3),
    "(el signo del eje es arbitrario; importa el valor absoluto)\n")

co_act <- data.frame(cat = rownames(acm$var$coord),
                     acm$var$coord[, 1:2], tipo = "Activa",
                     row.names = NULL)
co_sup <- data.frame(cat = rownames(acm$quali.sup$coord),
                     acm$quali.sup$coord[, 1:2], tipo = "Ilustrativa",
                     row.names = NULL)
names(co_act)[2:3] <- c("d1", "d2")
names(co_sup)[2:3] <- c("d1", "d2")
g_acm <- ggplot(rbind(co_act, co_sup), aes(d1, d2, colour = tipo,
                                           label = cat)) +
  geom_hline(yintercept = 0, colour = "grey80") +
  geom_vline(xintercept = 0, colour = "grey80") +
  geom_point() + geom_text(vjust = -0.7, size = 3, show.legend = FALSE) +
  labs(x = sprintf("Eje 1 (%.1f %%)", acm$eig[1, 2]),
       y = sprintf("Eje 2 (%.1f %%)", acm$eig[2, 2]),
       colour = NULL, title = "ACM ponderado: finalidades de uso de IA",
       subtitle = "Categorias activas e ilustrativas") +
  theme_minimal()
ggsave(file.path(out, "g1_acm.png"), g_acm, width = 8, height = 6,
       dpi = 150)

# --- Figura para la presentacion: solo activas + patrones ---
dir.create("figuras", showWarnings = FALSE)
sg  <- if (wcor(d1, bu$numero_usos, w) < 0) -1 else 1  # eje 1 crece con usos
cat_c <- data.frame(etiqueta = rownames(acm$var$coord),
                    d1 = sg * acm$var$coord[, 1],
                    d2 = acm$var$coord[, 2], row.names = NULL)
uno   <- !duplicated(pat_ind)
pat_c <- data.frame(etiqueta = pat_ind[uno],
                    d1 = sg * acm$ind$coord[uno, 1],
                    d2 = acm$ind$coord[uno, 2], row.names = NULL)
pat_c$pct <- 100 * as.numeric(tapply(w, pat_ind, sum)[pat_c$etiqueta]) / sum(w)
rotulo <- if (requireNamespace("ggrepel", quietly = TRUE)) {
  function(d, ...) ggrepel::geom_text_repel(data = d, aes(d1, d2, label = etiqueta),
                                            max.overlaps = Inf, ...)
} else {
  function(d, ...) geom_text(data = d, aes(d1, d2, label = etiqueta), vjust = -0.9, ...)
}
g_acm2 <- ggplot() +
  geom_hline(yintercept = 0, colour = "grey85") +
  geom_vline(xintercept = 0, colour = "grey85") +
  geom_point(data = pat_c, aes(d1, d2, size = pct),
             colour = "#c2570c", alpha = 0.55) +
  rotulo(pat_c, size = 3.2, colour = "#9a3f00") +
  geom_point(data = cat_c, aes(d1, d2), colour = "#0f766e", size = 3,
             shape = 17) +
  rotulo(cat_c, size = 3.8, colour = "#0f766e", fontface = "bold") +
  scale_size_area(max_size = 12, name = "% de usuarias\n(patrones)") +
  labs(x = sprintf("Eje 1 (%.1f %% de la inercia bruta)", acm$eig[1, 2]),
       y = sprintf("Eje 2 (%.1f %%)", acm$eig[2, 2]),
       caption = "Triángulos: categorías activas. Círculos: patrones (consultas-académico-multimedia-software).") +
  theme_minimal(base_size = 12)
ggsave("figuras/09_fig_acm_activas.png", g_acm2, width = 8, height = 5.5,
       dpi = 200, bg = "transparent")


# 3. LCA con poLCA (sin pesos) ------------------------------

cat("\n==== 3. LCA CON poLCA (SIN PESOS), 1 A 3 CLASES ====\n")

if (USAR_POLCA) {

dat_lca <- data.frame(lapply(bu[IND4], function(x) as.integer(x) + 1L))
f <- cbind(ia_consultas, ia_academico_laboral,
           ia_multimedia, ia_software) ~ 1

set.seed(SEMILLA)
mod <- vector("list", 3)
for (k in 1:3) {
  mod[[k]] <- poLCA(f, dat_lca, nclass = k,
                    nrep = if (k == 1) 1 else NREP,
                    maxiter = 2000, tol = 1e-8,
                    calc.se = FALSE,   # no usamos los errores estandar
                    verbose = FALSE, graphs = FALSE)
}
npar <- function(k) k * 4 + (k - 1)

tab_ajuste <- data.frame(
  clases   = 1:3,
  npar     = npar(1:3),
  logLik   = sapply(mod, function(m) round(m$llik, 1)),
  AIC      = sapply(mod, function(m) round(m$aic, 1)),
  BIC_n    = sapply(mod, function(m) round(m$bic, 1)),
  BIC_neff = sapply(1:3, function(i)
    round(-2 * mod[[i]]$llik + npar(i) * log(N_EFF), 1)),
  gl       = sapply(mod, function(m) m$resid.df),
  G2       = sapply(mod, function(m) round(m$Gsq, 1)),
  entropia = sapply(1:3, function(i)
    round(entropia_rel(mod[[i]]$posterior, i), 3)),
  clase_min_pct = sapply(mod, function(m) round(100 * min(m$P), 1))
)
cat("\nAjuste (poLCA, sin pesos):\n")
print(tab_ajuste, row.names = FALSE)
write.csv2(tab_ajuste, file.path(out, "03_ajuste_polca.csv"),
           row.names = FALSE)

for (k in 2:3) {
  cat("\nPerfil del modelo de", k, "clases (poLCA; clase 1 = mayor amplitud):\n")
  print(perfil_polca(mod[[k]]), row.names = FALSE)
}

} else {
  cat("\n(Seccion omitida: USAR_POLCA = FALSE. El ajuste sin pesos esta en la seccion 4.)\n")
}


# 4. LCA ponderada (EM propio) y estabilidad -----------------

cat("\n==== 4. LCA PONDERADA Y ESTABILIDAD ====\n")

pt <- preparar_patrones(bu, N_EFF)

em_n <- lapply(1:3, function(k) lca_em(pt$P, pt$cnt_n, k, NREP, seed = SEMILLA))
em_w <- lapply(1:3, function(k) lca_em(pt$P, pt$cnt_w, k, NREP, seed = SEMILLA))

if (USAR_POLCA) {
  cat("\nControl: logLik del EM sin pesos vs poLCA (deben coincidir):\n")
  print(data.frame(clases = 1:3,
                   EM_sin_pesos = sapply(em_n, function(r) round(r$ll, 1)),
                   poLCA = tab_ajuste$logLik), row.names = FALSE)
}

tab_em <- rbind(
  cbind(modelo = "Sin pesos (n)",
        do.call(rbind, lapply(1:3, function(k)
          estad_em(em_n[[k]], pt$cnt_n, k, N)))),
  cbind(modelo = "Con pesos (n efectivo)",
        do.call(rbind, lapply(1:3, function(k)
          estad_em(em_w[[k]], pt$cnt_w, k, N_EFF)))))
cat("\nAjuste del EM propio (BIC con n o n efectivo segun el modelo):\n")
print(tab_em, row.names = FALSE)
write.csv2(tab_em, file.path(out, "04_ajuste_em.csv"), row.names = FALSE)

for (k in 2:3) {
  cat("\nPerfil CON pesos,", k, "clases:\n")
  print(perfil_em(em_w[[k]]), row.names = FALSE)
}

# estabilidad: solo personas de 18 o mas anios (como en el Objetivo 3)
ad  <- bu[bu$edad >= 18, ]
n_ad <- n_efectivo(ad)
pt_ad <- preparar_patrones(ad, n_ad)
em_ad_w <- lapply(1:3, function(k)
  lca_em(pt_ad$P, pt_ad$cnt_w, k, NREP, seed = SEMILLA))
cat("\nPersonas de 18 o mas anios:", nrow(ad), "| n efectivo:", n_ad, "\n")
tab_ad <- do.call(rbind, lapply(1:3, function(k)
  estad_em(em_ad_w[[k]], pt_ad$cnt_w, k, n_ad)))
cat("Ajuste (con pesos, solo 18+):\n")
print(tab_ad, row.names = FALSE)
cat("\nPerfil CON pesos, solo 18+,", K_ELEGIDO, "clases:\n")
print(perfil_em(em_ad_w[[K_ELEGIDO]]), row.names = FALSE)
write.csv2(tab_ad, file.path(out, "05_ajuste_18mas.csv"), row.names = FALSE)


# 5. Perfiles del modelo elegido -----------------------------

cat("\n==== 5. PERFILES DEL MODELO DE", K_ELEGIDO, "CLASES ====\n")

if (USAR_POLCA) {
  m_el <- mod[[K_ELEGIDO]]
  stopifnot(nrow(m_el$posterior) == nrow(bu))
  post_ind <- m_el$posterior
  ord <- orden_polca(m_el)
  pf  <- perfil_polca(m_el)
  etiqueta_modelo <- "poLCA, sin pesos"
} else {
  r_el <- em_n[[K_ELEGIDO]]
  post_ind <- r_el$post[match(pat_ind, pt$patrones), , drop = FALSE]
  ord <- order(-rowSums(r_el$theta))
  pf  <- perfil_em(r_el)
  etiqueta_modelo <- "EM propio, sin pesos"
}
cat("Modelo usado para asignar clases:", etiqueta_modelo, "\n")
clase  <- match(max.col(post_ind, ties.method = "first"), ord)  # 1 = mayor amplitud
pp_max <- apply(post_ind, 1, max)

cat("\nProbabilidad posterior media de la clase asignada (AvePP; >= 0,70 aceptable):\n")
print(round(tapply(pp_max, clase, mean), 3))
cat("\nClasificacion (% de casos con probabilidad posterior >= 0,80):",
    round(100 * mean(pp_max >= 0.80), 1), "%\n")

# clase y variable de contraste en la base completa
bi$clase_lca <- NA_integer_
bi$clase_lca[bi$usa_ia == 1] <- clase
bi$amplia    <- as.integer(bi$clase_lca == 1)
bu$clase     <- clase

cat("Coincidencia clase 1 vs >= 3 usos (muestra):",
    round(100 * mean((bu$clase == 1) == (bu$numero_usos >= 3)), 1), "%\n")
cat("Coincidencia ponderada:",
    round(100 * weighted.mean((bu$clase == 1) == (bu$numero_usos >= 3), w), 1), "%\n")

options(survey.lonely.psu = "adjust")
dis   <- svydesign(ids = ~psu_aprox, strata = ~estrato_aprox,
                   weights = ~factor_expansion, data = bi, nest = TRUE)
dis_u <- subset(dis, usa_ia == 1)

tam <- svymean(~factor(clase_lca), dis_u)
ic  <- confint(tam)
tab_tam <- data.frame(clase = seq_len(K_ELEGIDO),
                      pct_pond = round(100 * coef(tam), 1),
                      ic_inf = round(100 * ic[, 1], 1),
                      ic_sup = round(100 * ic[, 2], 1))
cat("\nTamano de cada clase (ponderado, IC con diseno aproximado;",
    "no incluye incertidumbre de la asignacion):\n")
print(tab_tam, row.names = FALSE)

nu <- svyby(~numero_usos, ~clase_lca, dis_u, svymean, vartype = "ci")
cat("\nNumero medio de finalidades por clase:\n")
print(data.frame(clase = nu$clase_lca, media = round(nu$numero_usos, 2),
                 ic_inf = round(nu$ci_l, 2), ic_sup = round(nu$ci_u, 2)),
      row.names = FALSE)

cat("\nRazon principal de uso por clase (% columna ponderado):\n")
print(round(100 * prop.table(xtabs(w ~ razon_uso_ia + clase, data = bu), 2), 1))

# supuesto de independencia local: correlacion dentro de cada clase
# (ponderando por la probabilidad posterior); cerca de 0 = se cumple
pares <- combn(IND4, 2, simplify = FALSE)
indep_local <- do.call(rbind, lapply(seq_len(K_ELEGIDO), function(k) {
  wk <- post_ind[, ord[k]]
  data.frame(clase = k,
             par = sapply(pares, function(p) paste(sub("ia_", "", p),
                                                   collapse = " - ")),
             phi_intra = sapply(pares, function(p)
               suppressWarnings(round(wcor(X[, p[1]], X[, p[2]], wk), 3))))
}))
cat("\nIndependencia local: phi dentro de cada clase (|phi| > 0,10 = alerta):\n")
print(indep_local, row.names = FALSE)
write.csv2(indep_local, file.path(out, "06_independencia_local.csv"),
           row.names = FALSE)

# primera mirada a las covariables (segunda etapa, aun sin correccion)
vars_cov <- c("grupo_edad", "educ_f", "area2", "sexo_f", "hab_nsol_g",
              "act_f", "ingreso_f", "portatil_f", "horas_cat")
pc <- do.call(rbind, lapply(vars_cov, function(v) {
  r <- svyby(~amplia, as.formula(paste0("~", v)), dis_u, svymean,
             vartype = "ci", na.rm = TRUE)
  data.frame(variable = v, categoria = as.character(r[[1]]),
             pct_clase1 = round(100 * r$amplia, 1),
             ic_inf = round(100 * r$ci_l, 1),
             ic_sup = round(100 * r$ci_u, 1))
}))
cat("\n% de usuarias en la clase 1 (mayor amplitud) segun caracteristica:\n")
print(pc, row.names = FALSE)
write.csv2(pc, file.path(out, "07_clase1_por_caracteristica.csv"),
           row.names = FALSE)

wn <- w / mean(w)
vc <- data.frame(variable = vars_cov,
                 V_cramer = sapply(vars_cov, function(v)
                   round(cramer_v(bu[[v]], bu$clase, wn), 3)),
                 row.names = NULL)
vc <- vc[order(-vc$V_cramer), ]
cat("\nAsociacion (V de Cramer) de cada caracteristica con la clase:\n")
print(vc, row.names = FALSE)
write.csv2(vc, file.path(out, "08_cramer_clase.csv"), row.names = FALSE)

# pf (perfil del modelo elegido) ya se calculo arriba
pf_long <- data.frame(
  clase = factor(rep(pf$clase, times = 4)),
  finalidad = rep(sub("ia_", "", IND4), each = nrow(pf)),
  prob = as.vector(as.matrix(pf[, IND4])))
g_perf <- ggplot(pf_long, aes(finalidad, prob, fill = clase)) +
  geom_col(position = "dodge") +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = NULL, y = "Probabilidad de usar la finalidad",
       fill = "Clase", title = paste0("Perfiles de uso de IA (LCA: ", etiqueta_modelo, ")")) +
  theme_minimal()
ggsave(file.path(out, "g2_perfiles_lca.png"), g_perf, width = 7,
       height = 4.5, dpi = 150)

# --- Figura para la presentacion: perfiles de la LCA PONDERADA ---
r_w   <- em_w[[K_ELEGIDO]]
ord_w2 <- order(-rowSums(r_w$theta))      # 1 = clase de mayor amplitud
th_w  <- r_w$theta[ord_w2, , drop = FALSE]
pi_w  <- r_w$pi[ord_w2]
nom_cl <- if (K_ELEGIDO == 2) c("Amplio", "Básico") else
  paste("Clase", seq_len(K_ELEGIDO))
etq_cl <- paste0(nom_cl, " (", format(round(100 * pi_w, 1), decimal.mark = ","),
                 " %)")
ETIQ <- c("Consultas", "Académico\no laboral", "Multimedia", "Software")
coma <- function(x) format(round(x, 2), nsmall = 2, decimal.mark = ",")
d_cl <- data.frame(
  clase = factor(rep(etq_cl, times = 4), levels = etq_cl),
  finalidad = factor(rep(ETIQ, each = K_ELEGIDO), levels = ETIQ),
  prob = as.vector(th_w))
cat("\nProbabilidades de la figura (LCA ponderada, deben coincidir con la",
    "tabla de la seccion 4):\n")
print(data.frame(clase = etq_cl, round(th_w, 2), row.names = NULL))
g_cl <- ggplot(d_cl, aes(finalidad, prob, fill = clase)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = coma(prob)),
            position = position_dodge(width = 0.8), vjust = -0.4, size = 4) +
  scale_fill_manual(values = c("#0f766e", "#c2570c", "#6b7280")[seq_len(K_ELEGIDO)],
                    name = NULL) +
  scale_y_continuous(limits = c(0, 1.1), breaks = seq(0, 1, 0.2),
                     labels = function(x) format(x, decimal.mark = ",")) +
  labs(x = NULL, y = "Probabilidad de usar la finalidad") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top", panel.grid.major.x = element_blank())
dir.create("figuras", showWarnings = FALSE)
ggsave("figuras/09_fig_lca_clases.png", g_cl, width = 7.2, height = 4.2,
       dpi = 200, bg = "transparent")


# 6. Contraste ACM vs LCA ------------------------------------

cat("\n==== 6. CONTRASTE ACM vs LCA ====\n")

# eje 1 del ACM segun clase
cat("\nEje 1 del ACM medio por clase LCA (ponderado):\n")
print(round(sapply(split(seq_along(d1), clase),
                   function(i) weighted.mean(d1[i], w[i])), 2))
cat("Correlacion ponderada eje 1 - clase:", round(wcor(d1, clase, w), 3), "\n")

# agrupamiento jerarquico (Ward) sobre los ejes del ACM, por patron
crd <- as.data.frame(acm$ind$coord[, 1:4]); names(crd) <- paste0("d", 1:4)
agg <- aggregate(crd, list(patron = pat_ind), mean)
agg$n <- as.numeric(table(pat_ind)[agg$patron])
# solo el eje 1: el eje 2 aisla a quienes no consultan y distorsiona el contraste
hc <- hclust(dist(agg[, "d1", drop = FALSE]), method = "ward.D2",
             members = agg$n)

res_ct <- NULL
for (k in 2:3) {
  cl_k <- cutree(hc, k)[match(pat_ind, agg$patron)]
  res_ct <- rbind(res_ct, data.frame(
    k_agrupamiento = k, clases_LCA = K_ELEGIDO,
    Rand_ajustado = round(ari(clase, cl_k), 3)))
  if (k == K_ELEGIDO) {
    cat("\nClase LCA (filas) vs agrupamiento sobre el ACM (columnas),",
        "% fila ponderado:\n")
    print(round(100 * prop.table(xtabs(w ~ clase + cl_k), 1), 1))
  }
}
cat("\nConcordancia entre LCA y agrupamiento sobre el ACM:\n")
cat("(Rand ajustado: 1 = identicos; 0 = como el azar)\n")
print(res_ct, row.names = FALSE)
write.csv2(res_ct, file.path(out, "09_contraste_acm_lca.csv"),
           row.names = FALSE)

# LCA ponderada vs sin ponderar: misma persona, misma clase?
post_w <- em_w[[K_ELEGIDO]]$post
ord_w  <- order(-rowSums(em_w[[K_ELEGIDO]]$theta))
cl_w_pat <- match(max.col(post_w), ord_w)
cl_w <- cl_w_pat[match(pat_ind, pt$patrones)]
cat("\nConcordancia LCA sin pesos (EM sin pesos) vs LCA ponderada (Rand ajustado):",
    round(ari(clase, cl_w), 3), "\n")
cat("% de usuarias clasificadas en la misma clase:",
    round(100 * mean(clase == cl_w), 1), "%\n")

cat("\nResultados en:", normalizePath(out), "\n")
cat("Figuras para la presentacion en:", normalizePath("figuras"), "\n")
