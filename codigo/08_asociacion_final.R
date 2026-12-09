# =============================================================================
#  SCRIPT 08 - ASOCIACION (ESPECIFICACION FINAL): amplitud de uso de IA (1 a 4)
# =============================================================================
#  Modelos de asociacion entre la amplitud de uso de IA y las covariables
#  sociodemograficas, de acceso y de habilidades (usuarias de IA).
#   0.  Preparacion, casos completos y categorias de referencia
#   1.  Logit ordinal con diseno muestral (resumen) y Wald por covariable
#   2.  Revision informal del supuesto de odds proporcionales
#   3.  Colinealidad (GVIF y V de Cramer)
#   4.  Un logit por finalidad y figura de razones de odds
#   5.  Regresion del eje 1 del ACM
#   5b. Probabilidades predichas (estandarizadas y perfiles ilustrativos)
#   5c. Diagnosticos: casos por coeficiente, calibracion, interacciones,
#       observaciones influyentes
#   6.  Sensibilidad: pesos recortados y solo 18 o mas anios
#   6b. Internet en el hogar: OR crudo y ajustado por bloques
#   6c. Circularidad habilidades - finalidades
#   6d. Modelos por bloques (sensibilidad a covariables posiblemente endogenas)
#   6e. Modelo sin pesos frente al ponderado
#
#  ESTADO: especificacion final. Es el script 05 con dos cambios: indice de
#  habilidades SIN las tres afines a software (hab_nsol_g: 0-6 / 7-8 / 9 / 10)
#  y edad de referencia 25-34. El 05 se conserva sin tocar (especificacion
#  inicial, Anexo D). Las salidas van a resultados/08_asociacion_final/ y las
#  figuras llevan el prefijo 08_.
# =============================================================================

# install.packages(c("survey", "ggplot2", "FactoMineR", "car", "MASS"))
library(survey)
library(ggplot2)
options(survey.lonely.psu = "adjust")

# ---- PARAMETROS ----------------------------------------------
# Tenencia de dispositivos en el hogar: portatil_f, pc_f (computador de
# escritorio) y tableta_f. El departamento NO entra al modelo: se analiza solo
# de forma descriptiva (script 02). Actividad principal y frecuencia de uso
# quedan fuera por redundancia con edad (5-11) y horas de uso (no diario).
# Territorio: area2 (cabecera / centros poblados y rural disperso) y region_f
# (agrupacion del DANE en la GEIH; referencia = Bogota D.C.).
COVARIABLES <- c("grupo_edad", "sexo_f", "educ_f", "area2", "region_f",
                 "ingreso_f", "portatil_f", "pc_f", "tableta_f",
                 "internet_hogar_f", "horas_cat", "hab_nsol_g")
REF_REGION <- "Bogot"   # se busca por el inicio del nombre: Bogota D.C.
# Categoria de referencia de la edad. Cambiarla NO cambia el modelo (mismo ajuste,
# mismas pruebas conjuntas, mismas probabilidades); solo cambia con quien se
# comparan las razones de odds. "5-11" es el valor original; "25-34" es el grupo
# mas numeroso de adultos (3.566 usuarias frente a 446 de 5-11 anios). Si lo cambias, hay que actualizar las tablas y figuras
# del anteproyecto y de la presentacion que muestran razones de odds de edad.
REF_EDAD <- "25-34"
IND4 <- c("ia_consultas", "ia_academico_laboral",
          "ia_multimedia", "ia_software")
MIN_CELDA <- 20         # minimo de casos por combinacion en interacciones

# Circularidad (opcional). Llenar con los nombres de las columnas de las
# 13 habilidades individuales (0/1) y con las que se solapan con alguna
# finalidad de uso de IA. Si se deja en NULL, la seccion 6c se omite.
HAB_ITEMS     <- sprintf("habilidad_%02d", 1:13)   # codificadas 1 = lo hace
# Habilidades que describen casi lo mismo que la finalidad "software":
# 09 = buscar, descargar, instalar o configurar programas o aplicaciones;
# 10 = usar un lenguaje de programacion; 13 = crear una pagina web.
HAB_SOLAPADAS <- c("habilidad_09", "habilidad_10", "habilidad_13")

out <- "resultados/08_asociacion_final"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# ---- ARCHIVO 1 DE 1 ------------------------------------------
cat("Selecciona base_internet.rds\n")
RUTA_INTERNET <- file.choose()
bi <- if (grepl("\\.rds$", RUTA_INTERNET, ignore.case = TRUE))
  readRDS(RUTA_INTERNET) else
    read.csv2(RUTA_INTERNET, na.strings = c("", "NA"), check.names = FALSE)

# region: debe venir de la base creada con la version actual del script 01
if (!"region_f" %in% names(bi))
  stop("La base elegida no tiene la columna region_f. Elige el ",
       "base_internet.rds que genero el script 01 mas reciente ",
       "(carpeta datos_procesados/).")
bi$region_f <- factor(bi$region_f)
# la referencia se busca por el inicio del nombre ("Bogot"), para no depender
# de caracteres invisibles (p. ej. espacios no separables al copiar y pegar)
ref_real <- grep(paste0("^", REF_REGION), levels(bi$region_f), value = TRUE)
if (length(ref_real) != 1)
  stop("No encuentro (o hay mas de una) la referencia que empieza por '",
       REF_REGION, "' en region_f. Niveles disponibles: ",
       paste(levels(bi$region_f), collapse = " | "))
# categoria de referencia de la region (los OR se leen frente a Bogota D.C.)
bi$region_f <- relevel(bi$region_f, ref = ref_real)

# Indice de habilidades SIN las tres afines a la finalidad de software
# (instalar programas, programar, crear una pagina web). Las 13 habilidades
# dieron una asociacion con software que se concentra en esas tres (seccion 6c),
# asi que el modelo usa el conteo de las 10 restantes (0 a 10), agrupado como
# el original: pocas, intermedias, casi todas y todas.
if (!"hab_nsol_g" %in% names(bi)) {   # si viene de las bases *_final (script 10), se usa tal cual
  faltan_h0 <- setdiff(HAB_ITEMS, names(bi))
  if (length(faltan_h0)) stop("No encuentro estas habilidades en la base: ",
                              paste(faltan_h0, collapse = ", "))
  HAB_NSOL <- setdiff(HAB_ITEMS, HAB_SOLAPADAS)
  bi$hab_nsol <- rowSums(sapply(HAB_NSOL, function(h)
    as.numeric(as.character(bi[[h]])) == 1))
  bi$hab_nsol_g <- cut(bi$hab_nsol, c(-1, 6, 8, 9, 10),
                       labels = c("0-6", "7-8", "9", "10"))
  cat("\nIndice de habilidades sin las afines (", paste(HAB_SOLAPADAS, collapse = ", "),
      "): casos por grupo (usuarias de IA, sin pesos)\n", sep = "")
}
print(table(bi$hab_nsol_g[bi$usa_ia == 1], useNA = "ifany"))
if (any(table(bi$hab_nsol_g[bi$usa_ia == 1]) < 50))
  stop("Algun grupo del indice de habilidades tiene menos de 50 casos; cambia los cortes.")

# ---- FUNCIONES AUXILIARES --------------------------------------
# matriz de varianza de un svyolr (vcov o, si no existe, $var)
var_olr <- function(m) {
  V <- tryCatch(vcov(m), error = function(e) NULL)
  if (is.null(V)) V <- m$var
  if (is.null(V)) stop("No pude obtener la matriz de varianza de svyolr.")
  if (nrow(V) != length(m$coefficients) + length(m$zeta))
    stop("La matriz de varianza (", nrow(V), " filas) no coincide con ",
         length(m$coefficients), " coeficientes + ", length(m$zeta), " umbrales.")
  V
}
# tabla de OR con IC 95 % (solo covariables, sin umbrales)
tabla_or <- function(m) {
  V  <- var_olr(m)
  b  <- m$coefficients
  se <- sqrt(diag(V))[seq_along(b)]
  data.frame(termino = names(b),
             OR      = round(exp(b), 2),
             IC_inf  = round(exp(b - 1.96 * se), 2),
             IC_sup  = round(exp(b + 1.96 * se), 2),
             z       = round(b / se, 2), row.names = NULL)
}
# prueba de Wald conjunta para un conjunto de coeficientes, buscados por NOMBRE
wald_terminos <- function(m, terminos) {
  V   <- var_olr(m)
  idx <- match(terminos, names(m$coefficients))
  if (anyNA(idx))
    stop("Coeficientes no estimados (probablemente redundantes): ",
         paste(terminos[is.na(idx)], collapse = ", "))
  bb <- m$coefficients[idx]
  W  <- as.numeric(t(bb) %*% solve(V[idx, idx, drop = FALSE]) %*% bb)
  c(gl = length(idx), Wald = W, p = pchisq(W, length(idx), lower.tail = FALSE))
}

cat("\n==== 0. PREPARACION ====\n")
faltan <- setdiff(c(COVARIABLES, IND4, "usa_ia", "numero_usos",
                    "factor_expansion", "estrato_aprox", "psu_aprox", "edad"),
                  names(bi))
if (length(faltan) > 0)
  stop("Faltan columnas en la base: ", paste(faltan, collapse = ", "))
bu <- bi[bi$usa_ia == 1, ]
cat("Usuarias de IA:", nrow(bu), "\n")
# resultado ordinal 1 a 4
bu$amplitud <- factor(bu$numero_usos, levels = 1:4, ordered = TRUE)
cat("\nDistribucion de numero de usos (muestra, %):\n")
print(round(100 * prop.table(table(bu$amplitud)), 1))
# covariables como factor (por si el archivo vino de un .csv)
for (v in COVARIABLES) bu[[v]] <- factor(bu[[v]])
# valores faltantes por covariable
cat("\nNA por covariable (usuarias de IA):\n")
print(sapply(bu[COVARIABLES], function(x) sum(is.na(x))))
# casos completos: se descartan filas, pero el DISENO se conserva entero
bi$amplitud <- factor(bi$numero_usos, levels = 1:4, ordered = TRUE)
for (v in COVARIABLES) bi[[v]] <- factor(bi[[v]])
if (!REF_EDAD %in% levels(bi$grupo_edad))
  stop("REF_EDAD no existe en grupo_edad. Niveles: ", paste(levels(bi$grupo_edad), collapse = " | "))
bi$grupo_edad <- relevel(bi$grupo_edad, ref = REF_EDAD)
cat("\nCasos por grupo de edad (usuarias de IA, sin pesos) y referencia elegida:", REF_EDAD, "\n")
print(table(bi$grupo_edad[bi$usa_ia == 1]))
completo <- bi$usa_ia == 1 & stats::complete.cases(bi[c("amplitud", COVARIABLES)])
bi$completo <- completo
cat("\nCasos completos:", sum(completo), "de", sum(bi$usa_ia == 1), "\n")
# categorias con pocos casos (pueden dar estimaciones inestables)
cat("\nCategorias con menos de 50 casos completos:\n")
raras <- do.call(rbind, lapply(COVARIABLES, function(v) {
  tb <- table(bi[[v]][completo])
  data.frame(variable = v, categoria = names(tb), n = as.integer(tb))
}))
print(raras[raras$n < 50, ], row.names = FALSE)
write.csv2(raras, file.path(out, "08_casos_por_categoria.csv"), row.names = FALSE)
# categorias de referencia (primer nivel de cada factor)
cat("\nCategorias de referencia:\n")
print(data.frame(covariable = COVARIABLES,
                 referencia = sapply(COVARIABLES, function(v) levels(bi[[v]])[1])),
      row.names = FALSE)
# diseno aproximado y subpoblacion de analisis
dis <- svydesign(ids = ~psu_aprox, strata = ~estrato_aprox,
                 weights = ~factor_expansion, data = bi, nest = TRUE)
dis_a <- subset(dis, completo)
formula_x <- paste(COVARIABLES, collapse = " + ")
f_ord <- as.formula(paste("amplitud ~", formula_x))

cat("\n==== 1. LOGIT ORDINAL (svyolr) - RESUMEN ====\n")
m_ord <- svyolr(f_ord, design = dis_a, method = "logistic")
V <- var_olr(m_ord)
tab_or <- tabla_or(m_ord)
print(tab_or, row.names = FALSE)
write.csv2(tab_or, file.path(out, "08_logit_ordinal_OR.csv"), row.names = FALSE)
# Prueba de Wald conjunta por covariable (H0: todos los coeficientes de la
# covariable son 0). Se calcula con la matriz de varianza del diseno.
wald_ord <- do.call(rbind, lapply(COVARIABLES, function(v) {
  idx <- which(startsWith(names(m_ord$coefficients), v))
  bb  <- m_ord$coefficients[idx]
  VV  <- V[idx, idx, drop = FALSE]
  W   <- as.numeric(t(bb) %*% solve(VV) %*% bb)
  data.frame(covariable = v, gl = length(idx), Wald = round(W, 2),
             p = signif(pchisq(W, length(idx), lower.tail = FALSE), 3))
}))
wald_ord$p_holm <- signif(p.adjust(wald_ord$p, method = "holm"), 3)
cat("\nPrueba de Wald conjunta por covariable (logit ordinal; p_holm = corregido por pruebas multiples):\n")
print(wald_ord, row.names = FALSE)
write.csv2(wald_ord, file.path(out, "08_wald_ordinal.csv"), row.names = FALSE)
cat("\nOR > 1: mayor probabilidad de usar MAS finalidades que la categoria",
    "de referencia (primera de cada factor).\n")

cat("\n==== 2. ODDS PROPORCIONALES (revision informal) ====\n")
# Se ajustan tres logits binarios: amplitud >= 2, >= 3 y >= 4.
# Si el supuesto se cumple, los coeficientes deberian ser parecidos.
dis_a <- update(dis_a,
                y2 = as.integer(as.integer(amplitud) >= 2),
                y3 = as.integer(as.integer(amplitud) >= 3),
                y4 = as.integer(as.integer(amplitud) >= 4))
ajusta <- function(y) {
  svyglm(as.formula(paste(y, "~", formula_x)), design = dis_a,
         family = quasibinomial())
}
m2 <- ajusta("y2"); m3 <- ajusta("y3"); m4 <- ajusta("y4")
cmp <- data.frame(
  termino = names(coef(m2))[-1],
  OR_ge2  = round(exp(coef(m2))[-1], 2),
  OR_ge3  = round(exp(coef(m3))[-1], 2),
  OR_ge4  = round(exp(coef(m4))[-1], 2),
  OR_ordinal = round(exp(m_ord$coefficients)[names(coef(m2))[-1]], 2)
)
# marcas automaticas
ors <- as.matrix(cmp[, c("OR_ge2", "OR_ge3", "OR_ge4")])
cmp$cruza_1      <- apply(ors, 1, function(x) min(x) < 1 & max(x) > 1)
cmp$razon_max_min <- round(apply(ors, 1, max) / apply(ors, 1, min), 2)
cmp$revisar      <- (cmp$cruza_1 & cmp$razon_max_min > 1.5) | cmp$razon_max_min > 2
print(cmp, row.names = FALSE)
write.csv2(cmp, file.path(out, "08_odds_proporcionales.csv"), row.names = FALSE)
cat("\nTerminos donde el supuesto de odds proporcionales es dudoso",
    "(el OR ordinal es un promedio entre umbrales; interpretar con los",
    "modelos por finalidad):\n")
print(cmp[cmp$revisar, c("termino", "OR_ge2", "OR_ge3", "OR_ge4",
                         "OR_ordinal")], row.names = FALSE)

cat("\n==== 3. COLINEALIDAD (GVIF) ====\n")
# se revisa en un modelo lineal sobre el numero de usos (solo orientativo);
# GVIF^(1/(2*df)) mayor que ~2 merece revisar la covariable
d_lm <- bi[completo, c("numero_usos", COVARIABLES, "factor_expansion")]
m_lm <- lm(as.formula(paste("numero_usos ~", formula_x)), data = d_lm,
           weights = factor_expansion)
if (requireNamespace("car", quietly = TRUE)) {
  print(round(car::vif(m_lm), 2))
} else {
  cat("Paquete 'car' no instalado; instala con install.packages('car') para el GVIF.\n")
}
cat("\nCruce de covariables que pueden solaparse (V de Cramer sin pesos):\n")
cv <- function(x, y) {
  tb <- table(x, y)
  as.numeric(sqrt(suppressWarnings(chisq.test(tb, correct = FALSE)$statistic) /
                    (sum(tb) * (min(dim(tb)) - 1))))
}
pares <- t(combn(COVARIABLES, 2))
vc <- data.frame(var1 = pares[, 1], var2 = pares[, 2],
                 V = round(mapply(function(a, b) cv(d_lm[[a]], d_lm[[b]]),
                                  pares[, 1], pares[, 2]), 2))
print(vc[order(-vc$V), ][1:8, ], row.names = FALSE)

cat("\n==== 4. UN LOGIT POR FINALIDAD ====\n")
res_fin <- lapply(IND4, function(y) {
  m <- svyglm(as.formula(paste(y, "~", formula_x)), design = dis_a,
              family = quasibinomial())
  s <- summary(m)$coefficients[-1, , drop = FALSE]
  data.frame(finalidad = y, termino = rownames(s),
             OR = round(exp(s[, 1]), 2),
             IC_inf = round(exp(s[, 1] - 1.96 * s[, 2]), 2),
             IC_sup = round(exp(s[, 1] + 1.96 * s[, 2]), 2))
})
tab_fin <- do.call(rbind, res_fin)
print(tab_fin, row.names = FALSE)
# Wald conjunto por covariable en cada modelo por finalidad
wald_fin <- do.call(rbind, lapply(IND4, function(y) {
  m <- svyglm(as.formula(paste(y, "~", formula_x)), design = dis_a,
              family = quasibinomial())
  do.call(rbind, lapply(COVARIABLES, function(v) {
    r <- regTermTest(m, as.formula(paste("~", v)), method = "Wald")
    data.frame(finalidad = y, covariable = v, gl = unname(r$df),
               p = signif(as.numeric(r$p), 3))
  }))
}))
wald_fin$p_holm <- signif(p.adjust(wald_fin$p, method = "holm"), 3)
cat("\nPrueba de Wald conjunta por covariable y finalidad (p_holm sobre las 48 pruebas):\n")
print(wald_fin, row.names = FALSE)
write.csv2(wald_fin, file.path(out, "08_wald_por_finalidad.csv"), row.names = FALSE)
write.csv2(tab_fin, file.path(out, "08_logit_por_finalidad.csv"), row.names = FALSE)
# --- Figura para la presentacion: razones de odds por finalidad ---
# Sale de tab_fin (la tabla de arriba), asi que figura y tabla son la misma corrida.
TERMINOS <- c(
  "grupo_edad60+"                          = paste0("60 o más años\n(ref. ", gsub("-", " a ", REF_EDAD), ")"),
  "sexo_fMujer"                            = "Mujer\n(ref. hombre)",
  "educ_f5 Universitario sin titulo"       = "Universitario sin título\n(ref. hasta primaria)",
  "area2Centros poblados y rural disperso" = "Rural y centros poblados\n(ref. cabecera)",
  "horas_cat11+ h"                         = "11 o más horas\n(ref. no diario)",
  "hab_nsol_g10"                           = "Las 10 habilidades no afines\n(ref. 0 a 6)")
NOM_FIN <- c(ia_consultas = "Consultas",
             ia_academico_laboral = "Académico o laboral",
             ia_multimedia = "Multimedia", ia_software = "Software")
d_or <- tab_fin[tab_fin$termino %in% names(TERMINOS), ]
stopifnot(nrow(d_or) == length(TERMINOS) * length(IND4))
d_or$termino_lab <- factor(TERMINOS[d_or$termino], levels = rev(TERMINOS))
d_or$fin_lab     <- factor(NOM_FIN[d_or$finalidad], levels = NOM_FIN)
dd <- position_dodge(width = 0.7)
g_or <- ggplot(d_or, aes(OR, termino_lab, colour = fin_lab)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey60") +
  geom_linerange(aes(xmin = IC_inf, xmax = IC_sup), position = dd,
                 linewidth = 0.6) +
  geom_point(position = dd, size = 2) +
  scale_x_log10(breaks = c(0.02, 0.05, 0.1, 0.25, 0.5, 1, 2, 5, 10, 25, 50),
                labels = function(x) format(x, decimal.mark = ",")) +
  scale_colour_manual(values = c("#6b7280", "#0f766e", "#7c3aed", "#c2570c"),
                      name = NULL, guide = guide_legend(reverse = TRUE)) +
  labs(x = "Razón de odds (IC 95 %, escala logarítmica)", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", panel.grid.minor = element_blank())
dir.create("figuras", showWarnings = FALSE)
ggsave("figuras/08_fig_or_finalidad.png", g_or, width = 8.6, height = 5.6,
       dpi = 200, bg = "transparent")
cat("Figura guardada en figuras/08_fig_or_finalidad.png\n")

cat("\n==== 5. REGRESION DEL EJE 1 DEL ACM ====\n")
# El ACM se recalcula aqui con las 4 finalidades (activas), igual que en la
# etapa 4; las ilustrativas no cambian los ejes. El eje 1 se orienta para que
# correlacione positivamente con el numero de finalidades (el signo es arbitrario).
if (!requireNamespace("FactoMineR", quietly = TRUE))
  stop("Falta FactoMineR: install.packages('FactoMineR')")
idx <- which(bi$usa_ia == 1)
niv <- function(v, nm)
  factor(ifelse(v == 1, paste0(nm, "_Si"), paste0(nm, "_No")),
         levels = c(paste0(nm, "_No"), paste0(nm, "_Si")))
acm_df <- data.frame(
  consultas  = niv(bi$ia_consultas[idx], "consultas"),
  academico  = niv(bi$ia_academico_laboral[idx], "academico"),
  multimedia = niv(bi$ia_multimedia[idx], "multimedia"),
  software   = niv(bi$ia_software[idx], "software")
)
w_u <- bi$factor_expansion[idx]
acm <- FactoMineR::MCA(acm_df, ncp = 2, row.w = w_u / mean(w_u), graph = FALSE)
eje1 <- acm$ind$coord[, 1]
if (cor(eje1, bi$numero_usos[idx]) < 0) eje1 <- -eje1
bi$eje1 <- NA_real_
bi$eje1[idx] <- eje1
wcor <- function(x, y, w) {
  mx <- weighted.mean(x, w); my <- weighted.mean(y, w)
  sum(w * (x - mx) * (y - my)) / sqrt(sum(w * (x - mx)^2) * sum(w * (y - my)^2))
}
cat("Correlacion ponderada eje 1 - numero de finalidades:",
    round(wcor(eje1, bi$numero_usos[idx], w_u), 3), "\n")
dis_e <- subset(svydesign(ids = ~psu_aprox, strata = ~estrato_aprox,
                          weights = ~factor_expansion, data = bi, nest = TRUE),
                completo)
x_e <- bi$eje1[completo]; w_e <- bi$factor_expansion[completo]
sd_eje <- sqrt(sum(w_e * (x_e - weighted.mean(x_e, w_e))^2) / sum(w_e))
cat("Desviacion estandar ponderada del eje 1:", round(sd_eje, 3), "\n")
m_eje <- svyglm(as.formula(paste("eje1 ~", formula_x)), design = dis_e)
s_e <- summary(m_eje)$coefficients[-1, , drop = FALSE]
tab_eje <- data.frame(
  termino = rownames(s_e),
  coef    = round(s_e[, 1], 3),
  IC_inf  = round(s_e[, 1] - 1.96 * s_e[, 2], 3),
  IC_sup  = round(s_e[, 1] + 1.96 * s_e[, 2], 3),
  t       = round(s_e[, 3], 2),
  coef_en_DE = round(s_e[, 1] / sd_eje, 2)    # efecto en desviaciones estandar del eje
)
print(tab_eje, row.names = FALSE)
write.csv2(tab_eje, file.path(out, "08_regresion_eje1.csv"), row.names = FALSE)
# que tanto coincide con el logit ordinal (log OR) para los mismos terminos
com <- merge(tab_eje, data.frame(termino = names(m_ord$coefficients),
                                 logOR = m_ord$coefficients), by = "termino")
cat("\nCorrelacion entre los coeficientes del eje 1 y los log(OR) del ordinal:",
    round(cor(com$coef, com$logOR), 3), "\n")
cat("Terminos con signo distinto entre ambos modelos:\n")
print(com[sign(com$coef) != sign(com$logOR), c("termino", "coef", "logOR")],
      row.names = FALSE)

cat("\n==== 5b. PROBABILIDADES PREDICHAS (modelo ordinal) ====\n")
beta <- m_ord$coefficients
zeta <- m_ord$zeta                       # umbrales 1|2, 2|3, 3|4
# P(A <= k) = plogis(zeta_k - eta); la probabilidad de cada nivel sale por diferencia
prob_X <- function(X, b, z) {
  eta  <- as.numeric(X %*% b)
  acum <- matrix(sapply(z, function(zk) plogis(zk - eta)), nrow = length(eta))
  cbind(usa_1 = acum[, 1], usa_2 = acum[, 2] - acum[, 1],
        usa_3 = acum[, 3] - acum[, 2], usa_4 = 1 - acum[, 3])
}
mat_X <- function(datos) {
  X <- model.matrix(as.formula(paste("~", formula_x)), data = datos)
  X[, names(beta), drop = FALSE]
}
dat <- bi[completo, COVARIABLES]
w_c <- bi$factor_expansion[completo]
# control: la distribucion media predicha debe parecerse a la observada
obs   <- round(100 * tapply(w_c, bi$numero_usos[completo], sum) / sum(w_c), 1)
pred0 <- round(100 * colSums(prob_X(mat_X(dat), beta, zeta) * w_c) / sum(w_c), 1)
cat("Distribucion observada de usos 1 a 4 (ponderada, %):", obs, "\n")
cat("Distribucion media predicha por el modelo (%):      ", pred0, "\n")
# (a) Estandarizacion: probabilidad media (ponderada) si TODAS las personas
#     tuvieran un nivel dado de una covariable, dejando las demas como estan
estandariza <- function(v) {
  do.call(rbind, lapply(levels(dat[[v]]), function(l) {
    d <- dat
    d[[v]] <- factor(rep(l, nrow(d)), levels = levels(dat[[v]]))
    m <- 100 * colSums(prob_X(mat_X(d), beta, zeta) * w_c) / sum(w_c)
    data.frame(covariable = v, nivel = l,
               usa_1 = round(m[1], 1), usa_2 = round(m[2], 1),
               usa_3 = round(m[3], 1), usa_4 = round(m[4], 1),
               usos_esperados = round(sum(m * 1:4) / 100, 2))
  }))
}
tab_std <- do.call(rbind, lapply(COVARIABLES, estandariza))
rownames(tab_std) <- NULL
cat("\nProbabilidad media predicha (%) de usar 1, 2, 3 o 4 finalidades:\n")
print(tab_std, row.names = FALSE)
write.csv2(tab_std, file.path(out, "08_prob_predichas_estandarizadas.csv"),
           row.names = FALSE)
# (b) Tres perfiles ILUSTRATIVOS (no son personas reales)
PERFILES <- list(
  "A. 25-34, universitaria, 10 habilidades, Bogota" = c(
    grupo_edad = "25-34", sexo_f = "Mujer", educ_f = "6 Universitario con titulo",
    area2 = "Cabecera", region_f = ref_real, ingreso_f = "2,6-4 M",
    portatil_f = "Si", pc_f = "No", tableta_f = "No", internet_hogar_f = "Si",
    horas_cat = "5-6 h", hab_nsol_g = "10"),
  "B. 35-44, media, 7-8 habilidades, region Central" = c(
    grupo_edad = "35-44", sexo_f = "Mujer", educ_f = "3 Media",
    area2 = "Cabecera", region_f = "Central", ingreso_f = "1,3-2,6 M",
    portatil_f = "Si", pc_f = "No", tableta_f = "No", internet_hogar_f = "Si",
    horas_cat = "1-4 h", hab_nsol_g = "7-8"),
  "C. 60+, primaria, 0-6 habilidades, rural Caribe" = c(
    grupo_edad = "60+", sexo_f = "Hombre", educ_f = "1 Hasta primaria",
    area2 = "Centros poblados y rural disperso", region_f = "Caribe",
    ingreso_f = "0-200 mil", portatil_f = "No", pc_f = "No", tableta_f = "No",
    internet_hogar_f = "No", horas_cat = "No diario", hab_nsol_g = "0-6"))
pf <- do.call(rbind, lapply(PERFILES, function(p)
  as.data.frame(as.list(p), stringsAsFactors = FALSE)))
for (v in COVARIABLES) pf[[v]] <- factor(pf[[v]], levels = levels(dat[[v]]))
if (anyNA(pf[COVARIABLES]))
  stop("Algun nivel de los perfiles no existe en los datos; revisa los textos.")
Xp <- mat_X(pf)
pp <- prob_X(Xp, beta, zeta)
# intervalos del 95 % por simulacion con la matriz de varianza del diseno
fmt <- function(est, lo, hi) sprintf("%.1f (%.1f-%.1f)", est, lo, hi)
tab_perf <- data.frame(perfil = names(PERFILES), stringsAsFactors = FALSE)
set.seed(2024)
sims <- MASS::mvrnorm(1000, c(beta, zeta), V)
for (k in 1:4) tab_perf[[paste0("usa_", k)]] <- NA_character_
for (i in seq_len(nrow(pf))) {
  P <- t(sapply(seq_len(nrow(sims)), function(s)
    prob_X(Xp[i, , drop = FALSE], sims[s, seq_along(beta)],
           sims[s, length(beta) + seq_along(zeta)])))
  for (k in 1:4) {
    q <- quantile(P[, k], c(0.025, 0.975))
    tab_perf[i, paste0("usa_", k)] <-
      fmt(100 * pp[i, k], 100 * q[1], 100 * q[2])
  }
}
cat("\nProbabilidad predicha (%) por perfil ilustrativo, con IC 95 %:\n")
print(tab_perf, row.names = FALSE)
write.csv2(tab_perf, file.path(out, "08_prob_predichas_perfiles.csv"),
           row.names = FALSE)
# (c) Figura: probabilidades estandarizadas para covariables clave
SEL <- c("grupo_edad", "educ_f", "hab_nsol_g", "horas_cat")
largo <- do.call(rbind, lapply(1:4, function(k)
  data.frame(covariable = tab_std$covariable, nivel = tab_std$nivel,
             usos = factor(k), pct = tab_std[[paste0("usa_", k)]])))
largo <- largo[largo$covariable %in% SEL, ]
largo$nivel <- factor(largo$nivel, levels = unique(largo$nivel))
g_pred <- ggplot(largo, aes(nivel, pct, fill = usos)) +
  geom_col(width = 0.75) +
  facet_wrap(~ covariable, scales = "free_x") +
  scale_fill_manual(values = c("#cbd5e1", "#94a3b8", "#0f766e", "#c2570c"),
                    name = "Finalidades") +
  labs(x = NULL, y = "Probabilidad media predicha (%)") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 35, hjust = 1))
ggsave("figuras/08_fig_prob_predichas.png", g_pred, width = 9, height = 6,
       dpi = 200, bg = "white")
cat("Figura guardada en figuras/08_fig_prob_predichas.png\n")

cat("\n==== 5c. DIAGNOSTICOS ADICIONALES ====\n")
# (a) Tamano de muestra por coeficiente (sin pesos): casos de la categoria
#     menos frecuente de cada finalidad entre el numero de coeficientes
epv <- data.frame(
  finalidad = IND4,
  casos_menos_frecuente = sapply(IND4, function(y) min(table(bi[[y]][completo]))),
  coeficientes = length(beta))
epv$casos_por_coeficiente <- round(epv$casos_menos_frecuente / epv$coeficientes, 1)
cat("\nCasos de la categoria menos frecuente por coeficiente (sin pesos):\n")
print(epv, row.names = FALSE)
cat("Grados de libertad del diseno (UPM - estratos):", degf(dis_a), "\n")
write.csv2(epv, file.path(out, "08_casos_por_coeficiente.csv"), row.names = FALSE)
# (b) Calibracion: observado vs predicho por quintiles del predictor lineal
eta_c <- as.numeric(mat_X(dat) %*% beta)
q5 <- cut(eta_c, breaks = quantile(eta_c, 0:5 / 5), include.lowest = TRUE,
          labels = paste0("Q", 1:5))
pr  <- prob_X(mat_X(dat), beta, zeta)
uso <- bi$numero_usos[completo]
den <- tapply(w_c, q5, sum)
calib <- data.frame(quintil = levels(q5))
for (k in 1:4) {
  calib[[paste0("obs_", k)]]  <- round(100 * tapply(w_c * (uso == k), q5, sum) / den, 1)
  calib[[paste0("pred_", k)]] <- round(100 * tapply(w_c * pr[, k], q5, sum) / den, 1)
}
calib$usos_obs  <- round(tapply(w_c * uso, q5, sum) / den, 2)
calib$usos_pred <- round(tapply(w_c * as.numeric(pr %*% 1:4), q5, sum) / den, 2)
cat("\nCalibracion por quintiles del predictor lineal (% ponderado):\n")
print(calib, row.names = FALSE)
write.csv2(calib, file.path(out, "08_calibracion.csv"), row.names = FALSE)

# (c) Interacciones plausibles (Wald conjunto de los terminos de interaccion)
#     Las interacciones se construyen como variables 0/1 explicitas
#     (nivel_a x nivel_b, sin las categorias de referencia). Las combinaciones
#     con menos de MIN_CELDA casos se descartan y se informa cuales.
bi_int <- bi
bi_int$edad3 <- cut(bi_int$edad, c(-Inf, 17, 44, Inf),
                    labels = c("5-17", "18-44", "45+"))
bi_int$hab3  <- factor(ifelse(bi_int$hab_nsol_g %in% c("0-6", "7-8"), "0-8",
                              as.character(bi_int$hab_nsol_g)),
                       levels = c("0-8", "9", "10"))

cat("\nCasos por combinacion edad x habilidades (edad ORIGINAL, casos completos):\n")
print(with(bi_int[bi_int$completo, ], table(grupo_edad, hab_nsol_g)))
cat("\nVersion agrupada (edad 3 x habilidades 3):\n")
print(with(bi_int[bi_int$completo, ], table(edad3, hab3)))

crea_productos <- function(datos, a, b) {
  nombres <- character(0)
  for (i in levels(datos[[a]])[-1]) for (j in levels(datos[[b]])[-1]) {
    nm <- make.names(paste("int", a, i, b, j, sep = "_"))
    datos[[nm]] <- as.integer(datos[[a]] == i & datos[[b]] == j)
    nombres <- c(nombres, nm)
  }
  list(datos = datos, nombres = nombres)
}

prueba_interaccion <- function(a, b) {
  nom <- paste(a, "x", b)
  vacio <- function(nota, quitados = "")
    data.frame(interaccion = nom, gl = NA, Wald = NA, p = NA,
               combinaciones_descartadas = quitados, nota = nota)
  pr <- crea_productos(bi_int, a, b)
  d  <- pr$datos
  n1 <- colSums(d[d$completo, pr$nombres, drop = FALSE] == 1, na.rm = TRUE)
  usar     <- pr$nombres[n1 >= MIN_CELDA]
  quitados <- paste(pr$nombres[n1 < MIN_CELDA], collapse = "; ")
  if (length(usar) == 0) return(vacio("ninguna combinacion con casos suficientes", quitados))
  dis_i <- subset(svydesign(ids = ~psu_aprox, strata = ~estrato_aprox,
                            weights = ~factor_expansion, data = d, nest = TRUE),
                  completo)
  f_int <- as.formula(paste("amplitud ~", formula_x, "+", paste(usar, collapse = " + ")))
  m_i <- tryCatch(svyolr(f_int, design = dis_i, method = "logistic"),
                  error = function(e) e)
  if (inherits(m_i, "error")) {
    cat("ERROR en svyolr (", nom, "): ", conditionMessage(m_i), "\n", sep = "")
    return(vacio(paste("svyolr:", conditionMessage(m_i)), quitados))
  }
  w <- tryCatch(wald_terminos(m_i, usar), error = function(e) e)
  if (inherits(w, "error")) {
    cat("ERROR en Wald (", nom, "): ", conditionMessage(w), "\n", sep = "")
    return(vacio(paste("Wald:", conditionMessage(w)), quitados))
  }
  data.frame(interaccion = nom, gl = w[["gl"]], Wald = round(w[["Wald"]], 2),
             p = signif(w[["p"]], 3), combinaciones_descartadas = quitados,
             nota = "")
}

INTERACCIONES <- list(c("grupo_edad", "hab_nsol_g"),
                      c("edad3", "hab3"),          # version agrupada
                      c("educ_f", "hab_nsol_g"),
                      c("sexo_f", "grupo_edad"),
                      c("area2", "region_f"))
wald_int <- do.call(rbind, lapply(INTERACCIONES,
                                  function(par) prueba_interaccion(par[1], par[2])))
wald_int$p_holm <- signif(p.adjust(wald_int$p, method = "holm"), 3)
cat("\nInteracciones (Wald conjunto de los terminos de interaccion, ordinal):\n")
print(wald_int[, c("interaccion", "gl", "Wald", "p", "p_holm", "nota")],
      row.names = FALSE)
if (any(nzchar(wald_int$combinaciones_descartadas))) {
  cat("\nCombinaciones descartadas por tener menos de", MIN_CELDA, "casos:\n")
  print(wald_int[nzchar(wald_int$combinaciones_descartadas),
                 c("interaccion", "combinaciones_descartadas")], row.names = FALSE)
}
write.csv2(wald_int, file.path(out, "08_interacciones.csv"), row.names = FALSE)

# (d) Observaciones influyentes (logit de A >= 3, svyglm) y concentracion de pesos
infl <- tryCatch({
  db <- dfbeta(m3)
  se <- sqrt(diag(vcov(m3)))
  sc <- abs(sweep(db, 2, se, "/"))
  mx <- sort(apply(sc, 2, max), decreasing = TRUE)
  data.frame(coeficiente = names(mx), max_dfbeta_en_EE = round(unname(mx), 2))
}, error = function(e) { cat("No se pudo calcular dfbeta:", conditionMessage(e), "\n"); NULL })
if (!is.null(infl)) {
  cat("\nMayor cambio en cada coeficiente (en errores estandar) al quitar una observacion (A >= 3), 8 primeros:\n")
  print(head(infl, 8), row.names = FALSE)
  write.csv2(infl, file.path(out, "08_influyentes.csv"), row.names = FALSE)
}
top1 <- sum(sort(w_c, decreasing = TRUE)[seq_len(ceiling(0.01 * length(w_c)))]) / sum(w_c)
cat("Parte del peso total que tiene el 1 % de personas con mayor factor:",
    round(100 * top1, 1), "%\n")

cat("\n==== 6. SENSIBILIDAD ====\n")
# 6a. pesos recortados en el percentil 99 (entre usuarias de IA)
p99 <- quantile(bi$factor_expansion[bi$usa_ia == 1], 0.99, na.rm = TRUE)
bi$w_rec <- pmin(bi$factor_expansion, p99)
dis_r <- subset(svydesign(ids = ~psu_aprox, strata = ~estrato_aprox,
                          weights = ~w_rec, data = bi, nest = TRUE), completo)
m_rec <- svyolr(f_ord, design = dis_r, method = "logistic")

# 6b. solo 18 o mas anios
# Se crea una variable NUEVA (grupo_edad18) sin los niveles 5-11 y 12-17,
# para no sobrescribir grupo_edad ni dejar niveles vacios.
# La referencia es la misma de REF_EDAD si es un grupo adulto, para que los OR
# de edad sean comparables con los del modelo principal.
niv18 <- c("18-24", "25-34", "35-44", "45-59", "60+")
if (REF_EDAD %in% niv18) niv18 <- c(REF_EDAD, setdiff(niv18, REF_EDAD))
bi$grupo_edad18 <- factor(ifelse(bi$edad >= 18, as.character(bi$grupo_edad), NA),
                          levels = niv18)
bi$completo18 <- bi$completo & !is.na(bi$grupo_edad18)
COV18 <- sub("^grupo_edad$", "grupo_edad18", COVARIABLES)
f18 <- as.formula(paste("amplitud ~", paste(COV18, collapse = " + ")))
dis_18 <- subset(svydesign(ids = ~psu_aprox, strata = ~estrato_aprox,
                           weights = ~factor_expansion, data = bi, nest = TRUE),
                 completo18)
m_18 <- tryCatch(svyolr(f18, design = dis_18, method = "logistic"),
                 error = function(e) { cat("Fallo el modelo de 18+:", conditionMessage(e), "\n"); NULL })

comparar <- function(a, b, c) {
  nom <- names(a$coefficients)
  or_c <- if (is.null(c)) NULL else
    setNames(c$coefficients, sub("^grupo_edad18", "grupo_edad", names(c$coefficients)))
  data.frame(termino = nom,
             OR_base   = round(exp(a$coefficients), 2),
             OR_pesos_recortados = round(exp(b$coefficients[nom]), 2),
             OR_18_o_mas = if (is.null(or_c)) NA else round(exp(or_c[nom]), 2),
             row.names = NULL)
}
tab_sens <- comparar(m_ord, m_rec, m_18)
print(tab_sens, row.names = FALSE)
write.csv2(tab_sens, file.path(out, "08_sensibilidad.csv"), row.names = FALSE)

# Educacion en adultos, con IC 95 %: es la estimacion que se interpreta,
# porque en menores el nivel educativo refleja el grado escolar (edad), no
# el nivel alcanzado.
if (!is.null(m_18)) {
  tab_18 <- tabla_or(m_18)
  cat("\nOR de educacion en 18 o mas anios (IC 95 %):\n")
  print(tab_18[startsWith(tab_18$termino, "educ_f"), ], row.names = FALSE)
  wald_educ18 <- wald_terminos(m_18, grep("^educ_f", names(m_18$coefficients), value = TRUE))
  cat("Wald conjunto educacion (18+): gl =", wald_educ18[["gl"]],
      " Wald =", round(wald_educ18[["Wald"]], 2),
      " p =", signif(wald_educ18[["p"]], 3), "\n")
  write.csv2(tab_18, file.path(out, "08_logit_ordinal_OR_18mas.csv"), row.names = FALSE)
  # casos de 18 o mas anios por nivel educativo: sirve para saber que tan
  # pequena es la categoria de referencia (hasta primaria)
  n18 <- table(bi$educ_f[bi$completo18])
  cat("\nCasos (sin pesos) de 18 o mas anios por nivel educativo:\n")
  print(data.frame(educ = names(n18), n = as.integer(n18),
                   pct = round(100 * as.integer(n18) / sum(n18), 1)),
        row.names = FALSE)
}

cat("\n==== 6b. INTERNET EN EL HOGAR: CRUDO Y AJUSTADO POR BLOQUES ====\n")  #
# Muestra en que paso del ajuste cambia el OR de internet en el hogar.
or_termino <- function(m, termino) {
  V_m <- var_olr(m)
  i   <- match(termino, names(m$coefficients))
  b   <- unname(m$coefficients[i]); se <- sqrt(V_m[i, i])
  c(OR = exp(b), IC_inf = exp(b - 1.96 * se), IC_sup = exp(b + 1.96 * se))
}
PASOS <- list(
  "1. Crudo"                         = "internet_hogar_f",
  "2. + edad y sexo"                 = "internet_hogar_f + grupo_edad + sexo_f",
  "3. + educacion e ingreso"         = "internet_hogar_f + grupo_edad + sexo_f + educ_f + ingreso_f",
  "4. + territorio"                  = "internet_hogar_f + grupo_edad + sexo_f + educ_f + ingreso_f + area2 + region_f",
  "5. + dispositivos"                = "internet_hogar_f + grupo_edad + sexo_f + educ_f + ingreso_f + area2 + region_f + portatil_f + pc_f + tableta_f",
  "6. + horas y habilidades (completo)" = formula_x)
tab_net <- do.call(rbind, lapply(names(PASOS), function(p) {
  m <- tryCatch(svyolr(as.formula(paste("amplitud ~", PASOS[[p]])),
                       design = dis_a, method = "logistic"),
                error = function(e) NULL)
  if (is.null(m)) return(data.frame(modelo = p, OR = NA, IC_inf = NA, IC_sup = NA))
  r <- or_termino(m, "internet_hogar_fSi")
  data.frame(modelo = p, OR = round(r[["OR"]], 2),
             IC_inf = round(r[["IC_inf"]], 2), IC_sup = round(r[["IC_sup"]], 2))
}))
print(tab_net, row.names = FALSE)
write.csv2(tab_net, file.path(out, "08_internet_por_bloques.csv"), row.names = FALSE)
# Distribucion de internet en el hogar por edad (ayuda a ver si la falta de
# internet se concentra en algun grupo, p. ej. menores que usan IA en el colegio)
cat("\n% con internet en el hogar por grupo de edad (usuarias de IA, ponderado):\n")
print(round(100 * prop.table(svytable(~grupo_edad + internet_hogar_f, dis_a), 1), 1))
cat("\n% sin internet en el hogar, total usuarias de IA (ponderado):",
    round(100 * prop.table(svytable(~internet_hogar_f, dis_a))[["No"]], 1),
    "| casos sin internet (sin pesos):",
    sum(bi$internet_hogar_f[completo] == "No"), "\n")

cat("\n==== 6c. CIRCULARIDAD HABILIDADES - FINALIDADES ====\n")
# Las habilidades vienen codificadas 1 = lo hace, 2 = pide ayuda, 3 = no lo hace.
# Aqui se pasan a 0/1 (1 = lo hace), igual que en el conteo hab_n_sabe del script 01.
# Pregunta: cuanto de la asociacion habilidades - finalidades se debe a que
# algunas habilidades describen casi lo mismo que una finalidad (programar,
# instalar programas, crear una pagina web <-> desarrollar software).
if (is.null(HAB_ITEMS)) {
  cat("Omitida: llena HAB_ITEMS y HAB_SOLAPADAS al inicio del script para activarla.\n")
} else {
  faltan_h <- setdiff(HAB_ITEMS, names(bi))
  if (length(faltan_h)) stop("No encuentro estas habilidades en la base: ",
                             paste(faltan_h, collapse = ", "))
  for (h in HAB_ITEMS)
    bi[[paste0(h, "_b")]] <- as.integer(as.numeric(as.character(bi[[h]])) == 1)
  cat("% ponderado de usuarias de IA que hace cada habilidad:\n")
  dis_h0 <- subset(svydesign(ids = ~psu_aprox, strata = ~estrato_aprox,
                             weights = ~factor_expansion, data = bi, nest = TRUE),
                   completo)
  pct_hab <- sapply(HAB_ITEMS, function(h)
    round(100 * coef(svymean(as.formula(paste0("~", h, "_b")), dis_h0, na.rm = TRUE)), 1))
  print(pct_hab)

  # (a) cruce de cada habilidad con cada finalidad: OR crudo ponderado
  cruce <- do.call(rbind, lapply(HAB_ITEMS, function(h) do.call(rbind, lapply(IND4, function(y) {
    hb <- paste0(h, "_b")
    tb <- svytable(as.formula(paste("~", hb, "+", y)), dis_h0)
    or <- if (all(dim(tb) == 2) && all(tb > 0)) (tb[2, 2] * tb[1, 1]) / (tb[2, 1] * tb[1, 2]) else NA
    data.frame(habilidad = h, finalidad = y, OR_crudo = round(or, 2),
               celda_minima_sin_peso = min(table(bi[[hb]][completo], bi[[y]][completo])))
  }))))
  cat("\nOR crudo habilidad x finalidad, 15 mayores (OR muy altos = posible solapamiento):\n")
  print(head(cruce[order(-cruce$OR_crudo), ], 15), row.names = FALSE)
  if (!is.null(HAB_SOLAPADAS)) {
    cat("\nHabilidades marcadas como solapadas, frente a cada finalidad:\n")
    print(cruce[cruce$habilidad %in% HAB_SOLAPADAS, ], row.names = FALSE)
  }
  write.csv2(cruce, file.path(out, "08_circularidad_cruce.csv"), row.names = FALSE)

  # (b) indices con y sin las habilidades solapadas, construidos IGUAL (cuartiles)
  #     para que la unica diferencia sea quitar esas habilidades
  if (!is.null(HAB_SOLAPADAS)) {
    no_solap <- setdiff(HAB_ITEMS, HAB_SOLAPADAS)
    bi$hab_todas <- rowSums(bi[paste0(HAB_ITEMS, "_b")], na.rm = TRUE)
    bi$hab_sin   <- rowSums(bi[paste0(no_solap, "_b")], na.rm = TRUE)
    bi$hab_solap <- rowSums(bi[paste0(HAB_SOLAPADAS, "_b")], na.rm = TRUE)
    grupo4 <- function(x) {
      cortes <- unique(quantile(x[completo], c(0, .25, .5, .75, 1)))
      cut(x, cortes, include.lowest = TRUE)
    }
    bi$hab_todas_g <- grupo4(bi$hab_todas)
    bi$hab_sin_g   <- grupo4(bi$hab_sin)
    cat("\nIndice con las 13 habilidades (cuartiles), casos completos:\n")
    print(table(bi$hab_todas_g[completo]))
    cat("Indice sin las solapadas (", paste(HAB_SOLAPADAS, collapse = ", "),
        "), cuartiles:\n", sep = "")
    print(table(bi$hab_sin_g[completo]))
    cat("Correlacion entre ambos conteos:",
        round(cor(bi$hab_todas[completo], bi$hab_sin[completo]), 3), "\n")
    dis_h <- subset(svydesign(ids = ~psu_aprox, strata = ~estrato_aprox,
                              weights = ~factor_expansion, data = bi, nest = TRUE),
                    completo)
    extrae <- function(m, pref, version, finalidad) {
      s <- summary(m)$coefficients
      s <- s[startsWith(rownames(s), pref), , drop = FALSE]
      data.frame(finalidad = finalidad, version = version, termino = rownames(s),
                 OR = round(exp(s[, 1]), 2),
                 IC_inf = round(exp(s[, 1] - 1.96 * s[, 2]), 2),
                 IC_sup = round(exp(s[, 1] + 1.96 * s[, 2]), 2), row.names = NULL)
    }
    res_h <- do.call(rbind, lapply(IND4, function(y) {
      do.call(rbind, lapply(c("hab_todas_g", "hab_sin_g"), function(g) {
        cov <- sub("^hab_nsol_g$", g, COVARIABLES)
        m <- svyglm(as.formula(paste(y, "~", paste(cov, collapse = " + "))),
                    design = dis_h, family = quasibinomial())
        extrae(m, g, ifelse(g == "hab_todas_g", "13 habilidades", "sin solapadas"), y)
      }))
    }))
    cat("\nOR de las habilidades por finalidad, con y sin las habilidades solapadas:\n")
    print(res_h, row.names = FALSE)
    write.csv2(res_h, file.path(out, "08_circularidad_modelos.csv"), row.names = FALSE)
    cat("Si el OR cae mucho al quitar las habilidades solapadas (sobre todo en software),",
        "parte de la asociacion era por construccion (circularidad).\n")
    # modelo ordinal con ambos indices
    res_o <- do.call(rbind, lapply(c("hab_todas_g", "hab_sin_g"), function(g) {
      cov <- sub("^hab_nsol_g$", g, COVARIABLES)
      m <- svyolr(as.formula(paste("amplitud ~", paste(cov, collapse = " + "))),
                  design = dis_h, method = "logistic")
      t_ <- tabla_or(m); t_ <- t_[startsWith(t_$termino, g), ]
      data.frame(version = ifelse(g == "hab_todas_g", "13 habilidades", "sin solapadas"), t_)
    }))
    cat("\nModelo ordinal: OR de habilidades con y sin las solapadas:\n")
    print(res_o, row.names = FALSE)
    write.csv2(res_o, file.path(out, "08_circularidad_ordinal.csv"), row.names = FALSE)

    # (c) Comparacion por habilidad ADICIONAL. Los cuartiles de arriba no dejan
    #     grupos del mismo tamano en ambas versiones (el grupo mas alto sin las
    #     solapadas es mucho mas amplio), asi que parte de la caida del OR puede
    #     deberse a eso. Aqui las habilidades entran como conteos: las no
    #     solapadas (0 a 10) y las solapadas (0 a 3) en el mismo modelo.
    res_c <- do.call(rbind, lapply(c(IND4, "amplitud"), function(y) {
      cov <- c(setdiff(COVARIABLES, "hab_nsol_g"), "hab_sin", "hab_solap")
      f <- as.formula(paste(y, "~", paste(cov, collapse = " + ")))
      if (y == "amplitud") {
        m <- svyolr(f, design = dis_h, method = "logistic")
        t_ <- tabla_or(m); t_ <- t_[t_$termino %in% c("hab_sin", "hab_solap"), ]
        data.frame(finalidad = y, version = "por habilidad adicional", t_[, c("termino", "OR", "IC_inf", "IC_sup")])
      } else {
        m <- svyglm(f, design = dis_h, family = quasibinomial())
        extrae(m, "hab_s", "por habilidad adicional", y)
      }
    }))
    cat("\nOR por cada habilidad adicional: no solapadas (hab_sin, 0 a 10) y solapadas (hab_solap, 0 a 3), en el mismo modelo:\n")
    print(res_c, row.names = FALSE)
    write.csv2(res_c, file.path(out, "08_circularidad_por_habilidad.csv"), row.names = FALSE)
    cat("Si en software hab_solap tiene un OR por habilidad mucho mayor que hab_sin,",
        "la asociacion de software se concentra en las habilidades afines.\n")
  }
}

cat("\n==== 6d. MODELOS POR BLOQUES (covariables posiblemente endogenas) ====\n")
# Horas de uso de internet y habilidades digitales pueden ser CONSECUENCIA del
# uso de IA (o de un rasgo comun no medido, como la curiosidad tecnologica),
# no solo causa. Si las asociaciones de edad, educacion, ingreso y region
# cambian mucho al incluirlas, esas asociaciones dependen de ese ajuste.
SOCIO <- c("grupo_edad", "sexo_f", "educ_f", "area2", "region_f", "ingreso_f")
ACCESO <- c("portatil_f", "pc_f", "tableta_f", "internet_hogar_f")
BLOQUES <- list(M1 = SOCIO, M2 = c(SOCIO, ACCESO), M3 = COVARIABLES)
m_blq <- lapply(BLOQUES, function(cv)
  tryCatch(svyolr(as.formula(paste("amplitud ~", paste(cv, collapse = " + "))),
                  design = dis_a, method = "logistic"),
           error = function(e) { cat("Fallo un bloque:", conditionMessage(e), "\n"); NULL }))
if (!any(sapply(m_blq, is.null))) {
  terms_b <- names(m_blq$M1$coefficients)
  tab_blq <- data.frame(termino = terms_b,
    M1_socio   = round(exp(m_blq$M1$coefficients[terms_b]), 2),
    M2_acceso  = round(exp(m_blq$M2$coefficients[terms_b]), 2),
    M3_completo = round(exp(m_blq$M3$coefficients[terms_b]), 2), row.names = NULL)
  cat("\nOR del modelo ordinal segun las covariables incluidas (M1 sin acceso, M2 + acceso, M3 completo):\n")
  print(tab_blq, row.names = FALSE)
  write.csv2(tab_blq, file.path(out, "08_modelos_por_bloques.csv"), row.names = FALSE)
  wald_blq <- do.call(rbind, lapply(c("M1", "M3"), function(k) do.call(rbind,
    lapply(SOCIO, function(v) {
      w <- wald_terminos(m_blq[[k]], grep(paste0("^", v), names(m_blq[[k]]$coefficients), value = TRUE))
      data.frame(modelo = k, covariable = v, gl = w[["gl"]],
                 Wald = round(w[["Wald"]], 2), p = signif(w[["p"]], 3))
    }))))
  cat("\nWald conjunto de las covariables sociodemograficas con y sin acceso, horas y habilidades:\n")
  print(wald_blq, row.names = FALSE)
  write.csv2(wald_blq, file.path(out, "08_wald_por_bloques.csv"), row.names = FALSE)
}

cat("\n==== 6e. MODELO SIN PESOS FRENTE AL PONDERADO ====\n")
# Si los coeficientes sin pesos son parecidos a los ponderados, los pesos
# cambian poco las conclusiones (el diseno solo afecta a la precision).
m_sp <- tryCatch(MASS::polr(f_ord, data = bi[completo, ], Hess = TRUE, method = "logistic"),
                 error = function(e) { cat("Fallo polr sin pesos:", conditionMessage(e), "\n"); NULL })
if (!is.null(m_sp)) {
  nm_c <- names(m_ord$coefficients)
  tab_sp <- data.frame(termino = nm_c,
                       OR_ponderado = round(exp(m_ord$coefficients), 2),
                       OR_sin_pesos = round(exp(m_sp$coefficients[nm_c]), 2), row.names = NULL)
  tab_sp$razon <- round(tab_sp$OR_sin_pesos / tab_sp$OR_ponderado, 2)
  print(tab_sp, row.names = FALSE)
  cat("\nCorrelacion de los log(OR) ponderado - sin pesos:",
      round(cor(log(tab_sp$OR_ponderado), log(tab_sp$OR_sin_pesos)), 3), "\n")
  write.csv2(tab_sp, file.path(out, "08_ordinal_sin_pesos.csv"), row.names = FALSE)
}

# versiones de R y de los paquetes, para la seccion de reproducibilidad
capture.output(sessionInfo(), file = file.path(out, "08_sessionInfo.txt"))
cat("\nListo. Archivos en:", normalizePath(out), "\n")