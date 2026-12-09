# ============================================================
# ETAPA 11 - Adopcion de IA con el indice de habilidades sin las tres afines
# ------------------------------------------------------------
# Es el script 02 sin cambios de metodo; solo cambia la variable de
# habilidades: usa hab_nsol_g (10 habilidades, sin instalar programas,
# programar y crear una pagina web) en lugar de hab_grupo (13). Por eso hay
# que elegir las bases *_final que produce el script 10. El 02 se conserva
# sin tocar como evidencia. Salida: resultados/11_adopcion_final/
# ============================================================
# ============================================================
# ETAPA 2 - Adopcion de IA y contexto (Objetivo 1)
# ------------------------------------------------------------
# Archivos a adjuntar (salida de la etapa 1; se eligen en
# ventanas con file.choose()):
#   - base_personas.rds  (o base_personas.csv)
#   - base_internet.rds  (o base_internet.csv)
# Con .csv los factores se leen como texto; el .rds es mas seguro.
# Salida: resultados/02_adopcion/
# ============================================================

# Si falta algun paquete: install.packages(c("dplyr", "ggplot2", "survey", "scales"))
library(dplyr)
library(ggplot2)
library(survey)
library(scales)

IND4 <- c("ia_consultas", "ia_academico_laboral",
          "ia_multimedia", "ia_software")

out <- "resultados/11_adopcion_final"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# V de Cramer (con pesos solo sirve como magnitud, el p-valor no es valido)
cramer_v <- function(x, y, wt = NULL) {
  ok <- !is.na(x) & !is.na(y)
  if (is.null(wt)) wt <- rep(1, length(x))
  tb <- xtabs(wt[ok] ~ x[ok] + y[ok])
  if (min(dim(tb)) < 2) return(NA_real_)
  chi <- suppressWarnings(chisq.test(tb, correct = FALSE)$statistic)
  as.numeric(sqrt(chi / (sum(tb) * (min(dim(tb)) - 1))))
}

# ---- ARCHIVO 1 DE 2 ------------------------------------------
# >>> SUBIR AQUI: base_personas.rds  (carpeta datos_procesados/,
#     generada por 01_preparacion_datos.R)
# Se abre una ventana: busca y elige ese archivo (mejor .rds que .csv).
cat("Selecciona base_personas_final.rds\n")
RUTA_PERSONAS <- file.choose()

# ---- ARCHIVO 2 DE 2 ------------------------------------------
# >>> SUBIR AQUI: base_internet.rds  (carpeta datos_procesados/,
#     generada por 01_preparacion_datos.R)
# Se abre otra ventana: busca y elige ese archivo (mejor .rds que .csv).
cat("Selecciona base_internet_final.rds\n")
RUTA_INTERNET <- file.choose()
bp <- if (grepl("\\.rds$", RUTA_PERSONAS, ignore.case = TRUE))
  readRDS(RUTA_PERSONAS) else
  read.csv2(RUTA_PERSONAS, na.strings = c("", "NA"), check.names = FALSE)
bi <- if (grepl("\\.rds$", RUTA_INTERNET, ignore.case = TRUE))
  readRDS(RUTA_INTERNET) else
  read.csv2(RUTA_INTERNET, na.strings = c("", "NA"), check.names = FALSE)

# Control: se eligieron las bases *_final correctas?
if (!"hab_nsol_g" %in% names(bi))
  stop("La base de internet elegida no tiene hab_nsol_g: elige base_internet_final.rds (script 10), no base_internet.rds.")
if (!"hab_nsol_g" %in% names(bp) || !any(bp$frecuencia_internet == 5, na.rm = TRUE))
  stop("La primera base debe ser base_personas_final.rds (139.223 filas, incluye a quienes no usan internet). Filas leidas: ", nrow(bp))

bi$no_sabe <- ifelse(bi$usa_ia == 0,
                     as.integer(bi$razon_no_uso_ia == 1), NA)
bu <- subset(bi, usa_ia == 1)

# Diseno aproximado (variables creadas en la etapa 1). Las subpoblaciones
# se toman con subset() sobre el diseno completo.
options(survey.lonely.psu = "adjust")
dis <- svydesign(ids = ~psu_aprox, strata = ~estrato_aprox,
                 weights = ~factor_expansion, data = bi, nest = TRUE)
dis_n <- subset(dis, usa_ia == 0)
dis_u <- subset(dis, usa_ia == 1)
cat("Estratos aproximados:", length(unique(dis$strata[, 1])),
    "| UPM aproximadas:", length(unique(dis$cluster[, 1])), "\n")


# 1. Cadena de filtros ---------------------------------------

cat("\n==== 1. CADENA DE FILTROS ====\n")

cadena <- data.frame(
  paso = c("Personas 5+ (ENTIC)", "Usan internet (frecuencia 1-4)",
           "  de ellas: usan IA", "  de ellas: no usan IA"),
  n = c(nrow(bp), nrow(bi), sum(bi$usa_ia == 1), sum(bi$usa_ia == 0)),
  n_expandido = round(c(sum(bp$factor_expansion),
                        sum(bi$factor_expansion),
                        sum(bi$factor_expansion[bi$usa_ia == 1]),
                        sum(bi$factor_expansion[bi$usa_ia == 0])))
)
print(cadena, row.names = FALSE)
write.csv2(cadena, file.path(out, "01_cadena_filtros.csv"), row.names = FALSE)

sin_int <- bp$frecuencia_internet == 5
cat("\nPersonas sin uso de internet (frecuencia 5):", sum(sin_int),
    sprintf("(%.1f %% ponderado)",
            100 * weighted.mean(sin_int, bp$factor_expansion)), "\n")
cat("IDs duplicados en base_internet:", sum(duplicated(bi$id_persona)), "\n")


# 2. Adopcion de IA entre usuarias de internet ---------------

cat("\n==== 2. ADOPCION DE IA ====\n")

tot <- svymean(~usa_ia, dis)
ic  <- confint(tot)
cat(sprintf("Adopcion total ponderada: %.1f %% (IC95 %.1f - %.1f)\n",
            100 * coef(tot), 100 * ic[1], 100 * ic[2]))

# error estandar segun el diseno que se asuma
d_peso <- svydesign(ids = ~1, weights = ~factor_expansion, data = bi)
d_hog  <- svydesign(ids = ~id_hogar, weights = ~factor_expansion,
                    data = bi)
se_tab <- data.frame(
  diseno = c("Solo pesos", "Conglomerado = hogar",
             "Aproximado (municipio / capital)"),
  ee_pct = round(100 * c(SE(svymean(~usa_ia, d_peso)),
                         SE(svymean(~usa_ia, d_hog)),
                         SE(svymean(~usa_ia, dis))), 3))
se_tab$razon_vs_solo_pesos <- round(se_tab$ee_pct / se_tab$ee_pct[1], 2)
cat("\nError estandar (puntos %) segun el diseno asumido:\n")
print(se_tab, row.names = FALSE)
write.csv2(se_tab, file.path(out, "02_sensibilidad_diseno.csv"),
           row.names = FALSE)

adopcion_por <- function(v) {
  r <- svyby(~usa_ia, as.formula(paste0("~", v)), dis, svymean,
             vartype = "ci", na.rm = TRUE)
  n <- as.data.frame(table(bi[[v]]), stringsAsFactors = FALSE)
  names(n) <- c("categoria", "n")
  r$categoria <- as.character(r[[1]])
  r <- left_join(r, n, by = "categoria")
  data.frame(variable = v, categoria = r$categoria, n = r$n,
             pct_adopcion = round(100 * r$usa_ia, 1),
             ic_inf = round(100 * r$ci_l, 1),
             ic_sup = round(100 * r$ci_u, 1))
}

vars_adop <- c("area2", "sexo_f", "grupo_edad", "educ_f", "act_f",
               "ingreso_f", "portatil_f", "pc_f", "internet_hogar_f",
               "freq2", "horas_cat", "hab_nsol_g")
tab_adop <- bind_rows(lapply(vars_adop, adopcion_por))
print(tab_adop, row.names = FALSE)
write.csv2(tab_adop, file.path(out, "03_adopcion_por_caracteristica.csv"),
           row.names = FALSE)

# por departamento, con el numero de usuarias de IA en cada uno
adop_dep <- adopcion_por("depto_f") %>%
  mutate(categoria = as.integer(categoria)) %>%
  arrange(desc(pct_adopcion))
n_ia_dep <- bu %>% count(departamento, name = "n_usuarias_ia")
adop_dep <- left_join(adop_dep, n_ia_dep,
                      by = c("categoria" = "departamento")) %>%
  mutate(flag = case_when(n_usuarias_ia < 30  ~ "muy bajo (<30)",
                          n_usuarias_ia < 100 ~ "bajo (<100)",
                          TRUE ~ "ok"))
print(as.data.frame(adop_dep), row.names = FALSE)
write.csv2(adop_dep, file.path(out, "04_adopcion_por_departamento.csv"),
           row.names = FALSE)

g_dep <- ggplot(adop_dep, aes(reorder(factor(categoria), pct_adopcion),
                              pct_adopcion)) +
  geom_col(fill = "#2C6E9B") +
  geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), width = 0.3,
                colour = "grey30") +
  coord_flip() +
  labs(x = "Codigo de departamento", y = "% que usa IA (IC 95 %)",
       title = "Adopcion de IA entre usuarias de internet",
       subtitle = "Segun departamento; IC con diseno aproximado") +
  theme_minimal()
ggsave(file.path(out, "g1_adopcion_departamento.png"), g_dep,
       width = 7, height = 8, dpi = 150)

g_edad <- ggplot(filter(tab_adop, variable == "grupo_edad"),
                 aes(categoria, pct_adopcion)) +
  geom_col(fill = "#2C6E9B") +
  geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), width = 0.3) +
  labs(x = "Grupo de edad", y = "% que usa IA",
       title = "Adopcion de IA por grupo de edad") +
  theme_minimal()
ggsave(file.path(out, "g2_adopcion_edad.png"), g_edad,
       width = 7, height = 4, dpi = 150)


# 3. Usuarias frente a no usuarias ---------------------------

cat("\n==== 3. USUARIAS vs NO USUARIAS ====\n")

bi$w_norm <- bi$factor_expansion / mean(bi$factor_expansion)

vars_asoc <- c(vars_adop, "depto_f")
v_adop <- data.frame(
  variable = vars_asoc,
  V_cramer = sapply(vars_asoc, function(v)
    round(cramer_v(bi[[v]], bi$usa_ia, bi$w_norm), 3)),
  row.names = NULL) %>% arrange(desc(V_cramer))
cat("Asociacion (V de Cramer) de cada variable con usar IA:\n")
print(v_adop, row.names = FALSE)
write.csv2(v_adop, file.path(out, "05_asociacion_con_adopcion.csv"),
           row.names = FALSE)

# composicion (% columna ponderado)
comparar <- function(v) {
  tb <- prop.table(xtabs(bi$factor_expansion ~ bi[[v]] + bi$usa_ia), 2)
  data.frame(variable = v, categoria = rownames(tb),
             pct_no_usa = round(100 * tb[, "0"], 1),
             pct_usa = round(100 * tb[, "1"], 1), row.names = NULL)
}
comp <- bind_rows(lapply(c("grupo_edad", "area2", "sexo_f", "educ_f",
                           "act_f", "portatil_f", "hab_nsol_g"), comparar))
cat("\nComposicion de no usuarias vs usuarias (% columna):\n")
print(comp, row.names = FALSE)
write.csv2(comp, file.path(out, "06_composicion_usuarias_vs_no.csv"),
           row.names = FALSE)


# 4. Razones de no uso ---------------------------------------

cat("\n==== 4. RAZONES DE NO USO ====\n")

# codigos del diccionario (iv11cr1c1)
RAZONES_NO_USO <- c("1" = "No sabe que es la IA",
                    "2" = "No la considera necesaria",
                    "3" = "Muy costoso",
                    "4" = "No sabe utilizar herramientas de IA",
                    "5" = "No le tienen permitido",
                    "6" = "Alguien mas las utiliza por la persona",
                    "7" = "Aprende mas cuando no las utiliza",
                    "8" = "Sin datos, informacion o herramientas",
                    "9" = "Temor a perdida de empleo u oficio",
                    "10" = "Limitacion fisica o mental")
razon_no <- svymean(~factor(razon_no_uso_ia), dis_n, na.rm = TRUE)
rn <- data.frame(codigo = sub("factor\\(razon_no_uso_ia\\)", "",
                              names(coef(razon_no))),
                 pct = round(100 * coef(razon_no), 1), row.names = NULL)
rn$razon <- RAZONES_NO_USO[rn$codigo]
print(rn, row.names = FALSE)
write.csv2(rn, file.path(out, "07_razones_no_uso.csv"), row.names = FALSE)

# razon 1 ("no sabe que es la IA") por subgrupo
razon_sub <- function(v) {
  r <- svyby(~no_sabe, as.formula(paste0("~", v)), dis_n, svymean,
             vartype = "ci", na.rm = TRUE)
  data.frame(variable = v, categoria = as.character(r[[1]]),
             pct_codigo1 = round(100 * r$no_sabe, 1),
             ic_inf = round(100 * r$ci_l, 1),
             ic_sup = round(100 * r$ci_u, 1))
}
rz <- bind_rows(lapply(c("grupo_edad", "area2", "educ_f"), razon_sub))
cat("\n% de no usuarias que no saben que es la IA, por grupo:\n")
print(rz, row.names = FALSE)
write.csv2(rz, file.path(out, "08_razon_codigo1_por_grupo.csv"),
           row.names = FALSE)


# 5. Descriptivos de las usuarias de IA ----------------------

cat("\n==== 5. DESCRIPTIVOS DE USUARIAS DE IA ====\n")

desc_cat <- function(v) {
  bu %>%
    mutate(categoria = as.character(.data[[v]])) %>%
    group_by(categoria) %>%
    summarise(n = n(), peso = sum(factor_expansion), .groups = "drop") %>%
    mutate(variable = v, pct_pond = round(100 * peso / sum(peso), 1)) %>%
    dplyr::select(variable, categoria, n, pct_pond)
}
vars_desc <- c("grupo_edad", "sexo_f", "area2", "educ_f", "act_f",
               "ingreso_f", "portatil_f", "pc_f", "internet_hogar_f",
               "freq2", "horas_cat", "hab_nsol_g")
descr <- bind_rows(lapply(vars_desc, desc_cat))
print(descr, row.names = FALSE)
write.csv2(descr, file.path(out, "09_descriptivos_usuarias_ia.csv"),
           row.names = FALSE)
cat("\nCategorias con n < 50 (candidatas a colapsar):\n")
print(filter(descr, n < 50), row.names = FALSE)

cat("\nEdad de las usuarias de IA (cuantiles ponderados):\n")
print(svyquantile(~edad, dis_u, c(.1, .25, .5, .75, .9)))
cat("\nHabilidades digitales (sin las 3 afines a software): numero de 10 que sabe hacer (% pond.):\n")
print(round(100 * prop.table(xtabs(factor_expansion ~ hab_nsol,
                                   data = bu)), 1))

g_hab <- bi %>%
  group_by(usa_ia, hab_nsol) %>%
  summarise(w = sum(factor_expansion), .groups = "drop") %>%
  group_by(usa_ia) %>% mutate(p = w / sum(w)) %>%
  ggplot(aes(hab_nsol, p,
             fill = factor(usa_ia, labels = c("No usa IA", "Usa IA")))) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = percent) +
  labs(x = "Numero de habilidades que sabe hacer (de 10, sin las afines a software)",
       y = "% ponderado", fill = NULL,
       title = "Habilidades digitales: usuarias vs no usuarias") +
  theme_minimal()
ggsave(file.path(out, "g3_habilidades.png"), g_hab,
       width = 8, height = 4.5, dpi = 150)


# 6. Verificacion contra el boletin del DANE -----------------

cat("\n==== 6. VERIFICACION vs BOLETIN DANE ====\n")

adop_area <- filter(tab_adop, variable == "area2")
adop_bog  <- filter(adop_dep, categoria == 11)
adop_hui  <- filter(adop_dep, categoria == 41)

verif <- data.frame(
  indicador = c("Adopcion total", "Cabeceras", "CP y rural disperso",
                "Bogota D.C.", "Huila",
                "No usa: no sabe que es la IA",
                "No usa: no la considera necesaria"),
  boletin = c(18.0, 20.4, 8.1, 25.2, 3.4, 46.5, 32.0),
  calculado = c(round(100 * coef(tot), 1),
                adop_area$pct_adopcion[adop_area$categoria == "Cabecera"],
                adop_area$pct_adopcion[grepl("Centros",
                                             adop_area$categoria)],
                adop_bog$pct_adopcion, adop_hui$pct_adopcion,
                rn$pct[rn$codigo == "1"], rn$pct[rn$codigo == "2"])
)
verif$diferencia <- round(verif$calculado - verif$boletin, 1)
print(verif, row.names = FALSE)
write.csv2(verif, file.path(out, "10_verificacion_boletin.csv"),
           row.names = FALSE)
cat("(diferencias de 0,1-0,2 puntos o menos = procesamiento consistente)\n")
cat("\nResultados en:", normalizePath(out), "\n")
