# ============================================================
# ETAPA 3 - Descriptivo de los usos de IA (Objetivo 2)
# ------------------------------------------------------------
# Archivo a adjuntar (salida de la etapa 1; se elige en una
# ventana con file.choose()):
#   - base_internet.rds  (o base_internet.csv)
# Salida: resultados/03_usos/
# ============================================================

# Si falta algun paquete: install.packages(c("dplyr", "ggplot2", "survey"))
library(dplyr)
library(ggplot2)
library(survey)

IND4 <- c("ia_consultas", "ia_academico_laboral",
          "ia_multimedia", "ia_software")

out <- "resultados/03_usos"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# ---- ARCHIVO 1 DE 1 ------------------------------------------
# >>> SUBIR AQUI: base_internet.rds  (carpeta datos_procesados/,
#     generada por 01_preparacion_datos.R)
# Se abre una ventana: busca y elige ese archivo (mejor .rds que .csv).
cat("Selecciona base_internet.rds\n")
RUTA_INTERNET <- file.choose()
bi <- if (grepl("\\.rds$", RUTA_INTERNET, ignore.case = TRUE))
  readRDS(RUTA_INTERNET) else
  read.csv2(RUTA_INTERNET, na.strings = c("", "NA"), check.names = FALSE)

# Diseno aproximado (variables de la etapa 1); la subpoblacion de usuarias
# se toma con subset() para que la varianza sea correcta.
options(survey.lonely.psu = "adjust")
dis   <- svydesign(ids = ~psu_aprox, strata = ~estrato_aprox,
                   weights = ~factor_expansion, data = bi, nest = TRUE)
dis_u <- subset(dis, usa_ia == 1)
bu    <- subset(bi, usa_ia == 1)
w     <- bu$factor_expansion
cat("Usuarias de IA:", nrow(bu), "\n")


# 1. Finalidades (marginales) --------------------------------

cat("\n==== 1. FINALIDADES DE USO ====\n")

m  <- svymean(~ia_consultas + ia_academico_laboral +
                ia_multimedia + ia_software, dis_u)
ic <- confint(m)
marg <- data.frame(
  indicador   = IND4,
  pct_muestra = round(100 * colMeans(bu[, IND4]), 1),
  pct_pond    = round(100 * coef(m), 1),
  ic_inf      = round(100 * ic[, 1], 1),
  ic_sup      = round(100 * ic[, 2], 1),
  boletin     = c(90.4, 80.7, 43.9, 14.9),
  row.names   = NULL
)
marg$diferencia <- round(marg$pct_pond - marg$boletin, 1)
print(marg, row.names = FALSE)
write.csv2(marg, file.path(out, "01_marginales.csv"), row.names = FALSE)
cat("Suma de los porcentajes ponderados (boletin: 229,9 %):",
    sum(marg$pct_pond), "\n")


# 2. Los 16 patrones posibles --------------------------------

cat("\n==== 2. PATRONES DE USO ====\n")

bu$patron <- do.call(paste0, bu[, IND4])
todos <- expand.grid(ia_consultas = 0:1, ia_academico_laboral = 0:1,
                     ia_multimedia = 0:1, ia_software = 0:1)
todos$patron <- do.call(paste0, todos)

tab_pat <- bu %>%
  group_by(patron) %>%
  summarise(n = n(), peso = sum(factor_expansion), .groups = "drop") %>%
  right_join(todos, by = "patron") %>%
  mutate(n = coalesce(n, 0L), peso = coalesce(peso, 0),
         pct_muestra = round(100 * n / sum(n), 2),
         pct_pond    = round(100 * peso / sum(peso), 2),
         n_usos      = ia_consultas + ia_academico_laboral +
           ia_multimedia + ia_software) %>%
  arrange(desc(n)) %>%
  dplyr::select(patron, ia_consultas, ia_academico_laboral,
                ia_multimedia, ia_software, n_usos, n,
                pct_muestra, pct_pond)
print(as.data.frame(tab_pat), row.names = FALSE)
write.csv2(tab_pat, file.path(out, "02_patrones.csv"), row.names = FALSE)
cat("\nPatrones con n < 30:", sum(tab_pat$n < 30),
    "| celdas vacias:", sum(tab_pat$n == 0), "\n")

g_pat <- tab_pat %>% filter(n > 0) %>%
  ggplot(aes(reorder(patron, pct_muestra), pct_muestra)) +
  geom_col(fill = "#2C6E9B") + coord_flip() +
  labs(x = "Patron (consultas-academico-multimedia-software)",
       y = "% de la muestra", title = "Patrones de uso observados") +
  theme_minimal()
ggsave(file.path(out, "g1_patrones.png"), g_pat,
       width = 7, height = 5, dpi = 150)


# 3. Numero de finalidades -----------------------------------

cat("\n==== 3. NUMERO DE FINALIDADES ====\n")

tab_nusos <- bu %>%
  group_by(numero_usos) %>%
  summarise(n = n(), peso = sum(factor_expansion), .groups = "drop") %>%
  mutate(pct_muestra = round(100 * n / sum(n), 2),
         pct_pond    = round(100 * peso / sum(peso), 2)) %>%
  dplyr::select(-peso)
print(as.data.frame(tab_nusos), row.names = FALSE)
write.csv2(tab_nusos, file.path(out, "03_numero_usos.csv"),
           row.names = FALSE)
cat("Numero medio de finalidades (ponderado):",
    round(weighted.mean(bu$numero_usos, w), 2), "\n")


# 4. Razon principal de uso ----------------------------------

cat("\n==== 4. RAZON PRINCIPAL DE USO ====\n")

# codigos del diccionario (iv11br1c1)
RAZONES_USO <- c("1" = "Ahorrar tiempo", "2" = "Reducir errores",
                 "3" = "Apoyar la toma de decisiones",
                 "4" = "Automatizar tareas repetitivas")
razon <- svymean(~factor(razon_uso_ia), dis_u)
ic_r  <- confint(razon)
tab_razon <- data.frame(
  codigo   = sub("factor\\(razon_uso_ia\\)", "", names(coef(razon))),
  pct_pond = round(100 * coef(razon), 1),
  ic_inf   = round(100 * ic_r[, 1], 1),
  ic_sup   = round(100 * ic_r[, 2], 1),
  row.names = NULL)
tab_razon$razon   <- RAZONES_USO[tab_razon$codigo]
tab_razon$boletin <- c(49.5, NA, NA, NA)
print(tab_razon, row.names = FALSE)
write.csv2(tab_razon, file.path(out, "04_razon_principal.csv"),
           row.names = FALSE)
cat("(boletin DANE: ahorrar tiempo = 49,5 %)\n")

cat("\nRazon principal x numero de finalidades (% fila, ponderado):\n")
tab_rz_n <- round(100 * prop.table(
  xtabs(w ~ razon_uso_ia + numero_usos, data = bu), 1), 1)
print(tab_rz_n)
df_rz <- as.data.frame.matrix(tab_rz_n)
df_rz <- cbind(razon_uso_ia = rownames(df_rz), df_rz)
write.csv2(df_rz, file.path(out, "05_razon_x_numero_usos.csv"),
           row.names = FALSE)

cat("\nResultados en:", normalizePath(out), "\n")
