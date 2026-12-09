# ============================================================
# FIGURA PARA LA PRESENTACION - Plano del ACM (solo activas)
# ------------------------------------------------------------
# Archivo a adjuntar: base_internet.rds (salida de la etapa 1)
# Salida: figuras/fig_acm_activas.png
# Que dibuja:
#   - las 8 categorias activas (Si/No de las 4 finalidades)
#   - los 15 patrones observados, con tamano proporcional a su
#     porcentaje ponderado, rotulados como consultas-academico-
#     multimedia-software (1 = usa, 0 = no usa)
# El eje 1 se orienta para que crezca con el numero de finalidades.
# ESTADO: no se ha ejecutado con los datos reales. Si falla, copia el
# mensaje de error completo.
# ============================================================

library(FactoMineR)
library(ggplot2)

IND4 <- c("ia_consultas", "ia_academico_laboral",
          "ia_multimedia", "ia_software")

cat("Selecciona base_internet.rds\n")
bi <- readRDS(file.choose())
bu <- bi[bi$usa_ia == 1, ]
w  <- bu$factor_expansion

niv <- function(v, nm)
  factor(ifelse(v == 1, paste0(nm, "_Si"), paste0(nm, "_No")),
         levels = c(paste0(nm, "_No"), paste0(nm, "_Si")))

acm_df <- data.frame(
  consultas  = niv(bu$ia_consultas, "consultas"),
  academico  = niv(bu$ia_academico_laboral, "academico"),
  multimedia = niv(bu$ia_multimedia, "multimedia"),
  software   = niv(bu$ia_software, "software")
)

acm <- MCA(acm_df, ncp = 2, row.w = w / mean(w), graph = FALSE)

# orientar el eje 1: que crezca con el numero de finalidades
usos <- rowSums(bu[IND4])
s <- if (cor(acm$ind$coord[, 1], usos) < 0) -1 else 1

cat_c <- data.frame(etiqueta = rownames(acm$var$coord),
                    d1 = s * acm$var$coord[, 1],
                    d2 = acm$var$coord[, 2], row.names = NULL)

# patrones: una coordenada por patron distinto
pat <- do.call(paste0, bu[IND4])
uno <- !duplicated(pat)
pat_c <- data.frame(etiqueta = pat[uno],
                    d1 = s * acm$ind$coord[uno, 1],
                    d2 = acm$ind$coord[uno, 2], row.names = NULL)
pct_pat <- tapply(w, pat, sum)
pat_c$pct <- 100 * as.numeric(pct_pat[pat_c$etiqueta]) / sum(w)

# rotulos: ggrepel si esta instalado, si no geom_text
rotulo <- if (requireNamespace("ggrepel", quietly = TRUE)) {
  function(d, ...) ggrepel::geom_text_repel(data = d, aes(d1, d2, label = etiqueta),
                                            max.overlaps = Inf, ...)
} else {
  function(d, ...) geom_text(data = d, aes(d1, d2, label = etiqueta), vjust = -0.9, ...)
}

g <- ggplot() +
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

dir.create("figuras", showWarnings = FALSE)
ggsave("figuras/fig_acm_activas.png", g, width = 8, height = 5.5,
       dpi = 200, bg = "transparent")
cat("Listo: figuras/fig_acm_activas.png\n")
