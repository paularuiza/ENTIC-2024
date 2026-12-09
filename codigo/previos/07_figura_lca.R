# ============================================================
# FIGURA PARA LA PRESENTACION - Clases latentes (C = 2, con pesos)
# ------------------------------------------------------------
# Archivo a adjuntar: base_internet.rds (salida de la etapa 1)
# Salida: figuras/fig_lca_clases.png
# Usa el MISMO EM ponderado del script 04 (misma funcion, mismo
# numero de inicios y misma semilla), asi que las probabilidades
# deben coincidir con la tabla de la diapositiva 16:
#   Amplio 27,4 %: 0,96  0,98  0,99  0,40
#   Basico 72,6 %: 0,88  0,74  0,23  0,05
# ESTADO: no se ha ejecutado con los datos reales (sin R en mi
# entorno). Si falla o los numeros no coinciden, copia la salida.
# ============================================================

library(ggplot2)

IND4 <- c("ia_consultas", "ia_academico_laboral",
          "ia_multimedia", "ia_software")
ETIQ <- c("Consultas", "Académico\no laboral", "Multimedia", "Software")
K      <- 2
NREP   <- 20
SEMILLA <- 2024

# ---- EM para indicadores binarios sobre la tabla de patrones ----
# (copiado del script 04_perfiles_acm_lca.R)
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

# ---- Datos ----
cat("Selecciona base_internet.rds\n")
bi <- readRDS(file.choose())
bu <- bi[bi$usa_ia == 1, ]
stopifnot(!anyNA(bu[IND4]))

pat   <- do.call(paste0, bu[IND4])
w_pat <- tapply(bu$factor_expansion, pat, sum)
P <- t(sapply(strsplit(names(w_pat), ""), as.integer))
colnames(P) <- IND4

# misma escala de pesos que el script 04 (n efectivo de Kish)
w <- bu$factor_expansion
n_ef <- round(nrow(bu) / (nrow(bu) * sum(w^2) / sum(w)^2))
cnt_w <- as.numeric(w_pat) / sum(w_pat) * n_ef

r <- lca_em(P, cnt_w, K, NREP, seed = SEMILLA)
ord <- order(-rowSums(r$theta))           # 1 = clase de mayor amplitud
th  <- r$theta[ord, , drop = FALSE]
pi_k <- r$pi[ord]

nombres <- c("Amplio", "Básico")
resumen <- data.frame(clase = nombres, tamano_pct = round(100 * pi_k, 1),
                      round(th, 2))
names(resumen)[3:6] <- IND4
cat("\nProbabilidad de cada uso por clase (con pesos):\n")
print(resumen, row.names = FALSE)
cat("Optimo hallado en", round(100 * r$prop_max), "% de los inicios\n")

# ---- Figura ----
coma <- function(x) format(round(x, 2), nsmall = 2, decimal.mark = ",")
etq_clase <- paste0(nombres, " (",
                    format(round(100 * pi_k, 1), decimal.mark = ","), " %)")
d <- data.frame(
  clase = factor(rep(etq_clase, times = 4), levels = etq_clase),
  finalidad = factor(rep(ETIQ, each = K), levels = ETIQ),
  prob = as.vector(th)
)

g <- ggplot(d, aes(finalidad, prob, fill = clase)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = coma(prob)),
            position = position_dodge(width = 0.8), vjust = -0.4, size = 4) +
  scale_fill_manual(values = c("#0f766e", "#c2570c"), name = NULL) +
  scale_y_continuous(limits = c(0, 1.1), breaks = seq(0, 1, 0.2),
                     labels = function(x) format(x, decimal.mark = ",")) +
  labs(x = NULL, y = "Probabilidad de usar la finalidad") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top", panel.grid.major.x = element_blank())

dir.create("figuras", showWarnings = FALSE)
ggsave("figuras/fig_lca_clases.png", g, width = 7.2, height = 4.2,
       dpi = 200, bg = "transparent")
cat("Listo: figuras/fig_lca_clases.png\n")
