# Simulación: recuperación de parámetros en un GLMM logístico con intercepto aleatorio.
# Compara GLM ingenuo, PQL, Laplace y cuadratura adaptativa. Paquetes: lme4, MASS, nlme.
# Ejecutar desde la raíz del proyecto. Código escrito con ayuda de IA.
suppressMessages({library(lme4); library(MASS); library(nlme)})
dir.create("resultados", showWarnings = FALSE)
beta <- c(-3.5, 0.5); sigma2 <- 1; J <- 100
escenarios <- data.frame(tam = c(10, 100), R = c(100, 50))
ctrl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
set.seed(2026)
filas <- list()
for (e in seq_len(nrow(escenarios))) {
  n <- escenarios$tam[e]
  for (r in seq_len(escenarios$R[e])) {
    g <- rep(seq_len(J), each = n)
    x <- rbinom(J * n, 1, 0.5)
    y <- rbinom(J * n, 1, plogis(beta[1] + beta[2] * x + rnorm(J, 0, sqrt(sigma2))[g]))
    d <- data.frame(y = y, x = x, g = factor(g))
    ajuste <- list(
      GLM = function() { m <- glm(y ~ x, binomial, d); c(coef(m), NA) },
      PQL = function() { m <- glmmPQL(y ~ x, random = ~ 1 | g, family = binomial, data = d, verbose = FALSE)
                         c(nlme::fixef(m), as.numeric(nlme::VarCorr(m)[1, 1])) },
      Laplace = function() { m <- glmer(y ~ x + (1 | g), d, binomial, control = ctrl)
                             c(lme4::fixef(m), as.numeric(lme4::VarCorr(m)$g[1, 1])) },
      AGQ10 = function() { m <- glmer(y ~ x + (1 | g), d, binomial, nAGQ = 10, control = ctrl)
                           c(lme4::fixef(m), as.numeric(lme4::VarCorr(m)$g[1, 1])) })
    for (nm in names(ajuste)) {
      est <- try(suppressWarnings(ajuste[[nm]]()), silent = TRUE)
      if (!inherits(est, "try-error"))
        filas[[length(filas) + 1]] <- data.frame(tam = n, rep = r, metodo = nm,
                                                 beta0 = est[1], beta1 = est[2], sigma2 = est[3])
    }
  }
  cat("Escenario con", n, "estudiantes por establecimiento terminado\n")
}
sim <- do.call(rbind, filas)
write.csv(sim, "resultados/simulacion.csv", row.names = FALSE)
resumen <- aggregate(cbind(beta0, beta1, sigma2) ~ tam + metodo, sim, mean, na.action = na.pass)
print(resumen, digits = 3)
