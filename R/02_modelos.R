# Ajuste de GLM y GLMM logísticos. Paquetes: lme4, MASS, nlme. Ejecutar desde la raíz del proyecto.
# Código escrito con ayuda de IA.
suppressMessages(library(lme4))
dir.create("resultados", showWarnings = FALSE)
datos <- readRDS("datos/analisis_maule_2025.rds")
datos$asis10 <- (datos$asistencia - 90) / 10   # cambio de 10 puntos, centrado en 90 %
ctrl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
ajustar <- function(f, ...) glmer(f, data = datos, family = binomial, control = ctrl, ...)

f_est <- reprueba ~ sexo + grado + sobreedad
f_rur <- update(f_est, . ~ . + modalidad + dependencia + ruralidad)   # M2: con ruralidad (solo para la selección)
f_com <- update(f_rur, . ~ . - ruralidad)                             # M2': modelo final, sin ruralidad

glm0 <- glm(reprueba ~ 1, family = binomial, data = datos)
glm2 <- glm(f_com, family = binomial, data = datos)
g0 <- ajustar(reprueba ~ 1 + (1 | rbd))
g1 <- ajustar(update(f_est, . ~ . + (1 | rbd)))
g2r <- ajustar(update(f_rur, . ~ . + (1 | rbd)))
g2 <- ajustar(update(f_com, . ~ . + (1 | rbd)))
g3 <- ajustar(update(f_com, . ~ . + (1 + sexo | rbd)))
g4 <- ajustar(update(f_com, . ~ . + asis10 + (1 | rbd)))
g2_agq <- ajustar(formula(g2), nAGQ = 15)

modelos <- list(glm0 = glm0, glm2 = glm2, g0 = g0, g1 = g1, g2r = g2r, g2 = g2, g3 = g3, g4 = g4, g2_agq = g2_agq)
saveRDS(modelos, "resultados/modelos.rds")

cat("== Convergencia ==\n")
for (n in c("g0", "g1", "g2r", "g2", "g3", "g4", "g2_agq")) {
  m <- modelos[[n]]
  msg <- m@optinfo$conv$lme4$messages
  cat(n, "| singular:", isSingular(m), "|", if (is.null(msg)) "sin advertencias" else paste(msg, collapse = "; "), "\n")
}

# Criterios de información (g4 incluye una variable ligada a la regla de promoción)
comp <- data.frame(modelo = c("glm0", "glm2", "g0", "g1", "g2r", "g2", "g3", "g4"))
comp$gl <- sapply(comp$modelo, function(n) attr(logLik(modelos[[n]]), "df"))
comp$logLik <- sapply(comp$modelo, function(n) as.numeric(logLik(modelos[[n]])))
comp$AIC <- sapply(comp$modelo, function(n) AIC(modelos[[n]]))
comp$BIC <- sapply(comp$modelo, function(n) BIC(modelos[[n]]))
write.csv(comp, "resultados/comparacion_modelos.csv", row.names = FALSE)
cat("\n== Comparación ==\n"); print(comp, row.names = FALSE, digits = 7)

# Razón de verosimilitud; en componentes de varianza se usan mezclas chi-cuadrado
est <- function(a, b) as.numeric(2 * (logLik(b) - logLik(a)))
s1 <- est(glm0, g0); s2 <- est(glm2, g2); s3 <- est(g2, g3)
cat("\n== H0: varianza del intercepto = 0 ==\n")
cat("Modelo nulo: LR =", round(s1, 1), "p =", format.pval(0.5 * pchisq(s1, 1, lower.tail = FALSE)), "\n")
cat("Con covariables: LR =", round(s2, 1), "p =", format.pval(0.5 * pchisq(s2, 1, lower.tail = FALSE)), "\n")
cat("H0: sin pendiente aleatoria de sexo: LR =", round(s3, 2), "p =",
    format.pval(0.5 * (pchisq(s3, 1, lower.tail = FALSE) + pchisq(s3, 2, lower.tail = FALSE))), "\n")
cat("\n== Modelos anidados ==\n"); print(anova(g0, g1, g2r, g4))
cat("\n== LRT por término en M2 (con ruralidad): la ruralidad no aporta y se excluye ==\n"); print(drop1(g2r, test = "Chisq"))
cat("\n== M2' (sin ruralidad) frente a M2 ==\n"); print(anova(g2, g2r))

# Varianza entre establecimientos, ICC latente y median odds ratio
var_int <- function(m) as.numeric(VarCorr(m)$rbd[1, 1])
het <- data.frame(modelo = c("g0", "g1", "g2", "g4", "g2_agq"))
het$varianza <- sapply(het$modelo, function(n) var_int(modelos[[n]]))
het$ICC <- het$varianza / (het$varianza + pi^2 / 3)
het$MOR <- exp(sqrt(2 * het$varianza) * qnorm(0.75))
write.csv(het, "resultados/heterogeneidad.csv", row.names = FALSE)
cat("\n== Heterogeneidad ==\n"); print(het, row.names = FALSE, digits = 4)
cat("\n== Matriz de efectos aleatorios de g3 ==\n"); print(VarCorr(g3))

# Odds ratios con intervalos de Wald al 95 %
tabla_or <- function(m, nombre) {
  co <- coef(summary(m))
  data.frame(modelo = nombre, termino = rownames(co), OR = exp(co[, 1]),
             inf = exp(co[, 1] - 1.96 * co[, 2]), sup = exp(co[, 1] + 1.96 * co[, 2]),
             ee_beta = co[, 2], p = co[, 4], row.names = NULL)
}
ors <- rbind(tabla_or(glm2, "glm2"), tabla_or(g2, "g2"), tabla_or(g2_agq, "g2_agq"), tabla_or(g4, "g4"))
write.csv(ors, "resultados/odds_ratios.csv", row.names = FALSE)
cat("\n== Odds ratios ==\n"); print(format(ors, digits = 3), row.names = FALSE)

# Comparación de métodos de estimación en el modelo nulo
suppressMessages({library(MASS); library(nlme)})
pql <- glmmPQL(reprueba ~ 1, random = ~ 1 | rbd, family = binomial, data = datos, verbose = FALSE, niter = 50)
agq <- lme4::glmer(reprueba ~ 1 + (1 | rbd), data = datos, family = binomial, nAGQ = 25, control = ctrl)
met <- data.frame(
  metodo = c("PQL", "Laplace", "Cuadratura adaptativa (25)"),
  beta0 = c(nlme::fixef(pql)[1], lme4::fixef(g0)[1], lme4::fixef(agq)[1]),
  varianza = c(as.numeric(nlme::VarCorr(pql)[1, 1]), var_int(g0),
               as.numeric(lme4::VarCorr(agq)$rbd[1, 1])))
write.csv(met, "resultados/metodos_estimacion.csv", row.names = FALSE)
cat("\n== Métodos de estimación (modelo nulo) ==\n"); print(met, row.names = FALSE, digits = 4)
