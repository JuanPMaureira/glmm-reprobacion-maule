# Diagnóstico de los modelos. Paquetes: lme4, DHARMa, pROC, performance.
# Ejecutar desde la raíz del proyecto, después de 02_modelos.R. Código escrito con ayuda de IA.
suppressMessages({library(lme4); library(DHARMa); library(pROC); library(performance)})
datos <- readRDS("datos/analisis_maule_2025.rds")
datos$asis10 <- (datos$asistencia - 90) / 10
m <- readRDS("resultados/modelos.rds")
set.seed(2026)

cat("== AUC dentro de la muestra (optimista) ==\n")
auc1 <- function(p) as.numeric(auc(roc(datos$reprueba, p, levels = c(0, 1), direction = "<")))
res_auc <- data.frame(
  modelo = c("glm2", "g2 solo efectos fijos", "g2 con efecto de establecimiento", "g4 con efecto de establecimiento"),
  AUC = c(auc1(fitted(m$glm2)), auc1(predict(m$g2, re.form = NA, type = "response")),
          auc1(fitted(m$g2)), auc1(fitted(m$g4))))
write.csv(res_auc, "resultados/auc.csv", row.names = FALSE)
print(res_auc, row.names = FALSE, digits = 3)

cat("\n== Colinealidad (g2) ==\n"); print(check_collinearity(m$g2))
cat("\n== R2 de Nakagawa (g2) ==\n"); print(r2_nakagawa(m$g2))

cat("\n== Residuos simulados DHARMa (g2) ==\n")
# Por defecto DHARMa simula condicionando en los efectos aleatorios estimados ("conditional").
# Agregados por establecimiento eso produce una falla artificial; se usan efectos aleatorios nuevos.
sim <- simulateResiduals(m$g2, n = 250, simulateREs = "unconditional")
png("resultados/dharma_g2.png", 1600, 800, res = 150); plot(sim); dev.off()
print(testUniformity(sim, plot = FALSE))
sim_g <- recalculateResiduals(sim, group = datos$rbd)
png("resultados/dharma_g2_establecimiento.png", 1600, 800, res = 150); plot(sim_g); dev.off()
print(testUniformity(sim_g, plot = FALSE))
print(testDispersion(sim_g, plot = FALSE))
print(testOutliers(sim_g, plot = FALSE, type = "bootstrap"))

# Normalidad de los efectos aleatorios predichos y efectos por establecimiento
re <- ranef(m$g2, condVar = TRUE)$rbd
u <- re[, 1]; se <- sqrt(attr(re, "postVar")[1, 1, ])
png("resultados/efectos_aleatorios.png", 1600, 800, res = 150)
par(mfrow = c(1, 2))
qqnorm(u, main = "Efectos aleatorios predichos", xlab = "Cuantil normal", ylab = "Efecto"); qqline(u)
o <- order(u)
plot(u[o], seq_along(o), xlim = range(u - 1.96 * se, u + 1.96 * se), pch = 16, cex = 0.5,
     xlab = "Efecto (log-odds)", ylab = "Establecimiento ordenado", main = "Intervalos al 95 %")
segments(u[o] - 1.96 * se[o], seq_along(o), u[o] + 1.96 * se[o], seq_along(o)); abline(v = 0, lty = 2)
dev.off()
cat("\nEstablecimientos con intervalo sobre 0:", sum(u - 1.96 * se > 0),
    "| bajo 0:", sum(u + 1.96 * se < 0), "de", length(u), "\n")

# Forma de la relación con asistencia: observado frente a ajustado por tramos (g4)
tramo <- cut(datos$asistencia, c(-1, 50, 60, 70, 75, 80, 85, 90, 95, 100))
lin <- data.frame(tramo = levels(tramo), n = c(table(tramo)),
                  observado = c(tapply(datos$reprueba, tramo, mean)),
                  ajustado = c(tapply(fitted(m$g4), tramo, mean)))
write.csv(lin, "resultados/asistencia_tramos.csv", row.names = FALSE)
cat("\n== Asistencia: observado y ajustado por tramo (g4) ==\n"); print(lin, row.names = FALSE, digits = 3)
