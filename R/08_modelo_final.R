# Modelo final de la presentación (M2 sin ruralidad): selección, enlace, estimación, supuestos y asistencia.
# Paquetes: lme4, DHARMa, performance. Ejecutar desde la raíz del proyecto, después de 02_modelos.R.
# Los resultados quedan en resultados/final_*; no reemplaza los archivos que usa el informe.
# Código escrito con ayuda de IA.
suppressMessages({library(lme4); library(DHARMa); library(performance)})
datos <- readRDS("datos/analisis_maule_2025.rds")
m <- readRDS("resultados/modelos.rds")
ctrl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
set.seed(2026)

# ---- Modelo final y alternativas ----
f_fijo <- reprueba ~ sexo + grado + sobreedad + modalidad + dependencia
f_fin  <- update(f_fijo, . ~ . + (1 | rbd))
glm_f  <- glm(f_fijo, family = binomial, data = datos)
gf_lap <- glmer(f_fin, data = datos, family = binomial, control = ctrl)
gf     <- glmer(f_fin, data = datos, family = binomial, control = ctrl, nAGQ = 15)
gf_pro <- glmer(f_fin, data = datos, family = binomial(link = "probit"), control = ctrl)
gf_clo <- glmer(f_fin, data = datos, family = binomial(link = "cloglog"), control = ctrl)
gf_pen <- glmer(update(f_fijo, . ~ . + (1 + sexo | rbd)), data = datos, family = binomial, control = ctrl)

# ---- Comparación de modelos ----
mods <- list(glm0 = m$glm0, glm_f = glm_f, g0 = m$g0, g1 = m$g1, g2 = m$g2r, gf = gf_lap, gf_pen = gf_pen)
comp <- data.frame(modelo = names(mods),
                   gl = sapply(mods, function(x) attr(logLik(x), "df")),
                   logLik = sapply(mods, function(x) as.numeric(logLik(x))),
                   AIC = sapply(mods, AIC), BIC = sapply(mods, BIC))
write.csv(comp, "resultados/final_comparacion.csv", row.names = FALSE)
print(comp, row.names = FALSE, digits = 8)

# LRT por término en M2 (con ruralidad): justifica sacar ruralidad
d1 <- drop1(m$g2r, test = "Chisq")
d1 <- data.frame(termino = rownames(d1)[-1], gl = d1$npar[-1], LRT = d1$LRT[-1], p = d1$`Pr(Chi)`[-1])
write.csv(d1, "resultados/final_drop1.csv", row.names = FALSE)
print(d1)

# Función de enlace
enl <- list(logit = gf_lap, probit = gf_pro, cloglog = gf_clo)
enl <- data.frame(enlace = names(enl), logLik = sapply(enl, function(x) as.numeric(logLik(x))),
                  AIC = sapply(enl, AIC), BIC = sapply(enl, BIC))
write.csv(enl, "resultados/final_enlaces.csv", row.names = FALSE)
print(enl, row.names = FALSE, digits = 8)

# Método de estimación del modelo final
v <- function(x) as.numeric(VarCorr(x)$rbd[1, 1])
met <- data.frame(metodo = c("Laplace", "Cuadratura adaptativa (15)"), varianza = c(v(gf_lap), v(gf)),
                  logLik = c(as.numeric(logLik(gf_lap)), as.numeric(logLik(gf))), AIC = c(AIC(gf_lap), AIC(gf)))
write.csv(met, "resultados/final_metodos.csv", row.names = FALSE)
print(met, row.names = FALSE)

# ---- Odds ratios y heterogeneidad ----
tabla_or <- function(x, nombre) {
  co <- coef(summary(x))
  data.frame(modelo = nombre, termino = rownames(co), OR = exp(co[, 1]),
             inf = exp(co[, 1] - 1.96 * co[, 2]), sup = exp(co[, 1] + 1.96 * co[, 2]),
             ee_beta = co[, 2], p = co[, 4], row.names = NULL)
}
write.csv(rbind(tabla_or(glm_f, "glm_f"), tabla_or(gf_lap, "gf_lap"), tabla_or(gf, "gf")),
          "resultados/final_odds_ratios.csv", row.names = FALSE)
het <- data.frame(modelo = c("g0", "g1", "gf_lap", "gf"), varianza = c(v(m$g0), v(m$g1), v(gf_lap), v(gf)))
het$ICC <- het$varianza / (het$varianza + pi^2 / 3)
het$MOR <- exp(sqrt(2 * het$varianza) * qnorm(0.75))
r2 <- r2_nakagawa(gf_lap)
het$R2_marginal <- r2$R2_marginal; het$R2_condicional <- r2$R2_conditional
write.csv(het, "resultados/final_heterogeneidad.csv", row.names = FALSE)
print(het, row.names = FALSE, digits = 4)

# ---- Supuestos ----
sup <- list()
agrega <- function(supuesto, prueba, estadistico, p) sup[[length(sup) + 1]] <<- data.frame(supuesto, prueba, estadistico, p)

# Convergencia y colinealidad
agrega("convergencia", "singular", as.numeric(isSingular(gf)), NA)
agrega("convergencia", "advertencias", length(gf@optinfo$conv$lme4$messages), NA)
vif <- check_collinearity(gf_lap); agrega("colinealidad", "VIF máximo", max(vif$VIF), NA)

# DHARMa con efectos aleatorios nuevos (como en 03_diagnostico.R)
sim <- simulateResiduals(gf_lap, n = 250, simulateREs = "unconditional")
png("resultados/final_dharma.png", 1600, 800, res = 150); plot(sim); dev.off()
agrega("Bernoulli", "KS uniformidad (estudiante)", testUniformity(sim, plot = FALSE)$statistic, testUniformity(sim, plot = FALSE)$p.value)
sim_g <- recalculateResiduals(sim, group = datos$rbd)
png("resultados/final_dharma_establecimiento.png", 1600, 800, res = 150); plot(sim_g); dev.off()
tu <- testUniformity(sim_g, plot = FALSE); td <- testDispersion(sim_g, plot = FALSE)
to <- testOutliers(sim_g, plot = FALSE, type = "bootstrap")
agrega("Bernoulli", "KS uniformidad (establecimiento)", tu$statistic, tu$p.value)
agrega("dispersión", "DHARMa dispersión (establecimiento)", td$statistic, td$p.value)
agrega("atípicos", "DHARMa atípicos (establecimiento)", to$statistic, to$p.value)

# Especificación: interacciones
gi <- glmer(update(f_fin, . ~ . + sexo:grado + sobreedad:grado), data = datos, family = binomial, control = ctrl)
a <- anova(gf_lap, gi)
agrega("especificación", "LRT interacciones sexo:grado y sobreedad:grado", a$Chisq[2], a$`Pr(>Chisq)`[2])
agrega("especificación", "Delta AIC interacciones", AIC(gi) - AIC(gf_lap), NA)
agrega("especificación", "Delta BIC interacciones", BIC(gi) - BIC(gf_lap), NA)

# Efectos aleatorios: gráfico, intervalos
re <- ranef(gf, condVar = TRUE)$rbd
u <- re[, 1]; se <- sqrt(attr(re, "postVar")[1, 1, ])
png("resultados/final_efectos_aleatorios.png", 1600, 800, res = 150)
par(mfrow = c(1, 2))
qqnorm(u, main = "Efectos aleatorios predichos", xlab = "Cuantil normal", ylab = "Efecto"); qqline(u)
o <- order(u)
plot(u[o], seq_along(o), xlim = range(u - 1.96 * se, u + 1.96 * se), pch = 16, cex = 0.5,
     xlab = "Efecto (log-odds)", ylab = "Establecimiento ordenado", main = "Intervalos al 95 %")
segments(u[o] - 1.96 * se[o], seq_along(o), u[o] + 1.96 * se[o], seq_along(o)); abline(v = 0, lty = 2)
dev.off()
# Figura combinada para la presentación: residuos DHARMa por establecimiento y QQ de los efectos aleatorios
png("resultados/final_diagnostico.png", 2100, 700, res = 150)
par(mfrow = c(1, 3))
plotQQunif(sim_g, main = "Residuos DHARMa (QQ uniforme)", testDispersion = FALSE)
plotResiduals(sim_g, main = "Residuos DHARMa vs predicho")
qqnorm(u, main = "Efectos aleatorios predichos (QQ normal)", xlab = "Cuantil normal", ylab = "Efecto"); qqline(u)
dev.off()
agrega("efectos aleatorios", "intervalo sobre 0", sum(u - 1.96 * se > 0), NA)
agrega("efectos aleatorios", "intervalo bajo 0", sum(u + 1.96 * se < 0), NA)

# Normalidad de los efectos aleatorios predichos
sw <- shapiro.test(u)
agrega("normalidad", "Shapiro-Wilk", sw$statistic, sw$p.value)

# Independencia entre efectos aleatorios y covariables (composición del establecimiento)
est <- aggregate(cbind(hombre = sexo == "Hombre", sobre = sobreedad == "Si", tp = modalidad == "TP_artistica",
                       rural = ruralidad == "Rural") ~ rbd, data = datos, FUN = mean)
est$n <- as.numeric(table(datos$rbd)[as.character(est$rbd)])
est$dep <- datos$dependencia[match(est$rbd, datos$rbd)]
est$b <- ranef(gf)$rbd[as.character(est$rbd), 1]
for (k in c("hombre", "sobre", "tp", "rural")) {
  ct <- cor.test(est$b, est[[k]], method = "spearman", exact = FALSE)
  agrega("independencia", paste("Spearman b vs proporción", k), ct$estimate, ct$p.value)
}
ct <- cor.test(est$b, log(est$n), method = "spearman", exact = FALSE)
agrega("independencia", "Spearman b vs log tamaño", ct$estimate, ct$p.value)
kw <- kruskal.test(b ~ dep, data = est)
agrega("independencia", "Kruskal-Wallis b por dependencia", kw$statistic, kw$p.value)

# Efecto contextual de la sobreedad (corrección de Mundlak), en unidades de 10 puntos porcentuales
datos$p_sobre10 <- 10 * ave(as.numeric(datos$sobreedad == "Si"), datos$rbd)
gm <- glmer(update(f_fin, . ~ . + p_sobre10), data = datos, family = binomial, control = ctrl)
am <- anova(gf_lap, gm)
agrega("independencia", "Mundlak: LRT % sobreedad del establecimiento", am$Chisq[2], am$`Pr(>Chisq)`[2])
agrega("independencia", "Mundlak: OR por 10 pp de sobreedad", exp(fixef(gm)["p_sobre10"]), NA)
agrega("independencia", "Mundlak: OR individual de sobreedad", exp(fixef(gm)["sobreedadSi"]), NA)
agrega("independencia", "Mundlak: varianza del establecimiento", v(gm), NA)
agrega("independencia", "Mundlak: Delta AIC", AIC(gm) - AIC(gf_lap), NA)
agrega("independencia", "Mundlak: Delta BIC", BIC(gm) - BIC(gf_lap), NA)

sup <- do.call(rbind, sup); rownames(sup) <- NULL
write.csv(sup, "resultados/final_supuestos.csv", row.names = FALSE)
print(sup, digits = 4)

# ---- Asistencia por tramos (sensibilidad) sobre el modelo final ----
datos$asis_tramo <- cut(datos$asistencia, c(-Inf, 70, 85, 95, Inf), right = FALSE,
                        labels = c("menos_70", "70_84", "85_94", "95_100"))
datos$asis_tramo <- relevel(datos$asis_tramo, ref = "95_100")
g5 <- glmer(update(f_fin, . ~ . + asis_tramo), data = datos, family = binomial, control = ctrl)
write.csv(tabla_or(g5, "g5"), "resultados/final_asistencia_or.csv", row.names = FALSE)

saveRDS(list(gf = gf, gf_lap = gf_lap), "resultados/final_modelo.rds")
