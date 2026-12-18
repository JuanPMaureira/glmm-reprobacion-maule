# Asistencia por tramos (análisis de sensibilidad) y validación fuera de muestra.
# Paquetes: lme4, pROC. Ejecutar desde la raíz del proyecto, después de 02_modelos.R.
# Código escrito con ayuda de IA.
suppressMessages({library(lme4); library(pROC)})
datos <- readRDS("datos/analisis_maule_2025.rds")
m <- readRDS("resultados/modelos.rds")
ctrl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
auc1 <- function(y, p) as.numeric(auc(roc(y, p, levels = c(0, 1), direction = "<", quiet = TRUE)))
brier <- function(y, p) mean((y - p)^2)

# Tramos alineados con la regla del 85 % de asistencia
datos$asis_tramo <- cut(datos$asistencia, c(-Inf, 70, 85, 95, Inf), right = FALSE,
                        labels = c("menos_70", "70_84", "85_94", "95_100"))
datos$asis_tramo <- relevel(datos$asis_tramo, ref = "95_100")
cat("Estudiantes y tasa de reprobación por tramo\n")
print(cbind(n = table(datos$asis_tramo), tasa = round(tapply(datos$reprueba, datos$asis_tramo, mean), 4)))

f_com <- formula(m$g2)
g5 <- glmer(update(f_com, . ~ . + asis_tramo), data = datos, family = binomial, control = ctrl)
co <- coef(summary(g5))
or5 <- data.frame(termino = rownames(co), OR = exp(co[, 1]), inf = exp(co[, 1] - 1.96 * co[, 2]),
                  sup = exp(co[, 1] + 1.96 * co[, 2]), p = co[, 4], row.names = NULL)
write.csv(or5, "resultados/asistencia_or.csv", row.names = FALSE)
v5 <- as.numeric(VarCorr(g5)$rbd[1, 1])
cat("\n== g5 (asistencia por tramos) ==\n"); print(format(or5, digits = 3), row.names = FALSE)
cat("Varianza del intercepto:", round(v5, 3), "| ICC:", round(v5 / (v5 + pi^2 / 3), 3),
    "| AIC:", round(AIC(g5), 1), "| singular:", isSingular(g5), "\n")
cat("Advertencias:", paste(g5@optinfo$conv$lme4$messages, collapse = "; "), "\n")
auc_g5 <- auc1(datos$reprueba, fitted(g5))

# Validación fuera de muestra con g2
set.seed(2026)
# (a) 80 % de los estudiantes para ajustar, 20 % para evaluar, mismos establecimientos
i_tr <- sample(nrow(datos), round(0.8 * nrow(datos)))
tr <- datos[i_tr, ]; te <- datos[-i_tr, ]
te <- te[te$rbd %in% unique(tr$rbd), ]
fa <- glmer(f_com, data = tr, family = binomial, control = ctrl)
pa_re <- predict(fa, newdata = te, type = "response", allow.new.levels = TRUE)
pa_fx <- predict(fa, newdata = te, type = "response", re.form = NA)
# (b) 75 % de los establecimientos para ajustar, 25 % para evaluar (establecimientos nuevos)
rbds <- levels(datos$rbd); r_te <- sample(rbds, round(0.25 * length(rbds)))
trb <- datos[!datos$rbd %in% r_te, ]; teb <- datos[datos$rbd %in% r_te, ]
fb <- glmer(f_com, data = trb, family = binomial, control = ctrl)
pb_fx <- predict(fb, newdata = teb, type = "response", re.form = NA)

val <- data.frame(
  escenario = c("Estudiantes nuevos, con efecto del establecimiento",
                "Estudiantes nuevos, solo efectos fijos",
                "Establecimientos nuevos, solo efectos fijos",
                "g5 dentro de la muestra (referencia)"),
  n_prueba = c(nrow(te), nrow(te), nrow(teb), nrow(datos)),
  AUC = c(auc1(te$reprueba, pa_re), auc1(te$reprueba, pa_fx), auc1(teb$reprueba, pb_fx), auc_g5),
  Brier = c(brier(te$reprueba, pa_re), brier(te$reprueba, pa_fx), brier(teb$reprueba, pb_fx),
            brier(datos$reprueba, fitted(g5))))
write.csv(val, "resultados/validacion.csv", row.names = FALSE)
cat("\n== Validación ==\n"); print(val, row.names = FALSE, digits = 3)
cat("Brier de referencia (siempre la tasa media):", round(mean(datos$reprueba) * (1 - mean(datos$reprueba)), 4), "\n")
saveRDS(list(g5 = g5), "resultados/modelos_extra.rds")
