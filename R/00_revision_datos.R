args <- commandArgs(trailingOnly = TRUE)
entrada <- args[1]; salida <- args[2]

# Lectura por bloques: se conservan solo las filas de la Región del Maule (COD_REG_RBD = 7)
con <- file(entrada, "r")
enc <- readLines(con, n = 1)
patron <- "^2025;[0-9]+;[^;]*;[^;]*;7;"
maule <- character(0); total <- 0
repeat {
  x <- readLines(con, n = 200000)
  if (!length(x)) break
  total <- total + length(x)
  maule <- c(maule, x[grepl(patron, x, useBytes = TRUE)])
}
close(con)
writeLines(c(enc, maule), salida, useBytes = TRUE)

d <- read.csv2(salida, fileEncoding = "UTF-8-BOM", quote = "", dec = ",", stringsAsFactors = FALSE)
cat("Filas totales:", total, "\nFilas Maule:", nrow(d), "de", length(maule), "\n")
cat("Columnas:", paste(names(d), collapse = ", "), "\n")

d <- d[d$ESTADO_ESTAB == 1, ]
cat("\n== Situación final por nivel (COD_ENSE2), Maule, establecimientos funcionando ==\n")
print(table(d$COD_ENSE2, d$SIT_FIN_R, useNA = "ifany"))

m <- d[d$COD_ENSE2 %in% c(5, 7), ]
cat("\n== Media jóvenes: filas", nrow(m), "| MRUN únicos", length(unique(m$MRUN)), "\n")
print(table(m$SIT_FIN_R, useNA = "ifany"))

a <- m[m$SIT_FIN_R %in% c("P", "R"), ]
a$y <- as.integer(a$SIT_FIN_R == "R")
cat("\n== Muestra analítica P/R ==\n")
cat("n:", nrow(a), "| reprobados:", sum(a$y), "| tasa %:", round(100 * mean(a$y), 2),
    "| MRUN repetidos:", sum(duplicated(a$MRUN)), "\n")
n_est <- tapply(a$y, a$RBD, length); r_est <- tapply(a$y, a$RBD, sum)
cat("Establecimientos:", length(n_est), "| comunas:", length(unique(a$COD_COM_RBD)),
    "| sin reprobados:", sum(r_est == 0), "| con menos de 10 estudiantes:", sum(n_est < 10), "\n")
cat("Tamaño por establecimiento:\n"); print(quantile(n_est))
cat("Tasa de reprobación (%) en establecimientos con 30 o más estudiantes (", sum(n_est >= 30), "):\n", sep = "")
print(round(100 * quantile((r_est / n_est)[n_est >= 30], c(0, .1, .25, .5, .75, .9, 1)), 2))

cat("\n== Faltantes y valores extraños ==\n")
for (v in c("GEN_ALU", "EDAD_ALU", "COD_GRADO", "RURAL_RBD", "COD_DEPE2", "ASISTENCIA", "PROM_GRAL"))
  cat(v, "NA:", sum(is.na(a[[v]])), "| clase:", class(a[[v]]), "\n")
print(summary(a$EDAD_ALU)); print(summary(a$ASISTENCIA))
for (v in c("GEN_ALU", "COD_GRADO", "COD_ENSE2", "RURAL_RBD", "COD_DEPE2")) {
  cat("\nTasa de reprobación por", v, "\n")
  print(data.frame(n = c(table(a[[v]])), reprobados = c(tapply(a$y, a[[v]], sum)),
                   tasa_pct = round(100 * c(tapply(a$y, a[[v]], mean)), 2)))
}

cat("\n== Asistencia y situación final ==\n")
t85 <- table(asistencia_menor_85 = a$ASISTENCIA < 85, reprobado = a$y)
print(t85); print(round(100 * prop.table(t85, 1), 2))

cat("\n== Modelo nulo exploratorio (PQL, sesgado; solo señal de variación entre establecimientos) ==\n")
suppressMessages({library(nlme); library(MASS)})
a$RBD <- factor(a$RBD)
fit <- try(glmmPQL(y ~ 1, random = ~ 1 | RBD, family = binomial, data = a, verbose = FALSE, niter = 50))
if (!inherits(fit, "try-error")) {
  s2 <- as.numeric(VarCorr(fit)[1, 1])
  cat("var intercepto:", round(s2, 3), "| ICC latente:", round(s2 / (s2 + pi^2 / 3), 3), "\n")
}
