# Prepara la muestra analítica. Ejecutar desde la carpeta raíz del proyecto.
# Código escrito con ayuda de IA.
d <- read.csv2("datos/mineduc_2025/rendimiento_2025_maule.csv",
               fileEncoding = "UTF-8-BOM", quote = "", dec = ",")

# Establecimientos funcionando, media de jóvenes, solo promovidos y reprobados
a <- subset(d, ESTADO_ESTAB == 1 & COD_ENSE2 %in% c(5, 7) & SIT_FIN_R %in% c("P", "R"))
n_inicial <- nrow(a)
a <- subset(a, !is.na(EDAD_ALU))

# Sobreedad: al menos un año por sobre el rango normal al 30 de junio (grado + 13 o grado + 14)
a$sobreedad_n <- as.integer(a$EDAD_ALU >= a$COD_GRADO + 15)

datos <- data.frame(
  reprueba    = as.integer(a$SIT_FIN_R == "R"),
  rbd         = factor(a$RBD),
  comuna      = factor(a$NOM_COM_RBD),
  sexo        = factor(a$GEN_ALU, levels = c(2, 1), labels = c("Mujer", "Hombre")),
  grado       = factor(a$COD_GRADO, levels = 1:4, labels = paste0(1:4, "M")),
  edad        = a$EDAD_ALU,
  sobreedad   = factor(a$sobreedad_n, levels = 0:1, labels = c("No", "Si")),
  modalidad   = factor(a$COD_ENSE2, levels = c(5, 7), labels = c("HC", "TP_artistica")),
  dependencia = factor(a$COD_DEPE2, levels = 1:5,
                       labels = c("Municipal", "Part_subvencionado", "Part_pagado",
                                  "Adm_delegada", "SLEP")),
  ruralidad   = factor(a$RURAL_RBD, levels = 0:1, labels = c("Urbano", "Rural")),
  asistencia  = a$ASISTENCIA
)
stopifnot(!anyNA(datos))
saveRDS(datos, "datos/analisis_maule_2025.rds")

cat("Filas P/R:", n_inicial, "| sin edad (excluidas):", n_inicial - nrow(a),
    "| muestra final:", nrow(datos), "\n")
cat("Reprobados:", sum(datos$reprueba), "| establecimientos:", nlevels(datos$rbd), "\n")
cat("\nEdad por grado\n"); print(table(datos$grado, datos$edad))
cat("\nSobreedad y reprobación\n")
print(table(datos$sobreedad, datos$reprueba))
cat("\nModalidades por establecimiento\n")
print(table(tapply(datos$modalidad, datos$rbd, function(x) length(unique(x)))))
cat("\nEstablecimientos y reprobados por dependencia\n")
print(cbind(establecimientos = tapply(datos$rbd, datos$dependencia, function(x) length(unique(x))),
            estudiantes = c(table(datos$dependencia)),
            reprobados = tapply(datos$reprueba, datos$dependencia, sum)))
