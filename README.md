# Modelo Lineal Generalizado Mixto con respuesta binaria

Aplicación a la reprobación escolar en la enseñanza media de la Región del Maule, 2025.

Trabajo final del curso Modelos Lineales (Profesora Carolina Marchant), Magíster en Data Science, Universidad Católica del Maule.

**Autores:** Juan Pablo Maureira Sanhueza y Martín Soto Cabezas.

## Contenido

| Carpeta | Contenido |
|---|---|
| `informe/` | Informe escrito en R Markdown (`Informe_GLMM.Rmd`) y sus versiones HTML y PDF |
| `presentacion/` | Presentación en R Markdown (ioslides), con su HTML, PDF, estilos e imágenes |
| `R/` | Scripts del análisis, numerados en orden de ejecución |
| `resultados/` | Tablas, figuras y modelos ajustados que usan el informe y la presentación |
| `datos/` | Muestra analítica ya preparada (`analisis_maule_2025.rds`) |

El modelo final es un GLMM logístico con intercepto aleatorio por establecimiento:

```
reprueba ~ sexo + grado + sobreedad + modalidad + dependencia + (1 | rbd)
```

estimado con cuadratura de Gauss-Hermite adaptativa (`lme4::glmer`, `nAGQ = 15`).

## Datos

Se usa la base pública *Rendimiento por estudiante 2025* del Centro de Estudios del Ministerio de Educación de Chile, disponible en [Datos Abiertos Mineduc](https://datosabiertos.mineduc.cl/rendimiento-por-estudiante-2/). La base nacional no se incluye en el repositorio por su tamaño (unos 600 MB).

Para reconstruirla, descarga la base, extrae el CSV y filtra la Región del Maule:

```
Rscript R/00_revision_datos.R <csv_nacional> datos/mineduc_2025/rendimiento_2025_maule.csv
```

La muestra analítica que generan los scripts siguientes (`datos/analisis_maule_2025.rds`) sí está incluida, así que los pasos desde `02_modelos.R` se pueden ejecutar sin descargar nada.

## Cómo reproducir

Desde la carpeta raíz del proyecto, en este orden:

1. `R/01_preparar_datos.R`: prepara la muestra analítica (requiere el CSV del Maule).
2. `R/02_modelos.R`: ajusta y compara los modelos.
3. `R/03_diagnostico.R`: diagnóstico (DHARMa, colinealidad, ROC).
4. `R/04_asistencia_validacion.R`: análisis de sensibilidad con la asistencia.
5. `R/05_simulacion.R`: simulación que compara PQL, Laplace y cuadratura.
6. `R/08_modelo_final.R`: comparación de enlaces y supuestos del modelo final.
7. `R/06_generar_informe.R`: genera el informe HTML.
8. `R/07_generar_presentacion.R`: genera la presentación HTML.

Paquetes principales: `lme4`, `MASS`, `nlme`, `DHARMa`, `performance`, `pROC`, `ggplot2`, `knitr` y `rmarkdown`. Las versiones usadas están en el Anexo C del informe.
