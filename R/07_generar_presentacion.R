# Genera la presentación HTML (ioslides). Ejecutar desde la raíz del proyecto, después de los scripts 01 a 05 y 08.
# Si no hay pandoc en el sistema (RStudio lo incluye), usa la copia local de herramientas/pandoc.
# Código escrito con ayuda de IA.
pandoc_local <- list.files("herramientas/pandoc", pattern = "^pandoc\\.exe$", recursive = TRUE, full.names = TRUE)
# En macOS, el pandoc que trae RStudio o Positron
pandoc_local <- c(pandoc_local, Filter(file.exists, c(
  "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/aarch64/pandoc",
  "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/x86_64/pandoc",
  "/Applications/Positron.app/Contents/Resources/app/quarto/bin/tools/aarch64/pandoc")))
if (.Platform$OS.type != "windows") pandoc_local <- pandoc_local[!grepl("\\.exe$", pandoc_local)]
if (!rmarkdown::pandoc_available() && length(pandoc_local))
  Sys.setenv(RSTUDIO_PANDOC = normalizePath(dirname(pandoc_local[1])))
rmarkdown::render("presentacion/Presentacion_GLMM.Rmd", output_file = "Presentacion_GLMM.html", quiet = TRUE)

# Fórmulas sin internet. ioslides solo admite MathJax, que el navegador descarga de internet al abrir el HTML.
# Aquí cada fórmula se convierte a MathML con pandoc (el navegador la dibuja sin descargar nada) y se quita MathJax.
html <- "presentacion/Presentacion_GLMM.html"
todo <- paste(readLines(html, encoding = "UTF-8", warn = FALSE), collapse = "\n")
ini <- regexpr("<slides", todo, fixed = TRUE); fin <- regexpr("</slides>", todo, fixed = TRUE)
h <- substr(todo, ini, fin - 1)   # solo el contenido de las diapositivas (no el JavaScript de ioslides)
patron <- "\\\\\\((.*?)\\\\\\)|\\\\\\[(.*?)\\\\\\]"
m <- regmatches(h, gregexpr(patron, h, perl = TRUE))[[1]]
if (length(m)) {
  desescapar <- function(x) {
    for (e in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"), c("&amp;", "&"))) x <- gsub(e[1], e[2], x, fixed = TRUE)
    x
  }
  unicas <- unique(m)
  tex <- vapply(unicas, function(x) {
    bloque <- startsWith(x, "\\[")
    cuerpo <- desescapar(substr(x, 3, nchar(x) - 2))
    if (bloque) paste0("$$", cuerpo, "$$") else paste0("$", cuerpo, "$")
  }, "")
  md <- tempfile(fileext = ".md"); out <- tempfile(fileext = ".html")
  writeLines(paste0("FORMULA", seq_along(tex), "\n\n", tex, "\n", collapse = "\n"), md, useBytes = TRUE)
  rmarkdown::pandoc_convert(md, to = "html", from = "markdown", output = out, options = "--mathml")
  r <- paste(readLines(out, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  mathml <- regmatches(r, gregexpr("<math[\\s\\S]*?</math>", r, perl = TRUE))[[1]]
  if (length(mathml) != length(unicas)) stop("No se pudieron convertir todas las fórmulas a MathML")
  for (k in seq_along(unicas)) h <- gsub(unicas[k], mathml[k], h, fixed = TRUE)
  todo <- paste0(substr(todo, 1, ini - 1), h, substr(todo, fin, nchar(todo)))
  todo <- sub("<!-- dynamically load mathjax[\\s\\S]*?</script>", "", todo, perl = TRUE)
  writeLines(enc2utf8(todo), html, useBytes = TRUE)
}

# Limpieza: el HTML es autocontenido (imágenes incrustadas), así que las carpetas auxiliares que deja knitr sobran
unlink(c("presentacion/Presentacion_GLMM_files", "presentacion/Presentacion_GLMM_cache"), recursive = TRUE)