# Genera el informe HTML. Ejecutar desde la raíz del proyecto, después de los scripts 01 a 05 y 08.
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
rmarkdown::render("informe/Informe_GLMM.Rmd", output_file = "Informe_GLMM.html", quiet = TRUE)
