## Master script ----
## Corre secuencialmente:
##   1. 1.6.1. Sintético tenderos solo sintético gráfico
##   2. 5.1. Efectos heterogéneos informalidad

rm(list = ls())

path_scripts <- "C:/Users/Usuario/Universidad del rosario/Envejecimiento y Food Policy Economia - Documentos/Food Policy/Segundo documento/Script"

## Función auxiliar para correr con log de tiempo ----

correr_script <- function(nombre_archivo, descripcion) {
  
  ruta <- file.path(path_scripts, nombre_archivo)
  
  cat("\n")
  cat("═══════════════════════════════════════\n")
  cat("INICIANDO:", descripcion, "\n")
  cat("Archivo:", nombre_archivo, "\n")
  cat("Hora inicio:", format(Sys.time(), "%H:%M:%S"), "\n")
  cat("═══════════════════════════════════════\n\n")
  
  inicio <- Sys.time()
  
  tryCatch({
    source(ruta, encoding = "UTF-8")
    fin <- Sys.time()
    cat("\n✓ COMPLETADO:", descripcion, "\n")
    cat("  Tiempo:", round(difftime(fin, inicio, units = "mins"), 2), "minutos\n")
  }, error = function(e) {
    cat("\n✗ ERROR en:", descripcion, "\n")
    cat("  Mensaje:", e$message, "\n")
    cat("  El script siguiente NO se ejecutará\n")
    stop(e)  # Detiene la ejecución si falla
  })
  
}

## Ejecutar scripts ----

correr_script(
  "1.6.1. Sintético tenderos solo sintético gráfico.R",
  "Sintético tenderos - gráfico"
)

correr_script(
  "5.1. Efectos heterogeneos informalidad.R",
  "Efectos heterogéneos informalidad"
)

cat("\n")
cat("═══════════════════════════════════════\n")
cat("TODOS LOS SCRIPTS COMPLETADOS\n")
cat("Hora fin:", format(Sys.time(), "%H:%M:%S"), "\n")
cat("═══════════════════════════════════════\n")