## Objetivo es realizar el sintético y sdid para non alcholic beverage ####

## Cargar paquetes ----

rm(list=ls())

packageList<-c("tidyverse", "stringr", "RCurl", "glue","rgeos","readr","ggrepel",
               "haven","raster","rgdal","survey", "readxl", "gridExtra","xlsx",
               "XLConnect", "scales","colorspace", "broom","janitor","rlang",
               "samplingbook", "sf", "openxlsx", "RSQLite", "DBI", "networkD3",
               "ggalluvial", "ggplot2", "skimr", "lubridate", "svglite", "httr",
               "jsonlite", "purrr","robotstxt", "XML", "ggdensity", "gganimate",
               "ggpubr", "forecast", "tsibble", "timetk", "broom", "zoo",
               "synthdid", "glue", "pracma", "BMisc", "knitr", "patchwork")

lapply(packageList,require,character.only=TRUE)
set.seed(12345)
## Traer base de datos ----

path <- "C:/Users/Usuario/Universidad del rosario/Envejecimiento y Food Policy Economia - Documentos/Food Policy"

## Data ----

efectos_heterogeneos <- openxlsx::read.xlsx(
  glue("{path}/Segundo documento/Salidas/xlsx/resultados_consolidados_heterogeneos.xlsx")
)

# Ajuste de base de datos ----

efectos_heterogeneos <- efectos_heterogeneos %>% 
  dplyr::mutate(
    type_sector = case_when(
      grupo_trat == "nab" | grupo_trat == "other_food" ~ "Production sector",
      T ~ "Commerce sector"
    ),
    valor_var_indep = case_when(
      valor_var_indep == 0 & var_indep == "niv_edu_3" ~ "Primary",
      valor_var_indep == 1 & var_indep == "niv_edu_3" ~ "Secundary",
      valor_var_indep == 3 & var_indep == "niv_edu_3" ~ "Tertiary",
      valor_var_indep == 1 & var_indep == "grupo_edad" ~ "15-30 years",
      valor_var_indep == 2 & var_indep == "grupo_edad" ~ "31-45 years",
      valor_var_indep == 3 & var_indep == "grupo_edad" ~ "46-60 years",
      valor_var_indep == 4 & var_indep == "grupo_edad" ~ "61 + years",
      valor_var_indep == 1 & var_indep == "sexo_ci" ~ "Man",
      valor_var_indep == 2 & var_indep == "sexo_ci" ~ "Woman",
      valor_var_indep == 1 & var_indep == "clase" ~ "Urban",
      valor_var_indep == 2 & var_indep == "clase" ~ "Rural",
      T ~ valor_var_indep
    ),
    nombre_var_eh = case_when(
      var_indep == "niv_edu_3" ~ "Education",
      var_indep == "grupo_edad" ~ "Age group",
      var_indep == "clase" ~ "Class",
      var_indep == "collar" ~ "Collar",
      T ~ "Sexo"
    ),
    valor_var_indep = factor(
      valor_var_indep,
      levels = c(
        "Primary", "Secundary", "Tertiary",
        "15-30 years", "31-45 years", "46-60 years", "61 + years",
        "Urban", "Rural",
        "Man", "Woman",
        "Blue collar", "White collar"
      )
    )
  ) %>% 
  dplyr::mutate(
    grupo_trat = case_when(
      grupo_trat == "nab" ~ "Non-Alcoholic beverage",
      grupo_trat == "other_food" ~ "Other food",
      grupo_trat == "wholesale" ~ "Wholesale sector",
      grupo_trat == "retail" ~ "Retail trade"
    )
  )

# Gráfica de efectos heterogéneos ----

var_dep <- unique(efectos_heterogeneos$var_dep)
metodologia <- unique(efectos_heterogeneos$Model)
sector <- unique(efectos_heterogeneos$type_sector)
colores <- c("#F8766D", "#00BFC4")

## FUNCIÓN CORREGIDA ----

funcion_graficas <- function(var, method) {
  
  cat("Generando gráfica para:", var, "-", method, "\n")
  
  # Filtrar datos
  datos <- efectos_heterogeneos %>% 
    dplyr::filter(
      var_dep == var,           # ✅ Corregido: == en lugar de =
      Model == method            # ✅ Corregido: == en lugar de = y usar 'method'
    )
  
  # Verificar que hay datos
  if(nrow(datos) == 0) {
    cat("  ⚠ No hay datos para esta combinación\n")
    return(NULL)
  }
  
  sec_disponible <- unique(datos$type_sector)
  
  # Verificar que existen ambos sectores
  if(!"Production sector" %in% sec_disponible) {
    cat("  ⚠ No hay datos para Production sector\n")
    return(NULL)
  }
  
  if(!"Commerce sector" %in% sec_disponible) {
    cat("  ⚠ No hay datos para Commerce sector\n")
    return(NULL)
  }
  
  # Gráfico para Production sector
  graph_production <- datos %>% 
    dplyr::filter(
      type_sector == "Production sector"
    ) %>% 
    ggplot(aes(x = valor_var_indep, y = Estimate, color = grupo_trat)) +
    geom_hline(yintercept = 0, linewidth = 1.2, linetype = "dashed", color = "gray50") +
    geom_point(size = 2, position = position_dodge(width = 0.5)) +
    geom_errorbar(
      aes(ymin = CI.Lower, ymax = CI.Upper),    # ✅ Corregido: nombres de columnas
      width = 0.2, 
      position = position_dodge(width = 0.5)
    ) +
    scale_color_manual(values = colores) +
    coord_flip() +
    labs(x = "", y = "Coefficient", color = "", title = "Production sector") +
    theme_minimal() +
    theme(
      legend.position = "bottom",
      axis.text = element_text(size = 16),
      plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
      legend.text = element_text(size = 18),
      axis.title = element_text(size = 14)
    )
  
  # Gráfico para Commerce sector
  graph_commerce <- datos %>%              # ✅ Corregido: usar 'datos' no 'eh'
    dplyr::filter(
      type_sector == "Commerce sector"
    ) %>% 
    ggplot(aes(x = valor_var_indep, y = Estimate, color = grupo_trat)) +
    geom_hline(yintercept = 0, linewidth = 1.2, linetype = "dashed", color = "gray50") +
    geom_point(size = 2, position = position_dodge(width = 0.5)) +
    geom_errorbar(
      aes(ymin = CI.Lower, ymax = CI.Upper),    # ✅ Corregido
      width = 0.2, 
      position = position_dodge(width = 0.5)
    ) +
    scale_color_manual(values = colores) +
    coord_flip() +
    labs(x = "", y = "Coefficient", color = "", title = "Commerce sector") +
    theme_minimal() +
    theme(
      legend.position = "bottom",
      axis.text = element_text(size = 16),
      plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
      legend.text = element_text(size = 18),
      axis.title = element_text(size = 14)
    )
  
  # Combinar gráficos
  graph_combined <- graph_production + graph_commerce    # ✅ Corregido: nombres de objetos
  
  # Guardar
  ggsave(
    glue("{path}/Segundo documento/Graficas/efectos_heterogeneos_{var}_{method}.pdf"),
    graph_combined,
    width = 14,      # ✅ Aumenté el ancho para que se vean bien los dos gráficos
    height = 6,
    dpi = 300
  )
  
  cat("  ✓ Gráfica guardada\n")
  
  return(graph_combined)
}

## EJECUTAR PARA TODAS LAS COMBINACIONES ----

# Crear grid de combinaciones
combinaciones_graficas <- expand.grid(
  var = var_dep,
  method = metodologia,
  stringsAsFactors = FALSE
)

cat("\n")
cat("═══════════════════════════════════════\n")
cat("GENERANDO GRÁFICAS DE EFECTOS HETEROGÉNEOS\n")
cat("═══════════════════════════════════════\n")
cat("Total de gráficas:", nrow(combinaciones_graficas), "\n\n")

# Ejecutar para cada combinación
graficas_lista <- list()

for(i in 1:nrow(combinaciones_graficas)) {
  
  cat("\n")
  cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
  cat("GRÁFICA", i, "de", nrow(combinaciones_graficas), "\n")
  cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
  
  grafica <- tryCatch({
    funcion_graficas(
      var = combinaciones_graficas$var[i],
      method = combinaciones_graficas$method[i]
    )
  }, error = function(e) {
    cat("✗ Error al generar gráfica:", e$message, "\n")
    return(NULL)
  })
  
  if(!is.null(grafica)) {
    key <- paste(combinaciones_graficas$var[i], 
                 combinaciones_graficas$method[i], 
                 sep = "_")
    graficas_lista[[key]] <- grafica
  }
}

cat("\n")
cat("═══════════════════════════════════════\n")
cat("GRÁFICAS COMPLETADAS\n")
cat("═══════════════════════════════════════\n")
cat("Total generadas:", length(graficas_lista), "de", nrow(combinaciones_graficas), "\n\n")
